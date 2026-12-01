# Airbnb en la Ciudad de México y el Mundial 2026
# Cuadro de mando del proyecto final de Visualización de información. Diseño: app/DISENO.md.
# Ejecutar desde la raíz del repositorio:  Rscript -e "shiny::runApp('app', port = 4321)"
# Insumos: scripts/preparar_mundial.py (mundial_*.csv.gz) y app/preparar_datos.R (*.rds).

local({
  # Biblioteca local primero; la del proyecto en OneDrive queda como respaldo.
  lib <- c(file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", "4.6"), .libPaths(),
           file.path(getwd(), ".r-library"), file.path(dirname(getwd()), ".r-library"))
  .libPaths(unique(lib[dir.exists(lib)]))
})
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(leaflet); library(DT); library(plotly)
  library(visNetwork); library(dplyr); library(tidyr); library(sf); library(htmltools)
})
sf_use_s2(FALSE)

# ================================================================ datos
carpeta <- if (dir.exists("datos")) "datos" else file.path("app", "datos")
leer <- function(x) readRDS(file.path(carpeta, paste0(x, ".rds")))
# Los CSV grandes (un renglón por anuncio) van comprimidos: .csv.gz; read.csv los abre igual.
csv <- function(x, ...) { f <- file.path(carpeta, paste0(x, ".csv")); if (!file.exists(f)) f <- paste0(f, ".gz")
  read.csv(f, fileEncoding = "UTF-8", ...) }
zonas <- leer("zonas"); alcaldias <- leer("alcaldias"); red <- leer("red"); perfiles <- leer("perfiles"); meta <- leer("meta")
serie <- leer("serie_alcaldia")
an <- csv("mundial_anuncios", colClasses = c(listing_id = "character", host_id = "character"))   # junio de 2026
mz <- csv("mundial_marzo", colClasses = c(listing_id = "character"))                             # marzo de 2026

CIUDAD <- "Ciudad de México"
MAR <- as.Date("2026-03-30"); JUN <- as.Date("2026-06-15"); JUN25 <- as.Date("2025-06-25")
ESTADIO <- c(lat = 19.3029, lng = -99.1505)
ANILLOS <- c("0 a 3 km", "3 a 6 km", "6 a 10 km", "10 a 15 km", "más de 15 km")
ALCALDIAS <- sort(unique(na.omit(an$alcaldia)))
an <- an |> mutate(anillo = factor(anillo, ANILLOS), entra = estado != "permanece", completo = completo == "True")
mz <- mz |> mutate(anillo = factor(anillo, ANILLOS))
# Mismo periodo de 2023 (sin Mundial) como referencia. "Entra": estaba en junio y no en marzo.
an23 <- csv("mundial_anuncios_2023", colClasses = c(listing_id = "character")) |> mutate(anillo = factor(anillo, ANILLOS), entra = estado != "permanece")
mz23 <- csv("mundial_marzo_2023", colClasses = c(listing_id = "character")) |> mutate(anillo = factor(anillo, ANILLOS))
PERIODOS <- list("2026" = list(an = an, mz = mz, fechas = "30 de marzo → 15 de junio"),
                 "2023" = list(an = an23, mz = mz23, fechas = "29 de marzo → 27 de junio"))
red$nodos <- red$nodos |> filter(corte == JUN); red$aristas <- red$aristas |> filter(corte == JUN)
zonas_df <- st_drop_geometry(zonas)

# Paleta: el rojo marca lo que crece junto al estadio; azules para la oferta; grises de contexto.
COL <- list(ink = "#111827", text = "#374151", muted = "#6b7280", line = "#dde1e6", grid = "#eceef1",
            presion = "#b42318", presion_l = "#f4b9a4", oferta = "#1f4e79", oferta_l = "#9db6d1",
            vivienda = "#2f7d68", gris = "#9aa3ad", gris_l = "#d5d9de")
ANI_COL <- setNames(c("#b42318", "#1f4e79", "#4f7aa8", "#8fb0d3", "#c5d4e4"), ANILLOS)
PERFIL_COL <- c(A = "#416B9A", B = "#2D8C82", C = "#C3A052", D = "#BE7468", E = "#8D7BA8", F = "#7C946E")
PERFIL_NOM <- setNames(sub("indice", "índice", perfiles$nombres, fixed = TRUE), names(perfiles$nombres))
TAMANOS <- c("1", "2 a 4", "5 a 19", "20 o más")

num <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
pct <- function(x, d = 0) paste0(formatC(x, format = "f", digits = d, big.mark = ","), " %")
signo <- function(x, d = 0) paste0(ifelse(x > 0, "+", ifelse(x < 0, "−", "")), formatC(abs(x), format = "f", digits = d, big.mark = ","))
pesos <- function(x) paste0("$", num(x))
ETQ_RED <- function(a) dplyr::recode(a, "Cuajimalpa de Morelos" = "Cuajimalpa", "La Magdalena Contreras" = "Magdalena Contreras",
                                       "Venustiano Carranza" = "V. Carranza", "Gustavo A. Madero" = "GAM")
km_estadio <- function(lat, lng) {
  r <- pi / 180; a <- sin((lat - ESTADIO[["lat"]]) * r / 2)^2 + cos(lat * r) * cos(ESTADIO[["lat"]] * r) * sin((lng - ESTADIO[["lng"]]) * r / 2)^2
  6371 * 2 * asin(sqrt(a))
}
anillo_de <- function(k) factor(as.character(cut(k, c(0, 3, 6, 10, 15, Inf), labels = ANILLOS, right = FALSE)), ANILLOS)

# ---------------------------------------------------------------- resumen de una selección (ciudad o alcaldía)
resumen <- function(a = CIUDAD, per = "2026") {
  an <- PERIODOS[[per]]$an; mz <- PERIODOS[[per]]$mz
  j <- if (a == CIUDAD) an else an[an$alcaldia %in% a, ]
  m <- if (a == CIUDAD) mz else mz[mz$alcaldia %in% a, ]
  r <- data.frame(anillo = factor(ANILLOS, ANILLOS), marzo = as.vector(table(m$anillo)), junio = as.vector(table(j$anillo))) |>
    mutate(crec = ifelse(marzo >= 30, 100 * (junio / marzo - 1), NA))
  list(nombre = a, et = if (a == CIUDAD) "Toda la ciudad" else a, per = per, jun = nrow(j), mar = nrow(m), entran = sum(j$entra),
       nuevos = sum(j$estado == "nuevo"), reap = sum(j$estado == "reaparece"), salen = sum(m$estado == "sale"), anillos = r)
}
R0 <- resumen(); R23 <- resumen(per = "2023")
COL23 <- "#6b7280"   # 2023, el año de referencia, siempre en gris
CERCA <- R0$anillos[1, ]; LEJOS <- R0$anillos[5, ]

# Serie por corte: los cinco cortes trimestrales continuos, de jun 2025 a jun 2026. Los de 2023 solo sirven para saber
# si un anuncio ya se había visto; no se grafican, porque entre ellos y 2025 no hay datos.
SERIE_TODA <- serie
serie <- serie |> filter(corte >= JUN25)
S0 <- serie |> filter(alcaldia == CIUDAD) |> arrange(corte)
CAIDA <- 100 * (S0$anuncios[S0$corte == MAR] / S0$anuncios[S0$corte == JUN25] - 1)

# Alcaldías: tabla de la página 2
ALC <- local({
  j <- an |> filter(!is.na(alcaldia)) |> group_by(alcaldia) |>
    summarise(junio = n(), nuevos = sum(estado == "nuevo"), reap = sum(estado == "reaparece"),
              sin = 100 * mean(sin_resenas[entra] == 1), km = median(km), .groups = "drop")
  m <- mz |> filter(!is.na(alcaldia)) |> group_by(alcaldia) |> summarise(marzo = n(), salen = sum(estado == "sale"), .groups = "drop")
  full_join(m, j, by = "alcaldia") |> mutate(across(c(marzo, junio, nuevos, reap, salen), ~ coalesce(.x, 0L)),
                                            cambio = junio - marzo, cambio_pct = 100 * (junio / marzo - 1)) |> arrange(desc(cambio))
})
TOP4 <- head(ALC, 4); TOP4_PCT <- 100 * sum(TOP4$cambio) / sum(ALC$cambio)
ALC_MAPA <- alcaldias |> select(alcaldia) |> inner_join(ALC, by = "alcaldia")
BIN_ALC <- c(-Inf, 100, 300, 1000, Inf); PAL_ALC <- c("#e3eaf2", "#b3c6dc", "#6f95bf", "#1f4e79")
ETQ_ALC <- c("menos de 100", "100 a 299", "300 a 999", "1,000 o más")
pal_alc <- colorBin(PAL_ALC, domain = NULL, bins = BIN_ALC, right = FALSE)
ROT_ALC <- local({
  p <- suppressWarnings(st_coordinates(st_point_on_surface(st_make_valid(ALC_MAPA))))
  oscuro <- ALC_MAPA$cambio >= 1000
  d <- data.frame(alcaldia = ALC_MAPA$alcaldia, x = p[, 1], y = p[, 2], txt = sprintf('<span class="%s">%s<br><b>%s</b></span>', ifelse(oscuro, "claro", "oscuro"),
                  sub("Miguel Hidalgo", "M. Hidalgo", ETQ_RED(ALC_MAPA$alcaldia)), signo(ALC_MAPA$cambio)))
  # pequeños ajustes para que los rótulos vecinos no se encimen
  ajuste <- list("Miguel Hidalgo" = c(-.012, -.004), "Cuauhtémoc" = c(.006, 0), "Cuajimalpa de Morelos" = c(-.03, .012), "Álvaro Obregón" = c(.01, -.012))
  for (k in names(ajuste)) { i <- d$alcaldia == k; d$x[i] <- d$x[i] + ajuste[[k]][1]; d$y[i] <- d$y[i] + ajuste[[k]][2] }
  d
})
# Cambio de anuncios por zona (hexágono H3) dentro de cada alcaldía
HEX_CAMBIO <- local({
  j <- an |> filter(!is.na(h3_8)) |> group_by(h3_8) |> summarise(junio = n(), entran = sum(entra), .groups = "drop")
  m <- mz |> filter(!is.na(h3_8)) |> count(h3_8, name = "marzo")
  d <- full_join(j, m, by = "h3_8") |> mutate(across(c(junio, entran, marzo), ~ coalesce(.x, 0L)), cambio = junio - marzo)
  zonas |> select(h3_8, alcaldia) |> inner_join(d, by = "h3_8")
})
BIN_HEX <- c(-Inf, -0.5, 0.5, 10, 50, Inf); PAL_HEX <- c("#f4a582", "#f2f2f2", "#c6dbef", "#6baed6", "#08519c")
ETQ_HEX <- c("bajó", "sin cambio", "sube 1 a 9", "sube 10 a 49", "sube 50 o más")
pal_hex <- colorBin(PAL_HEX, domain = NULL, bins = BIN_HEX, right = FALSE)

# Quién entró
EST_NOM <- c(nuevo = "Nunca vistos", reaparece = "Reaparecen", permanece = "Ya estaban")
SIN <- an |> group_by(estado) |> summarise(pct = 100 * mean(sin_resenas), n = n(), .groups = "drop") |>
  mutate(et = EST_NOM[estado]) |> arrange(match(estado, names(EST_NOM)))
TAM <- bind_rows(an |> filter(estado == "nuevo") |> count(tamano) |> mutate(grupo = "Nunca vistos"),
                 an |> count(tamano) |> mutate(grupo = "Toda la oferta de junio")) |>
  group_by(grupo) |> mutate(pct = 100 * n / sum(n)) |> ungroup() |> mutate(tamano = factor(tamano, TAMANOS))
tam <- function(g, t) TAM$pct[TAM$grupo == g & TAM$tamano == t]
MULTI <- an |> filter(!is.na(alcaldia)) |> group_by(host_id) |> summarise(k = n_distinct(alcaldia)) |> filter(k >= 2) |> nrow()
UNION_TOP <- red$aristas[which.max(red$aristas$cuentas), ]

# Cuánto piden (precio de lista, solo dentro del corte de junio de 2026)
precios <- function(tipo = "todos") {
  d <- an |> filter(!is.na(precio), precio > 0)
  if (tipo == "completo") d <- d[d$completo, ] else if (tipo == "habitacion") d <- d[d$room_type == "Private room", ]
  d |> mutate(grupo = ifelse(entra, "Nuevos o reaparecen", "Ya estaban"))
}
medianas <- function(d) d |> group_by(anillo, grupo) |> summarise(med = median(precio), n = n(), .groups = "drop") |>
  pivot_wider(names_from = grupo, values_from = c(med, n)) |>
  mutate(dif = 100 * (`med_Nuevos o reaparecen` / `med_Ya estaban` - 1))
MED0 <- medianas(precios())

# Vivienda. Cada zona se clasifica por los alojamientos completos por cada 1,000 viviendas que tenía en MARZO de 2026,
# antes del aumento, para no clasificarla con los mismos anuncios que se quieren contar.
ENTRA_Z <- an |> filter(entra, !is.na(h3_8)) |> count(h3_8, name = "entran")
BANDAS <- c("Pocos", "Algunos", "Muchos")
BANDA_ET <- c(Pocos = "Pocos · menos de 5", Algunos = "Algunos · 5 a 19", Muchos = "Muchos · 20 o más")
BANDA_COL <- c(Pocos = "#cfe0d8", Algunos = "#eea58c", Muchos = "#b42318")
banda_de <- function(x) factor(as.character(cut(x, c(-Inf, 5, 20, Inf), labels = BANDAS, right = FALSE)), BANDAS)
zonas$pres_mar <- 1000 * coalesce(zonas$completos_mar, 0L) / zonas$viviendas
VIV <- local({
  z <- st_drop_geometry(zonas) |> filter(comparable) |> left_join(ENTRA_Z, by = "h3_8") |> mutate(entran = coalesce(entran, 0L), banda = banda_de(pres_mar))
  list(zonas = nrow(z),
       por_banda = z |> group_by(banda) |>
         summarise(zonas = n(), viviendas = sum(viviendas), comp_mar = sum(coalesce(completos_mar, 0L)), comp_jun = sum(completos), entran = sum(entran), .groups = "drop") |>
         mutate(viv_pct = 100 * viviendas / sum(viviendas), entran_pct = 100 * entran / sum(entran), comp_pct = 100 * comp_mar / sum(comp_mar),
                x1000 = 1000 * entran / viviendas, uno_mar = viviendas / comp_mar, uno_jun = viviendas / comp_jun))
})
VB <- VIV$por_banda; VB_M <- VB[VB$banda == "Muchos", ]; VB_P <- VB[VB$banda == "Pocos", ]
# Alojamientos completos por cada 1,000 viviendas en junio: el centro (zonas "Muchos"), junto al estadio (zonas con centro
# a menos de 3 km) y la ciudad. Mismo cálculo que la lámina 11 y la figura 9 del reporte.
VIV_JUN <- local({
  cz <- suppressWarnings(st_coordinates(st_centroid(st_geometry(zonas))))
  e3 <- st_drop_geometry(zonas)[km_estadio(cz[, 2], cz[, 1]) < 3 & zonas$viviendas > 0, ]
  c(centro = 1000 * VB_M$comp_jun / VB_M$viviendas, estadio = 1000 * sum(e3$completos) / sum(e3$viviendas),
    ciudad = 1000 * sum(VB$comp_jun) / sum(VB$viviendas))
})

# ================================================================ mapa
ROTULOS <- local({
  p <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(sf::st_make_valid(alcaldias))))
  data.frame(x = p[, 1], y = p[, 2], nombre = ETQ_RED(alcaldias$alcaldia))
})
mapa_base <- function(canvas = FALSE) {
  leaflet(options = leafletOptions(zoomSnap = .25, zoomDelta = .5, minZoom = 9, maxZoom = 16, attributionControl = FALSE, preferCanvas = canvas)) |>
    addMapPane("lineas", zIndex = 430) |> addMapPane("rotulos", zIndex = 440) |>
    addTiles("https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}",
             options = tileOptions(maxZoom = 16, opacity = .75)) |>
    addPolylines(data = alcaldias, color = "#374151", weight = .8, opacity = .5, group = "alcaldias",
                 options = pathOptions(pane = "lineas", interactive = FALSE)) |>
    addLabelOnlyMarkers(lng = ROTULOS$x, lat = ROTULOS$y, label = ROTULOS$nombre,
                        options = markerOptions(pane = "rotulos", interactive = FALSE),
                        labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center", className = "rotulo-alc")) |>
    # Solo una etiqueta abierta a la vez; se cierran al mover el mapa o al salir de él. Los rótulos permanentes no se tocan.
    htmlwidgets::onRender("function(el) { var m = this;
      var cerrar = function(excepto) { m.eachLayer(function(l) { var t = l.getTooltip && l.getTooltip();
        if (t && !t.options.permanent && t !== excepto && l.isTooltipOpen()) l.closeTooltip(); }); };
      m.on('tooltipopen', function(e) { cerrar(e.tooltip); });
      m.on('movestart zoomstart', function() { cerrar(null); }); el.addEventListener('mouseleave', function() { cerrar(null); }); }")
}
# Una marca por zona H3: tamaño = anuncios nuevos o que reaparecen; color = anillo de distancia al estadio.
# Dos niveles: zonas amplias (resolución 7, unos 5 km²) para la vista de ciudad y zonas de 0.7 km² (resolución 8) al acercar.
# El círculo va en el centro de la zona, no en el promedio de sus anuncios: así forman una rejilla regular y no se enciman.
CENTRO8 <- local({ k <- suppressWarnings(st_coordinates(st_centroid(zonas))); data.frame(h3_8 = zonas$h3_8, cx = k[, 1], cy = k[, 2]) })
PADRE7 <- distinct(bind_rows(an[, c("h3_8", "h3_7")], an23[, c("h3_8", "h3_7")])) |> filter(!is.na(h3_8), !is.na(h3_7))
CENTRO7 <- PADRE7 |> inner_join(CENTRO8, by = "h3_8") |> group_by(h3_7) |> summarise(cx = mean(cx), cy = mean(cy), .groups = "drop")
celdas <- function(col, per = "2026") {
  an <- PERIODOS[[per]]$an; mz <- PERIODOS[[per]]$mz
  if (!col %in% names(mz)) mz[[col]] <- an$h3_7[match(mz$h3_8, an$h3_8)]
  centro <- if (col == "h3_7") rename(CENTRO7, zona = h3_7) else rename(CENTRO8, zona = h3_8)
  d <- an |> filter(!is.na(.data[[col]])) |> group_by(zona = .data[[col]]) |>
    summarise(lat = mean(lat), lng = mean(lng), alcaldia = names(which.max(table(c(alcaldia, NA_character_), useNA = "no")))[1],
              total = n(), entran = sum(entra), .groups = "drop") |>
    left_join(centro, by = "zona") |> mutate(lng = coalesce(cx, lng), lat = coalesce(cy, lat)) |> select(-cx, -cy) |>
    left_join(mz |> filter(!is.na(.data[[col]])) |> count(zona = .data[[col]], name = "marzo"), by = "zona") |>
    mutate(marzo = coalesce(marzo, 0L), anillo = anillo_de(km_estadio(lat, lng))) |> filter(entran > 0) |> arrange(desc(entran))
  d$etiqueta <- lapply(sprintf("<b>%s</b> · %s del estadio<br><b>%s</b> anuncios entraron<br>%s: %s en marzo → %s en junio",
    coalesce(d$alcaldia, "Zona"), d$anillo, num(d$entran), per, num(d$marzo), num(d$total)), HTML)
  d
}
radio7 <- function(n) 2.5 + .62 * sqrt(n)
LEY_TAM <- local({
  v <- c(10, 100, 500); r <- radio7(v); x <- cumsum(c(r[1] + 6, r[-1] + r[-length(r)] + 14)); base <- 2 * max(r) + 2
  circ <- paste(sprintf('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="#cbd5e1" fill-opacity=".6" stroke="#6b7280" stroke-width="1"/>', x, base - r, r), collapse = "")
  txt <- paste(sprintf('<text x="%.1f" y="%.1f" font-size="11" text-anchor="middle" fill="#374151">%s</text>', x, base + 13, v), collapse = "")
  HTML(sprintf('<div class="ley-tam"><b>Anuncios que entraron</b><small>vista de ciudad</small><svg width="%.0f" height="%.0f">%s%s</svg></div>', max(x + r) + 6, base + 17, circ, txt))
})
ANILLO_KM <- c(3, 6, 10, 15)
# Al acercar el mapa (zoom 14 o más) las zonas se reemplazan por cada anuncio que entró.
puntos <- function(per) PERIODOS[[per]]$an |> filter(entra, !is.na(lat)) |>
  mutate(tipo = recode(room_type, "Entire home/apt" = "Alojamiento completo", "Private room" = "Habitación privada",
                       "Shared room" = "Habitación compartida", "Hotel room" = "Habitación de hotel"),
         etiqueta = lapply(sprintf("<b>%s</b> · %s<br>%s · %s del estadio<br>%s",
                                   recode(estado, nuevo = "Nunca visto", reaparece = "Reaparece", entra = paste("Entró en", per)), tipo, coalesce(alcaldia, ""), anillo,
                                   ifelse(is.na(precio), "Sin precio publicado", paste(pesos(precio), "por noche"))), HTML))
# Por periodo: zonas amplias (vista de ciudad), zonas de 0.7 km² y cada anuncio que entró.
CAPAS <- lapply(setNames(names(PERIODOS), names(PERIODOS)), function(k) list(z7 = celdas("h3_7", k), z8 = celdas("h3_8", k), pts = puntos(k)))
CELDAS <- CAPAS[["2026"]]$z8
ZOOM_PUNTOS <- 14
# Recuadro del mapa con el periodo que se ve.
rotulo_periodo <- function(r) HTML(sprintf('<div class="per-a p%s">%s</div><div class="per-f">%s</div><div class="per-n"><b>%s</b> anuncios entraron%s</div>',
  r$per, r$per, PERIODOS[[r$per]]$fechas, num(r$entran), if (r$nombre == CIUDAD) "" else paste(" en", r$nombre)))
mapa_mundial <- function() {
  m <- mapa_base() |>
    addPolygons(data = alcaldias, layerId = ~alcaldia, group = "clic", fill = TRUE, fillColor = "#ffffff", fillOpacity = .001,
                # Contorno con opacidad casi nula, no ancho 0: Leaflet no restaura estilos en 0 y el resaltado se quedaba pegado.
                stroke = TRUE, color = COL$ink, weight = 1.6, opacity = .001, label = ~alcaldia,
                labelOptions = labelOptions(direction = "top", sticky = TRUE),
                highlightOptions = highlightOptions(opacity = .9, fillOpacity = .05, bringToFront = FALSE)) |>
    addCircles(lng = ESTADIO[["lng"]], lat = ESTADIO[["lat"]], radius = ANILLO_KM * 1000, fill = FALSE, color = COL$ink,
               weight = 1, opacity = .4, dashArray = "3 6", options = pathOptions(interactive = FALSE)) |>
    addLabelOnlyMarkers(lng = ESTADIO[["lng"]] + ANILLO_KM / (111.32 * cos(ESTADIO[["lat"]] * pi / 180)), lat = ESTADIO[["lat"]], label = paste(ANILLO_KM, "km"),
                        options = markerOptions(pane = "rotulos", interactive = FALSE),
                        labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center", className = "rotulo-anillo")) |>
    identity()
  # Cada periodo tiene sus tres capas; solo se muestran las del periodo elegido. Misma escala de tamaño en ambos.
  for (k in names(CAPAS)) {
    C <- CAPAS[[k]]
    m <- m |>
      addCircleMarkers(data = C$z7, lng = ~lng, lat = ~lat, radius = ~radio7(entran), group = paste0("zonas7_", k), layerId = ~paste0("z7_", k, "_", zona),
                       fillColor = ~unname(ANI_COL[as.character(anillo)]), fillOpacity = .82, color = "#ffffff", weight = 1.4, opacity = 1,
                       label = ~etiqueta, labelOptions = labelOptions(direction = "top", offset = c(0, -4))) |>
      addCircleMarkers(data = C$z8, lng = ~lng, lat = ~lat, radius = ~1.6 + 1.25 * sqrt(entran), group = paste0("zonas_", k), layerId = ~paste0("z8_", k, "_", zona),
                       fillColor = ~unname(ANI_COL[as.character(anillo)]), fillOpacity = .78, color = "#ffffff", weight = .6, opacity = .9,
                       label = ~etiqueta, labelOptions = labelOptions(direction = "top", offset = c(0, -4))) |>
      # Los anuncios se dibujan en su propio lienzo (canvas); el resto del mapa queda en SVG para que el resaltado funcione bien.
      addCircleMarkers(data = C$pts, lng = ~lng, lat = ~lat, radius = 4.5, group = paste0("anuncios_", k),
                       options = c(pathOptions(), list(renderer = htmlwidgets::JS("L.canvas({padding: 0.2})"))),
                       fillColor = ~unname(ANI_COL[as.character(anillo)]), fillOpacity = .9, color = "#ffffff", weight = 1, opacity = 1,
                       label = ~etiqueta, labelOptions = labelOptions(direction = "top", offset = c(0, -4)))
  }
  m <- m |>
    # Nivel de detalle según el acercamiento (zonas amplias, zonas de 0.7 km² y, desde el zoom 14, cada anuncio) y periodo elegido.
    # El cambio de periodo se hace en el navegador: el mapa conserva su encuadre y se puede alternar para comparar.
    htmlwidgets::onRender(sprintf("function(el) { var m = this;
      var periodo = function() { var r = document.querySelector('input[name=periodo]:checked'); return r ? r.value : '2026'; };
      var nivel = function() { var z = m.getZoom(), p = periodo(), ver = {zonas7: z < 12.5, zonas: z >= 12.5 && z < %d, anuncios: z >= %d};
        ['2026', '2023'].forEach(function(q) { for (var k in ver) { var g = m.layerManager.getLayerGroup(k + '_' + q, false); if (!g) continue;
          var on = ver[k] && q === p; if (on && !m.hasLayer(g)) m.addLayer(g); if (!on && m.hasLayer(g)) m.removeLayer(g); } }); };
      m.on('zoomend', nivel); setTimeout(nivel, 0);
      document.addEventListener('change', function(e) { if (e.target && e.target.name === 'periodo') nivel(); }); }", ZOOM_PUNTOS, ZOOM_PUNTOS)) |>
    addCircleMarkers(lng = ESTADIO[["lng"]], lat = ESTADIO[["lat"]], radius = 5, fillColor = COL$ink, fillOpacity = 1, color = "#fff", weight = 2,
                     label = "Estadio Azteca", options = pathOptions(pane = "rotulos", interactive = FALSE),
                     labelOptions = labelOptions(noHide = TRUE, direction = "right", offset = c(6, 0), className = "rotulo-estadio")) |>
    addLegend("bottomright", colors = unname(ANI_COL), labels = ANILLOS, opacity = .9, title = HTML("Distancia<br>al estadio")) |>
    addControl(LEY_TAM, position = "bottomleft", className = "info legend") |>
    addControl(rotulo_periodo(R0), position = "topright", layerId = "periodo_et", className = "info legend periodo-et")
  m |> fitBounds(-99.25, 19.25, -99.04, 19.50)
}

# ================================================================ piezas visuales
tema <- function(p, leyenda = TRUE) {
  p |> layout(font = list(family = "Inter, Segoe UI, sans-serif", size = 12, color = COL$text),
              paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
              margin = list(l = 6, r = 14, t = 6, b = 6), showlegend = leyenda,
              legend = list(orientation = "h", x = 0, y = 1.12, font = list(size = 11.5), itemclick = FALSE),
              hoverlabel = list(font = list(family = "Inter, Segoe UI, sans-serif", size = 12, color = COL$ink), bgcolor = "#fff", bordercolor = COL$line),
              xaxis = list(gridcolor = COL$grid, zeroline = FALSE, linecolor = COL$line, tickfont = list(color = COL$muted), fixedrange = TRUE),
              yaxis = list(gridcolor = COL$grid, zeroline = FALSE, tickfont = list(color = COL$muted), fixedrange = TRUE)) |>
    config(displayModeBar = FALSE) |> layout(separators = ".,")
}
tarjeta <- function(titulo, sub, salida, ..., class = NULL) card(full_screen = TRUE, class = class,
  card_header(titulo, tags$small(if (is.character(sub)) HTML(sub) else sub)), salida, ...)
kpi <- function(etiqueta, valor, contexto, tono = NULL) div(class = "kpi", div(class = "kpi-et", etiqueta),
  div(class = paste("kpi-val", tono), valor), div(class = "kpi-ctx", HTML(contexto)))
fuente <- function(...) p(class = "nota fuente", ...)
# Cada página: la pregunta y su respuesta en una frase, a lo más un control a la derecha; debajo, cifras y vistas.
pagina <- function(titulo, valor, pregunta, lectura, control, ..., pie = NULL) nav_panel(titulo, value = valor,
  div(class = "cabecera", div(class = "cab-texto", h2(class = "pregunta", pregunta), p(class = "lectura-p", HTML(lectura))),
      if (!is.null(control)) div(class = "cab-control", control)),
  ..., if (!is.null(pie)) fuente(pie))

# Serie de anuncios en los nueve cortes (no hay cortes de 2024). Marzo → junio en rojo para 2026 y en gris para 2023;
# el periodo elegido va con trazo más grueso.
grafica_serie <- function(s, per = "2026") {
  s <- s |> arrange(corte) |> mutate(x = ifelse(corte < JUN25, seq_along(corte), seq_along(corte) + 1))
  tramo <- function(d) s[s$corte %in% as.Date(d), ]
  t23 <- tramo(c("2023-03-29", "2023-06-27")); t26 <- tramo(c(MAR, JUN)); top <- max(s$anuncios)
  crec <- function(t) sprintf("<b>%s %%</b>", signo(100 * (t$anuncios[2] / t$anuncios[1] - 1)))
  linea <- function(p, d, col, ancho, tam) add_trace(p, data = d, x = ~x, y = ~anuncios, type = "scatter", mode = "lines+markers",
    line = list(color = col, width = ancho), marker = list(color = col, size = tam), text = ~etiqueta, hovertemplate = "%{text}: %{y:,} anuncios<extra></extra>")
  plot_ly() |> linea(s[s$x <= 4, ], "#c9ced5", 1.8, 6) |> linea(s[s$x >= 6, ], "#c9ced5", 1.8, 6) |>
    linea(t23, COL23, if (per == "2023") 4 else 2.4, if (per == "2023") 9 else 7) |>
    linea(t26, COL$presion, if (per == "2026") 4 else 2.4, if (per == "2026") 9 else 7) |>
    tema(FALSE) |>
    layout(yaxis = list(title = "", range = c(0, top * 1.28), tickformat = ","),
           xaxis = list(title = "", tickvals = s$x, ticktext = s$etiqueta, range = c(.4, 10.6), showgrid = FALSE, tickfont = list(size = 10.5, color = COL$ink)),
           # El partido inaugural (11 de junio de 2026) cae cuatro días antes del último corte.
           shapes = list(list(type = "line", x0 = 9.95, x1 = 9.95, y0 = 0, y1 = top * .97, line = list(color = COL$ink, width = 1.2, dash = "dot"))),
           annotations = list(
             list(x = 9.95, y = top * .08, text = "<b>Mundial</b><br>partido inaugural, 11 jun", xanchor = "right", yanchor = "bottom", align = "right", xshift = -6,
                  showarrow = FALSE, font = list(size = 11, color = COL$ink)),
             list(x = 5, y = top * .5, text = "sin datos<br>de 2024", showarrow = FALSE, font = list(size = 10.5, color = COL$muted)),
             list(x = 1.5, y = max(t23$anuncios), text = crec(t23), yshift = 16, showarrow = FALSE, font = list(size = 13, color = COL23)),
             list(x = 9.5, y = max(t26$anuncios), text = crec(t26), yshift = 16, showarrow = FALSE, font = list(size = 13, color = COL$presion))))
}
# Cambio por anillo, marzo → junio: 2023 en gris y 2026 en rojo, lado a lado.
grafica_anillos <- function(r26, r23) {
  d <- bind_rows(r23$anillos |> mutate(per = "2023"), r26$anillos |> mutate(per = "2026")) |>
    mutate(txt = ifelse(is.na(crec), "—", paste0(signo(crec), " %")), y = coalesce(crec, 0))
  p <- plot_ly()
  for (k in c("2023", "2026")) {
    x <- d[d$per == k, ]; c <- if (k == "2026") COL$presion else COL23
    p <- add_trace(p, data = x, x = ~anillo, y = ~y, type = "bar", name = paste(k, "·", PERIODOS[[k]]$fechas), marker = list(color = c),
                   text = ~txt, textposition = "outside", cliponaxis = FALSE, textfont = list(size = 11.5, color = c),
                   customdata = ~ifelse(is.na(crec), "menos de 30 anuncios en marzo", sprintf("%s → %s anuncios", num(marzo), num(junio))),
                   hovertemplate = paste0(k, " · %{x}: %{customdata}<extra></extra>"))
  }
  p |> tema(FALSE) |> layout(barmode = "group", bargap = .28, bargroupgap = .06,
                        yaxis = list(title = "", ticksuffix = " %", range = c(min(0, d$y) * 1.25, max(d$y, 10) * 1.2)),
                        xaxis = list(title = "", tickfont = list(size = 11, color = COL$ink)))
}

# ================================================================ interfaz
ui <- page_navbar(
  title = "Airbnb y el Mundial 2026 · CDMX",
  id = "pagina", window_title = "Airbnb y el Mundial 2026 · CDMX", fillable = TRUE,
  theme = bs_theme(version = 5, bg = "#ffffff", fg = "#111827", primary = "#1f4e79", secondary = "#6b7280",
                   base_font = "Inter", heading_font = "Inter", "border-radius" = "4px", "font-size-base" = "0.875rem"),
  header = tags$head(tags$link(rel = "stylesheet", href = "estilo.css")),

  # ---------------------------------------------------------- 1. El Mundial
  pagina("El Mundial", "mundial", "¿Cuánto y dónde creció la oferta antes del Mundial?",
    sprintf("De marzo a junio de 2026 la oferta subió %s; en las mismas fechas de 2023, %s. A menos de 3 km del estadio: %s contra %s. Cambie el periodo para comparar los mapas; un clic en una alcaldía actualiza cifras y gráficas.",
            pct(100 * (R0$jun / R0$mar - 1)), pct(100 * (R23$jun / R23$mar - 1)), paste0(signo(CERCA$crec), " %"), paste0(signo(R23$anillos$crec[1]), " %")),
    div(class = "controles-dobles",
      radioButtons("periodo", NULL, choices = c("2023 · sin Mundial" = "2023", "2026 · con Mundial" = "2026"), selected = "2026", inline = TRUE),
      selectInput("alcaldia", NULL, choices = c("Toda la ciudad" = CIUDAD, ALCALDIAS), width = "190px")),
    uiOutput("m_kpis"),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = TRUE,
      tarjeta("Dónde entraron anuncios entre marzo y junio", "Tamaño: anuncios que no estaban en marzo. Color: distancia al estadio. Misma escala en 2026 y 2023. Al acercar el mapa aparecen zonas más chicas y luego cada anuncio.",
              leafletOutput("mapa", height = "100%"), class = "card-mapa"),
      layout_columns(col_widths = 12, row_heights = c(1, 1), fill = TRUE,
        tarjeta(textOutput("serie_titulo", inline = TRUE), "Anuncios activos en cada corte. Marzo → junio: <b style=\"color:#b42318\">2026</b>, con Mundial; <b style=\"color:#6b7280\">2023</b>, sin Mundial.", plotlyOutput("serie", height = "100%")),
        tarjeta(textOutput("anillos_titulo", inline = TRUE), "Cambio de anuncios de marzo a junio, por distancia al estadio: <b style=\"color:#b42318\">2026</b>, con Mundial; <b style=\"color:#6b7280\">2023</b>, sin Mundial.", plotlyOutput("anillos", height = "100%")))),
    pie = "Fuente: Inside Airbnb, cuatro cortes de 2023 y cinco de junio de 2025 a junio de 2026; no hay cortes de 2024. El corte del 15 de junio de 2026 cae cuatro días después del partido inaugural."),

  # ---------------------------------------------------------- 2. Alcaldías
  pagina("Alcaldías", "alcaldias", sprintf("Cuatro alcaldías explican %s del aumento", pct(TOP4_PCT)),
    sprintf("%s suma %s anuncios; le siguen %s. Un clic en el mapa o en la tabla elige una alcaldía y muestra sus zonas.",
            TOP4$alcaldia[1], num(TOP4$cambio[1]), paste(sprintf("%s (%s)", TOP4$alcaldia[2:4], num(TOP4$cambio[2:4])), collapse = ", ")),
    NULL,
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = TRUE,
      tarjeta(textOutput("a_mapa_titulo", inline = TRUE), textOutput("a_mapa_sub", inline = TRUE), leafletOutput("mapa_alc", height = "100%"), class = "card-mapa"),
      layout_columns(col_widths = 12, row_heights = c(1.15, 1), fill = TRUE,
        tarjeta("Aumento de anuncios, marzo → junio de 2026", "En azul, las cuatro alcaldías que explican el aumento; en rojo, la elegida.",
                plotlyOutput("alc_barras", height = "100%")),
        card(class = "card-tabla", card_header("Tabla por alcaldía", tags$small("Entran: nuevos o que reaparecen. Sin reseñas: parte de los que entran.")),
             DTOutput("tabla")))),
    pie = "Fuente: Inside Airbnb, cortes del 30 de marzo y el 15 de junio de 2026."),

  # ---------------------------------------------------------- 3. Quién entró
  pagina("Quién entró", "quien", "¿Quién entró?",
    sprintf("Seis de cada diez anuncios nunca vistos no tienen reseñas. Vienen más de cuentas con un solo anuncio (%s contra %s), y las cuentas que anuncian en varias alcaldías conectan sobre todo el centro.",
            pct(tam("Nunca vistos", "1")), pct(tam("Toda la oferta de junio", "1"))),
    NULL,
    div(class = "kpi-grid",
      kpi("Nunca vistos sin reseñas", pct(SIN$pct[SIN$estado == "nuevo"]), sprintf("contra %s de los que ya estaban", pct(SIN$pct[SIN$estado == "permanece"])), tono = "presion"),
      kpi("Nunca vistos de cuentas de un anuncio", pct(tam("Nunca vistos", "1")), sprintf("contra %s de toda la oferta", pct(tam("Toda la oferta de junio", "1"))), tono = "oferta"),
      kpi("De cuentas con 20 anuncios o más", pct(tam("Nunca vistos", "20 o más")), sprintf("igual que en toda la oferta (%s)", pct(tam("Toda la oferta de junio", "20 o más")))),
      kpi("Cuentas en varias alcaldías", num(MULTI), sprintf("%s cuentas unen %s y %s", num(UNION_TOP$cuentas), sub("Miguel", "M.", UNION_TOP$desde), sub("Miguel", "M.", UNION_TOP$hasta)))),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)), fill = TRUE,
      layout_columns(col_widths = 12, row_heights = c(1, 1), fill = TRUE,
        tarjeta("Anuncios sin ninguna reseña", "Parte de cada grupo, junio de 2026.", plotlyOutput("q_sin", height = "100%")),
        tarjeta("Tamaño de la cuenta que publica", "Anuncios de la cuenta. Parte de cada grupo.", plotlyOutput("q_tam", height = "100%"))),
      tarjeta("Alcaldías unidas por las mismas cuentas", "Círculo: alcaldía, del tamaño de su oferta. Línea: cuentas con anuncios en ambas (15 o más); en rojo, las más fuertes.",
              visNetworkOutput("q_red", height = "100%"))),
    pie = "Nunca visto: no aparece en ningún corte anterior del panel. Fuente: Inside Airbnb, junio de 2026."),

  # ---------------------------------------------------------- 4. Cuánto piden
  pagina("Cuánto piden", "precio", "¿Cuánto piden los que entraron?",
    sprintf("A menos de 3 km del estadio los anuncios nuevos o que reaparecen piden %s más que los que ya estaban (mediana de %s contra %s). De 6 km en adelante piden lo mismo o menos.",
            pct(MED0$dif[1]), pesos(MED0$`med_Nuevos o reaparecen`[1]), pesos(MED0$`med_Ya estaban`[1])),
    div(class = "controles-dobles",
      radioButtons("forma", NULL, choices = c("Caja" = "caja", "Violín" = "violin"), inline = TRUE),
      selectInput("tipo", NULL, width = "210px", choices = c("Todos los anuncios" = "todos", "Alojamiento completo" = "completo", "Habitación privada" = "habitacion"))),
    uiOutput("p_kpis"),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(8, 4)), fill = TRUE,
      tarjeta("Precio por noche según distancia al estadio", "Caja: mitad central y mediana; bigotes del 10 % al 90 %. Violín: forma completa de la distribución. Eje logarítmico, pesos por noche.",
              plotlyOutput("p_cajas", height = "100%")),
      tarjeta("Cuánto más piden los que entraron", "Diferencia de la mediana frente a los que ya estaban, por anillo.",
              plotlyOutput("p_dif", height = "100%"))),
    pie = "Precios de lista publicados en el corte de junio de 2026; no son precios pagados. No se comparan con cortes anteriores."),

  # ---------------------------------------------------------- 5. Vivienda
  pagina("Vivienda", "vivienda", "¿Y la vivienda?",
    sprintf("Antes del Mundial, en %s zonas ya había un alojamiento completo de Airbnb por cada %s viviendas; donde había pocos, uno por cada %s. Esas %s zonas tienen %s de las viviendas de la ciudad, pero recibieron %s de los anuncios que entraron. En junio ya era uno por cada %s.",
            VB_M$zonas, num(VB_M$uno_mar), num(VB_P$uno_mar), VB_M$zonas, pct(VB_M$viv_pct), pct(VB_M$entran_pct), num(VB_M$uno_jun)),
    selectInput("capa", NULL, width = "210px", choices = c("Airbnb en marzo" = "presion", "Perfil urbano" = "perfil")),
    div(class = "kpi-grid",
      kpi("Recibieron de lo que entró", pct(VB_M$entran_pct), sprintf("las %s zonas con muchos Airbnb", VB_M$zonas), tono = "presion"),
      kpi("Tienen de las viviendas", pct(VB_M$viv_pct), "de toda la ciudad", tono = "vivienda"),
      kpi("Un Airbnb completo por cada", paste(num(VB_M$uno_mar), "viviendas"), sprintf("en esas zonas, en marzo · %s donde había pocos", num(VB_P$uno_mar))),
      kpi("En junio, uno por cada", paste(num(VB_M$uno_jun), "viviendas"), "en esas mismas zonas", tono = "presion")),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = TRUE,
      tarjeta(textOutput("v_titulo", inline = TRUE), textOutput("v_sub", inline = TRUE), leafletOutput("mapa_v", height = "100%"), class = "card-mapa"),
      layout_columns(col_widths = 12, row_heights = c(1.15, 1), fill = TRUE,
        tarjeta(sprintf("%s de las viviendas, %s de lo que entró", pct(VB_M$viv_pct), pct(VB_M$entran_pct)),
                HTML('Zonas según los Airbnb completos que tenían en marzo. <b style="color:#2f7d68">Verde</b>: parte de las viviendas de la ciudad; <b style="color:#b42318">rojo</b>: parte de los anuncios que entraron.'),
                plotlyOutput("v_reparto", height = "100%")),
        tarjeta(sprintf("Por cada 1,000 viviendas entraron %s anuncios donde ya había muchos, y %s donde había pocos", num(VB_M$x1000), num(VB_P$x1000)),
                "Anuncios que entraron entre marzo y junio de 2026 por cada 1,000 viviendas habitadas.", plotlyOutput("v_tasa", height = "100%")))),
    pie = sprintf("Las zonas se clasifican con los alojamientos completos de marzo de 2026, antes del aumento. %s zonas con al menos 200 viviendas. Fuentes: Inside Airbnb; Censo 2020, INEGI. Un anuncio no equivale a una vivienda retirada.", num(VIV$zonas))),

  # ---------------------------------------------------------- 6. Conclusiones
  nav_panel("Conclusiones", value = "propuesta",
    div(class = "pagina-texto pagina-concl",
      div(class = "cabecera", div(class = "cab-texto", h2(class = "pregunta", "Conclusiones"),
        p(class = "lectura-p", "La respuesta a cada pregunta, con la cifra que la sostiene. Cada tarjeta lleva a su página."))),
      uiOutput("propuesta"))),

  # ---------------------------------------------------------- 7. Metodología
  nav_panel("Metodología", value = "metodo",
    div(class = "pagina-texto metodo",
      div(class = "cabecera", div(class = "cab-texto", h2(class = "pregunta", "Metodología"),
        p(class = "lectura-p", "Datos, definiciones y límites del análisis, y las decisiones de diseño del tablero."))),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(4, 4, 4)),
        card(card_header("Datos"),
          tags$dl(class = "preguntas",
            tags$dt("Inside Airbnb"), tags$dd("Cinco cortes trimestrales de la Ciudad de México, de junio de 2025 a junio de 2026. Los cuatro de 2023 sirven para saber si un anuncio ya había existido y como referencia: marzo → junio de 2023, sin Mundial."),
            tags$dt("Censo 2020, INEGI"), tags$dd("Viviendas particulares habitadas por manzana, sumadas por zona."),
            tags$dt("Entorno urbano"), tags$dd("112 variables de datos abiertos por zona: actividad económica, valor del suelo, movilidad, áreas verdes, seguridad y servicios. Con ellas se forman seis perfiles urbanos (K-means), sin usar datos de Airbnb."),
            tags$dt("Comparación central"), tags$dd("Corte del 30 de marzo contra el del 15 de junio de 2026, cuatro días después del partido inaugural."))),
        card(card_header("Definiciones"),
          tags$dl(class = "preguntas",
            tags$dt("Ya estaban"), tags$dd("Anuncios de junio que aparecían en marzo."),
            tags$dt("Reaparecen"), tags$dd("No estaban en marzo, pero sí en un corte anterior."),
            tags$dt("Nunca vistos"), tags$dd("No aparecen en ningún corte anterior."),
            tags$dt("Entraron"), tags$dd("Reaparecen más nunca vistos."),
            tags$dt("Anillo"), tags$dd("Distancia en línea recta al Estadio Azteca: 0 a 3, 3 a 6, 6 a 10, 10 a 15 y más de 15 km."),
            tags$dt("Zona"), tags$dd("Hexágono H3 de resolución 8, de unos 0.7 km²."),
            tags$dt("Presión"), tags$dd("Alojamientos completos por cada 1,000 viviendas habitadas, en zonas con al menos 200 viviendas. Las zonas se agrupan por la de marzo de 2026: pocos (menos de 5), algunos (5 a 19) y muchos (20 o más)."))),
        card(card_header("Límites"),
          tags$dl(class = "preguntas",
            tags$dt("Oferta, no reservas"), tags$dd("Se ven los anuncios publicados, no la ocupación ni los ingresos."),
            tags$dt("Coincidencia, no causa"), tags$dd("2023 muestra el mismo periodo sin Mundial, pero no hay cortes de 2024 ni otro año con un evento igual."),
            tags$dt("Un solo corte después"), tags$dd("El corte de septiembre de 2026 dirá cuántos anuncios se quedan."),
            tags$dt("Ubicación aproximada"), tags$dd("Inside Airbnb desplaza las coordenadas unos cientos de metros."),
            tags$dt("Precio de lista"), tags$dd("Es el publicado, no el pagado; solo se compara dentro de junio de 2026."),
            tags$dt("Presión, no desplazamiento"), tags$dd("Un anuncio no es una vivienda perdida, y la vivienda es de 2020.")))),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(8, 4)),
        card(card_header("Preguntas de diseño"),
          div(class = "diseno-2",
            tags$dl(class = "preguntas",
              tags$dt("¿Para quién?"), tags$dd("Quien diseña o evalúa la regulación de la renta corta en la ciudad y en las alcaldías."),
              tags$dt("¿Para qué?"), tags$dd("Saber cuánto y dónde creció la oferta antes del Mundial, quién la publicó y si llegó a zonas con vivienda presionada.")),
            tags$dl(class = "preguntas",
              tags$dt("¿Qué tipo de tablero?"), tags$dd("Analítico: la ciudad completa primero, después el detalle por alcaldía y por zona."),
              tags$dt("¿Qué contexto?"), tags$dd("Cada cifra se compara con marzo de 2026, con junio de 2025 o con el total de la ciudad.")))),
        card(card_header("Metas de los ODS"),
          div(class = "ods-meta", div(class = "num", "8.9"), div(tags$b("Turismo sostenible"), "Recibir al visitante y generar ingresos locales.")),
          div(class = "ods-meta", div(class = "num", "11.1"), div(tags$b("Vivienda adecuada y asequible"), "Que la renta corta no retire vivienda donde ya escasea.")))),
      card(class = "mt-3", card_header("Lineamientos del proyecto"),
        div(class = "requisitos",
          div(tags$b("Tendencia"), "Anuncios por corte, de la ciudad o de una alcaldía (El Mundial)."),
          div(tags$b("Caja o violín"), "Precio por noche en cada anillo, con opción de violín (Cuánto piden)."),
          div(tags$b("Mapas con variable categórica"), "Anillo de distancia al estadio (El Mundial); nivel de presión y perfil urbano (Vivienda)."),
          div(tags$b("Red"), "Alcaldías unidas por las mismas cuentas (Quién entró)."),
          div(tags$b("Mapa Leaflet que modifica una gráfica"), "Un clic en una alcaldía recalcula cifras, serie y barras por anillo (El Mundial)."),
          div(tags$b("Tabla DT"), "Una fila por alcaldía; un clic en la tabla o en el mapa muestra sus zonas (Alcaldías)."))),
      fuente("Fuentes: Inside Airbnb; Censo de Población y Vivienda 2020, INEGI; datos abiertos de la Ciudad de México. Código: scripts/preparar_mundial.py y app/preparar_datos.R.")))
)

# ================================================================ servidor
server <- function(input, output, session) {

  # ------------------------------------------------ 1. El Mundial
  ambos <- reactive({ a <- input$alcaldia %||% CIUDAD; list("2026" = resumen(a, "2026"), "2023" = resumen(a, "2023")) })
  per <- reactive(input$periodo %||% "2026")
  sel <- reactive(ambos()[[per()]])
  otro <- reactive(ambos()[[setdiff(names(PERIODOS), per())]])
  output$mapa <- renderLeaflet(mapa_mundial())
  observeEvent(input$mapa_shape_click, {
    id <- input$mapa_shape_click$id
    if (!is.null(id) && id %in% ALCALDIAS) updateSelectInput(session, "alcaldia", selected = if (identical(id, input$alcaldia)) CIUDAD else id)
  })
  observeEvent(input$mapa_marker_click, {
    id <- input$mapa_marker_click$id; if (is.null(id)) return(); k <- strsplit(id, "_", fixed = TRUE)[[1]]   # nivel, periodo, zona
    if (length(k) != 3 || !k[2] %in% names(CAPAS)) return()
    d <- if (k[1] == "z7") CAPAS[[k[2]]]$z7 else CAPAS[[k[2]]]$z8; a <- d$alcaldia[d$zona == k[3]][1]
    if (length(a) && !is.na(a)) updateSelectInput(session, "alcaldia", selected = a)
  })
  observeEvent(input$volver, updateSelectInput(session, "alcaldia", selected = CIUDAD))
  observeEvent(input$alcaldia, {
    p <- leafletProxy("mapa") |> clearGroup("sel")
    if (input$alcaldia == CIUDAD) return(flyToBounds(p, -99.25, 19.25, -99.04, 19.50))
    g <- alcaldias[alcaldias$alcaldia == input$alcaldia, ]; b <- st_bbox(g)
    addPolylines(p, data = g, group = "sel", color = COL$ink, weight = 2.4, opacity = 1, options = pathOptions(pane = "lineas", interactive = FALSE)) |>
      flyToBounds(b[["xmin"]], b[["ymin"]], b[["xmax"]], b[["ymax"]])
  }, ignoreInit = TRUE)

  # El recuadro del mapa dice qué periodo se ve y cuántos anuncios entraron en la selección.
  observeEvent(list(input$periodo, input$alcaldia), {
    leafletProxy("mapa") |> removeControl("periodo_et") |>
      addControl(rotulo_periodo(sel()), position = "topright", layerId = "periodo_et", className = "info legend periodo-et")
  }, ignoreInit = TRUE)
  output$m_kpis <- renderUI({
    r <- sel(); o <- otro(); c1 <- r$anillos[1, ]; c1o <- o$anillos[1, ]
    tono <- if (r$per == "2026") "presion" else NULL
    a <- r$anillos[!is.na(r$anillos$crec), ]; mejor <- a[which.max(a$crec), ]
    div(class = "kpi-grid",
      div(class = "kpi kpi-sel", div(class = "kpi-et", "Selección"), div(class = "sel-nombre", r$et),
          div(class = "kpi-ctx", if (r$nombre == CIUDAD) "16 alcaldías · clic en una del mapa" else actionLink("volver", "Volver a toda la ciudad"))),
      kpi(paste("Anuncios en junio de", r$per), num(r$jun), sprintf("%s %% frente a marzo (%s) · en %s: %s %%", signo(100 * (r$jun / r$mar - 1)), num(r$mar),
                                                               o$per, signo(100 * (o$jun / o$mar - 1))), tono = tono),
      kpi("Entraron (no estaban en marzo)", num(r$entran),
          if (r$per == "2026") sprintf("%s nunca vistos · salen %s", num(r$nuevos), num(r$salen)) else sprintf("salen %s · en 2026 entraron %s", num(r$salen), num(o$entran)), tono = tono),
      if (!is.na(c1$crec)) kpi("A menos de 3 km del estadio", paste0(signo(c1$crec), " %"),
                               sprintf("%s → %s · en %s: %s", num(c1$marzo), num(c1$junio), o$per, if (is.na(c1o$crec)) "pocos anuncios" else paste0(signo(c1o$crec), " %")), tono = tono)
      else if (nrow(mejor)) kpi("Anillo que más creció", paste0(signo(mejor$crec), " %"), sprintf("%s del estadio: %s → %s", mejor$anillo, num(mejor$marzo), num(mejor$junio)))
      else kpi("Anillo que más creció", "—", "pocos anuncios en cada anillo"))
  })
  output$serie_titulo <- renderText({
    b <- ambos(); g <- function(r) signo(100 * (r$jun / r$mar - 1))
    sprintf("%s: %s %% en 2026 y %s %% en 2023", b[["2026"]]$et, g(b[["2026"]]), g(b[["2023"]]))
  })
  output$serie <- renderPlotly(grafica_serie(SERIE_TODA |> filter(alcaldia == sel()$nombre), per()))
  output$anillos_titulo <- renderText({
    b <- ambos(); c26 <- b[["2026"]]$anillos$crec[1]; c23 <- b[["2023"]]$anillos$crec[1]
    if (!is.na(c26) && !is.na(c23)) sprintf("A menos de 3 km: %s %% en 2026, %s %% en 2023", signo(c26), signo(c23))
    else "Crecimiento por distancia al estadio, 2026 y 2023"
  })
  output$anillos <- renderPlotly(grafica_anillos(ambos()[["2026"]], ambos()[["2023"]]))

  # ------------------------------------------------ 2. Alcaldías
  alc_sel <- reactiveVal(NA_character_)
  tabla_d <- ALC |> transmute(`Alcaldía` = alcaldia, Marzo = marzo, Junio = junio, Cambio = cambio, `Cambio %` = round(cambio_pct),
                              Entran = nuevos + reap, `Sin reseñas` = round(sin))
  output$tabla <- renderDT({
    datatable(tabla_d, rownames = FALSE, selection = "single", class = "compact hover",
              options = list(paging = FALSE, dom = "t", order = list(list(3, "desc")),
                             columnDefs = list(list(className = "dt-right", targets = 1:6)))) |>
      formatRound(c("Marzo", "Junio", "Cambio", "Entran"), digits = 0, mark = ",") |>
      formatString(c("Cambio %", "Sin reseñas"), suffix = " %") |>
      formatStyle("Cambio", fontWeight = 700, color = COL$oferta) |>
      formatStyle("Alcaldía", fontWeight = 600, color = COL$ink)
  })
  tabla_proxy <- dataTableProxy("tabla")
  observeEvent(input$tabla_rows_selected, {
    a <- tabla_d$`Alcaldía`[input$tabla_rows_selected]
    if (!identical(a, alc_sel())) alc_sel(a)
  })
  observeEvent(input$tabla_rows_selected, if (!length(input$tabla_rows_selected)) alc_sel(NA_character_), ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(input$mapa_alc_shape_click, {
    id <- input$mapa_alc_shape_click$id
    if (is.null(id) || !id %in% ALC$alcaldia) return()
    a <- if (identical(id, alc_sel())) NA_character_ else id
    alc_sel(a)
    selectRows(tabla_proxy, if (is.na(a)) NULL else match(a, tabla_d$`Alcaldía`))
  })
  output$a_mapa_titulo <- renderText(if (is.na(alc_sel())) "Aumento de anuncios por alcaldía" else sprintf("%s: cambio de anuncios por zona", alc_sel()))
  output$a_mapa_sub <- renderText(if (is.na(alc_sel())) "Marzo → junio de 2026. Clic en una alcaldía para ver sus zonas."
                                  else "Hexágonos de 0.7 km², marzo → junio de 2026. Clic de nuevo para volver a la ciudad.")
  output$mapa_alc <- renderLeaflet({
    lab <- lapply(sprintf("<b>%s</b><br>%s → %s anuncios (%s %%)", ALC_MAPA$alcaldia, num(ALC_MAPA$marzo), num(ALC_MAPA$junio), signo(ALC_MAPA$cambio_pct)), HTML)
    leaflet(options = leafletOptions(zoomSnap = .25, zoomDelta = .5, minZoom = 9, attributionControl = FALSE)) |>
      addMapPane("hex", zIndex = 420) |> addMapPane("rotulos", zIndex = 440) |>
      addTiles("https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}",
               options = tileOptions(maxZoom = 16, opacity = 1)) |>
      addPolygons(data = ALC_MAPA, layerId = ~alcaldia, fillColor = ~pal_alc(cambio), fillOpacity = .58, color = "#ffffff", weight = 1.6, opacity = 1,
                  label = lab, highlightOptions = highlightOptions(weight = 2.4, color = COL$ink, bringToFront = FALSE)) |>
      addLabelOnlyMarkers(lng = ROT_ALC$x, lat = ROT_ALC$y, label = lapply(ROT_ALC$txt, HTML), group = "rotulos",
                          options = markerOptions(pane = "rotulos", interactive = FALSE),
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center", className = "rotulo-cifra")) |>
      addLegend("bottomright", colors = PAL_ALC, labels = ETQ_ALC, opacity = .9, title = HTML("Anuncios más,<br>marzo → junio"), layerId = "ley_alc") |>
      fitBounds(-99.33, 19.13, -98.95, 19.57) |>
      htmlwidgets::onRender("function(el) { var m = this;
        m.on('tooltipopen', function(e) { m.eachLayer(function(l) { var t = l.getTooltip && l.getTooltip();
          if (t && !t.options.permanent && t !== e.tooltip && l.isTooltipOpen()) l.closeTooltip(); }); });
        el.addEventListener('mouseleave', function() { m.eachLayer(function(l) { var t = l.getTooltip && l.getTooltip();
          if (t && !t.options.permanent && l.isTooltipOpen()) l.closeTooltip(); }); }); }")
  })
  observeEvent(alc_sel(), {
    a <- alc_sel(); p <- leafletProxy("mapa_alc") |> clearGroup("hex") |> clearGroup("sel") |> removeControl("ley_hex")
    if (is.na(a)) { showGroup(p, "rotulos")
      p <- addLegend(p, "bottomright", colors = PAL_ALC, labels = ETQ_ALC, opacity = .9, title = HTML("Anuncios más,<br>marzo → junio"), layerId = "ley_alc")
      return(flyToBounds(p, -99.33, 19.13, -98.95, 19.57)) }
    g <- ALC_MAPA[ALC_MAPA$alcaldia == a, ]; b <- st_bbox(g)
    z <- HEX_CAMBIO[HEX_CAMBIO$alcaldia %in% a, ]
    z <- suppressWarnings(st_intersection(st_make_valid(z), st_geometry(st_make_valid(g))))
    z$et <- lapply(sprintf("<b>Zona en %s</b><br>%s → %s anuncios<br>%s nuevos o que reaparecen", a, num(z$marzo), num(z$junio), num(z$entran)), HTML)
    p |> hideGroup("rotulos") |> removeControl("ley_alc") |>
      addPolygons(data = ALC_MAPA, group = "sel", fillColor = "#ffffff", fillOpacity = ifelse(ALC_MAPA$alcaldia == a, .7, .55), stroke = FALSE,
                  options = pathOptions(interactive = FALSE)) |>
      addPolygons(data = z, group = "hex", fillColor = ~pal_hex(cambio), fillOpacity = .62, color = "#ffffff", weight = 1.2, opacity = .9, label = ~et,
                  options = pathOptions(pane = "hex"), highlightOptions = highlightOptions(weight = 2, color = COL$ink, bringToFront = FALSE)) |>
      addPolylines(data = g, group = "sel", color = COL$ink, weight = 2.6, opacity = 1, options = pathOptions(pane = "rotulos", interactive = FALSE)) |>
      addLegend("bottomleft", colors = PAL_HEX, labels = ETQ_HEX, opacity = .92, title = HTML("Zonas: cambio<br>de anuncios"), layerId = "ley_hex") |>
      flyToBounds(b[["xmin"]], b[["ymin"]], b[["xmax"]], b[["ymax"]])
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  output$alc_barras <- renderPlotly({
    foco <- alc_sel()
    d <- ALC |> arrange(cambio) |> mutate(et = paste0(ETQ_RED(alcaldia), "  "))
    d$et <- factor(d$et, levels = d$et)
    col <- ifelse(d$alcaldia %in% TOP4$alcaldia, COL$oferta, COL$gris_l); col[d$alcaldia %in% foco] <- COL$presion
    plot_ly(d, y = ~et, x = ~cambio, type = "bar", orientation = "h", marker = list(color = col),
            text = ~signo(cambio), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 10.5, color = COL$ink),
            customdata = ~sprintf("%s → %s", num(marzo), num(junio)), hovertemplate = "%{y}: %{customdata}<extra></extra>") |>
      tema(FALSE) |> layout(xaxis = list(title = "", range = c(min(0, d$cambio) * 1.3, max(d$cambio) * 1.18), tickformat = ",", showticklabels = FALSE),
                            yaxis = list(title = "", tickfont = list(size = 10.5, color = COL$ink)), bargap = .22, margin = list(l = 6, r = 14, t = 2, b = 2))
  })

  # ------------------------------------------------ 3. Quién entró
  output$q_sin <- renderPlotly({
    d <- SIN |> mutate(et = factor(et, levels = rev(et)))
    plot_ly(d, y = ~et, x = ~pct, type = "bar", orientation = "h",
            marker = list(color = c(nuevo = COL$presion, reaparece = COL$presion_l, permanece = COL$gris_l)[d$estado]),
            text = ~pct(pct), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 12.5, color = COL$ink),
            customdata = ~num(n), hovertemplate = "%{y}: %{x:.1f} % de %{customdata} anuncios<extra></extra>") |>
      tema(FALSE) |> layout(bargap = .35, xaxis = list(title = "", ticksuffix = " %", range = c(0, 75)),
                            yaxis = list(title = "", ticksuffix = "   ", tickfont = list(size = 12, color = COL$ink)))
  })
  output$q_tam <- renderPlotly({
    plot_ly(TAM, x = ~tamano, y = ~pct, color = ~grupo, colors = c(COL$oferta, COL$gris_l), type = "bar",
            text = ~pct(pct), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 11, color = COL$ink),
            hovertemplate = "%{x}: %{y:.1f} %<extra></extra>") |>
      tema() |> layout(barmode = "group", bargap = .3, bargroupgap = .06, yaxis = list(title = "", ticksuffix = " %", range = c(0, 52)),
                       xaxis = list(title = "", tickfont = list(size = 11.5, color = COL$ink)), legend = list(y = 1.15))
  })
  output$q_red <- renderVisNetwork({
    n <- red$nodos; e <- red$aristas[red$aristas$cuentas >= 15, ]
    n <- n[n$alcaldia %in% unique(c(e$desde, e$hasta)) | n$anuncios > 1500, ]
    rampa <- colorRamp(c("#dbe4ee", "#4f7aa8", "#16375a"))
    nodes <- data.frame(id = n$alcaldia, label = ETQ_RED(n$alcaldia), value = n$anuncios,
                        title = sprintf("<b>%s</b><br>%s anuncios<br>%s de cuentas con varios anuncios", n$alcaldia, num(n$anuncios), pct(n$multi_pct)),
                        color.background = rgb(rampa(pmin(n$multi_pct, 75) / 75), maxColorValue = 255), color.border = "#16375a",
                        font.size = 15, font.face = "Inter", font.color = COL$text, font.background = "rgba(255,255,255,.85)")
    fuerte <- e$cuentas >= quantile(e$cuentas, .8)
    edges <- data.frame(from = e$desde, to = e$hasta, value = e$cuentas, title = sprintf("%s – %s: %s cuentas", e$desde, e$hasta, e$cuentas),
                        color = ifelse(fuerte, COL$presion, "#d5d9de"))
    visNetwork(nodes, edges) |>
      visNodes(shape = "dot", scaling = list(min = 10, max = 62), borderWidth = 1) |>
      visEdges(smooth = FALSE, scaling = list(min = 1, max = 12)) |>
      visPhysics(solver = "forceAtlas2Based", forceAtlas2Based = list(gravitationalConstant = -140, springLength = 170, avoidOverlap = .6),
                 stabilization = list(iterations = 600)) |>
      visEvents(stabilizationIterationsDone = "function(){ this.setOptions({physics:false}); this.fit(); }") |>
      visLayout(randomSeed = 11) |> visInteraction(hover = TRUE, tooltipDelay = 80, zoomView = FALSE) |>
      visOptions(highlightNearest = list(enabled = TRUE, degree = 1, hover = FALSE))
  })

  # ------------------------------------------------ 4. Cuánto piden
  pr <- reactive(precios(input$tipo %||% "todos"))
  med <- reactive(medianas(pr()))
  output$p_kpis <- renderUI({
    m <- med(); c1 <- m[m$anillo == ANILLOS[1], ]; resto <- m[m$anillo != ANILLOS[1], ]
    div(class = "kpi-grid",
      kpi("Nuevos o reaparecen, a menos de 3 km", pesos(c1$`med_Nuevos o reaparecen`), sprintf("mediana por noche · %s anuncios", num(c1$`n_Nuevos o reaparecen`)), tono = "presion"),
      kpi("Ya estaban, a menos de 3 km", pesos(c1$`med_Ya estaban`), sprintf("mediana por noche · %s anuncios", num(c1$`n_Ya estaban`))),
      kpi("Diferencia a menos de 3 km", paste0(signo(c1$dif), " %"), "en la mediana del precio de lista", tono = "presion"),
      kpi("Diferencia en los demás anillos", sprintf("%s a %s %%", signo(min(resto$dif)), signo(max(resto$dif))), "de 3 km en adelante"))
  })
  output$p_cajas <- renderPlotly({
    eje <- list(title = "", tickfont = list(size = 12, color = COL$ink))
    marcas <- c(300, 500, 1000, 2000, 5000, 10000, 20000)
    if (identical(input$forma, "violin")) {
      d <- pr() |> group_by(grupo, anillo) |> filter(precio >= quantile(precio, .02), precio <= quantile(precio, .98)) |> ungroup() |>
        mutate(lp = log10(precio), anillo = factor(anillo, ANILLOS))
      p <- plot_ly()
      for (g in c("Ya estaban", "Nuevos o reaparecen")) {
        x <- d[d$grupo == g, ]; c <- if (g == "Ya estaban") COL$gris else COL$presion
        p <- add_trace(p, type = "violin", x = x$anillo, y = x$lp, name = g, legendgroup = g, scalegroup = g, spanmode = "hard",
                       fillcolor = paste0(c, "40"), line = list(color = c, width = 1.3), points = FALSE,
                       box = list(visible = TRUE, width = .12, fillcolor = "#ffffff", line = list(color = c, width = 1)),
                       meanline = list(visible = FALSE), hoverinfo = "skip")
      }
      return(p |> tema() |> layout(violinmode = "group", violingap = .25, violingroupgap = .08, legend = list(y = 1.1), xaxis = eje,
                                   yaxis = list(title = "", tickvals = log10(marcas), ticktext = paste0("$", format(marcas, big.mark = ",", trim = TRUE)),
                                                range = log10(c(250, 12000)))))
    }
    q <- pr() |> group_by(grupo, anillo) |>
      summarise(p10 = quantile(precio, .1), q1 = quantile(precio, .25), med = median(precio), q3 = quantile(precio, .75), p90 = quantile(precio, .9), .groups = "drop")
    p <- plot_ly()
    for (g in c("Ya estaban", "Nuevos o reaparecen")) {
      x <- q[q$grupo == g, ]; c <- if (g == "Ya estaban") COL$gris else COL$presion
      p <- add_trace(p, type = "box", x = x$anillo, lowerfence = x$p10, q1 = x$q1, median = x$med, q3 = x$q3, upperfence = x$p90,
                     name = g, fillcolor = paste0(c, "40"), line = list(color = c, width = 1.6), hoverinfo = "y")
    }
    p |> tema() |> layout(boxmode = "group", boxgap = .3, boxgroupgap = .12, legend = list(y = 1.1),
                          xaxis = list(title = "", tickfont = list(size = 12, color = COL$ink)),
                          yaxis = list(type = "log", title = "", tickvals = c(300, 500, 1000, 2000, 5000, 10000, 20000),
                                       ticktext = c("$300", "$500", "$1,000", "$2,000", "$5,000", "$10,000", "$20,000"), range = log10(c(250, 12000))))
  })
  output$p_dif <- renderPlotly({
    m <- med() |> mutate(anillo = factor(anillo, ANILLOS))
    plot_ly(m, x = ~anillo, y = ~dif, type = "bar", marker = list(color = ifelse(m$anillo == ANILLOS[1], COL$presion, COL$gris_l)),
            text = ~paste0(signo(dif), " %"), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 12, color = COL$ink),
            customdata = ~sprintf("%s contra %s", pesos(`med_Nuevos o reaparecen`), pesos(`med_Ya estaban`)), hovertemplate = "%{x}: %{customdata}<extra></extra>") |>
      tema(FALSE) |> layout(bargap = .3, yaxis = list(title = "", ticksuffix = " %", range = c(min(0, m$dif) * 1.4 - 2, max(m$dif) * 1.25)),
                            xaxis = list(title = "", tickfont = list(size = 10.5, color = COL$ink)))
  })

  # ------------------------------------------------ 5. Vivienda
  pal_perfil <- colorFactor(unname(PERFIL_COL), levels = names(PERFIL_COL), na.color = "#e5e7eb")
  output$v_titulo <- renderText(if (input$capa == "perfil") "Perfil urbano de cada zona" else "Dónde ya había más Airbnb en marzo de 2026")
  output$v_sub <- renderText(if (input$capa == "perfil") "Seis perfiles formados con 112 variables urbanas, sin datos de Airbnb."
                             else "Alojamientos completos por cada 1,000 viviendas habitadas, antes del aumento. En gris, zonas con menos de 200 viviendas.")
  output$mapa_v <- renderLeaflet(mapa_base() |> fitBounds(-99.25, 19.25, -99.04, 19.50))
  v_listo <- reactiveVal(FALSE)
  observeEvent(input$mapa_v_bounds, v_listo(TRUE), once = TRUE)   # el mapa vive en una pestaña oculta al inicio
  observe({
    req(v_listo())
    z <- zonas |> left_join(ENTRA_Z, by = "h3_8") |> mutate(entran = coalesce(entran, 0L), banda = banda_de(pres_mar))
    perf <- input$capa == "perfil"
    z$relleno <- if (perf) pal_perfil(z$perfil) else ifelse(z$comparable, unname(BANDA_COL[as.character(z$banda)]), "#e5e7eb")
    z$et <- lapply(sprintf("<b>%s</b> · %s Airbnb en marzo<br>%s completos por 1,000 viviendas en marzo, %s en junio<br>%s anuncios entraron, marzo → junio<br>perfil %s",
                           coalesce(z$alcaldia, "Zona"), ifelse(z$comparable, tolower(as.character(z$banda)), "sin calcular:"),
                           ifelse(z$comparable, num(z$pres_mar, 1), "menos de 200 viviendas;"), ifelse(z$comparable, num(z$presion, 1), "—"),
                           num(z$entran), coalesce(z$perfil, "sin asignar")), HTML)
    p <- leafletProxy("mapa_v", data = z) |> clearGroup("hex") |> clearControls() |>
      addPolygons(group = "hex", fillColor = ~relleno, fillOpacity = if (perf) .85 else .8, color = "#fff", weight = .4, opacity = .8, label = ~et,
                  highlightOptions = highlightOptions(weight = 2, color = COL$ink, bringToFront = FALSE))
    if (perf) addLegend(p, "bottomright", colors = unname(PERFIL_COL), labels = paste0(names(PERFIL_COL), ". ", PERFIL_NOM[names(PERFIL_COL)]), opacity = .9, title = "Perfil urbano")
    else addLegend(p, "bottomright", colors = rev(unname(BANDA_COL)), labels = rev(unname(BANDA_ET)), opacity = .9, title = HTML("Airbnb completos por<br>1,000 viviendas, marzo"))
  })
  # Por grupo de zonas: parte de las viviendas de la ciudad contra parte de los anuncios que entraron.
  output$v_reparto <- renderPlotly({
    b <- VB |> mutate(et = factor(sprintf("%s Airbnb<br><span style='color:#6b7280'>%s zonas · 1 por cada %s viviendas</span>", banda, zonas, num(uno_mar)),
                                  sprintf("%s Airbnb<br><span style='color:#6b7280'>%s zonas · 1 por cada %s viviendas</span>", banda, zonas, num(uno_mar))))
    plot_ly(b, y = ~et) |>
      add_bars(x = ~entran_pct, name = "Anuncios que entraron", orientation = "h", marker = list(color = COL$presion),
               text = ~pct(entran_pct), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 13, color = COL$presion),
               hovertemplate = "%{x:.1f} % de los anuncios que entraron<extra></extra>") |>
      add_bars(x = ~viv_pct, name = "Viviendas de la ciudad", orientation = "h", marker = list(color = COL$vivienda),
               text = ~pct(viv_pct), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 13, color = COL$vivienda),
               hovertemplate = "%{x:.1f} % de las viviendas<extra></extra>") |>
      tema(FALSE) |> layout(barmode = "group", bargap = .28, bargroupgap = .08,
                            xaxis = list(title = "", range = c(0, 100), showgrid = FALSE, showticklabels = FALSE),
                            yaxis = list(title = "", ticksuffix = "  ", tickfont = list(size = 12, color = COL$ink)))
  })
  output$v_tasa <- renderPlotly({
    b <- VB |> mutate(et = factor(paste(banda, "Airbnb en marzo"), paste(BANDAS, "Airbnb en marzo")))
    plot_ly(b, x = ~et, y = ~x1000, type = "bar", marker = list(color = unname(BANDA_COL[as.character(b$banda)])),
            text = ~num(x1000, 1), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 14, color = COL$ink),
            customdata = ~sprintf("%s anuncios en %s zonas con %s viviendas", num(entran), zonas, num(viviendas)), hovertemplate = "%{customdata}<extra></extra>") |>
      tema(FALSE) |> layout(bargap = .5, yaxis = list(title = "", range = c(0, max(b$x1000) * 1.22)),
                            xaxis = list(title = "", tickfont = list(size = 12, color = COL$ink)))
  })

  # ------------------------------------------------ 6. Qué haríamos
  ir_a <- function(destino, texto) tags$a(href = "#", class = "enlace",
    onclick = sprintf("document.querySelector('a[data-value=\"%s\"]').click(); return false;", destino), texto)
  # Barras mínimas: cada una con su etiqueta, su ancho (0 a 100) y su cifra.
  barras <- function(...) div(class = "mini-barras", lapply(list(...), function(b) div(class = "mb-fila",
    span(class = "mb-et", b$et), div(class = "mb-pista", div(class = "mb-barra", style = sprintf("width:%.1f%%;background:%s", b$v, b$col))),
    span(class = "mb-v", style = sprintf("color:%s", b$col), b$txt))))
  columnas <- function(valores, etiquetas, color) {
    m <- max(valores); n <- length(valores)
    div(class = "mini-col", lapply(seq_len(n), function(k) div(class = "mc",
      span(class = "mc-v", style = if (k == n) sprintf("color:%s", color) else NULL, num(valores[k])),
      div(class = "mc-barra", style = sprintf("height:%.0f%%;background:%s", 72 * valores[k] / m, if (k == n) color else "#cfd5dd")),
      span(class = "mc-et", etiquetas[k]))))
  }
  hallazgo <- function(pregunta, titulo, grafica, linea, destino, pagina) div(class = "hallazgo-c",
    p(class = "h-preg", pregunta), h3(class = "h-tit", HTML(titulo)), grafica, p(class = "h-dec", HTML(linea)), ir_a(destino, paste("Ver", pagina)))
  output$propuesta <- renderUI({
    s <- S0 |> filter(corte >= JUN25); c1 <- MED0[1, ]; mx <- max(c1$`med_Nuevos o reaparecen`, c1$`med_Ya estaban`)
    crec26 <- 100 * (R0$jun / R0$mar - 1); crec23 <- 100 * (R23$jun / R23$mar - 1); cerca23 <- R23$anillos$crec[1]
    div(class = "hallazgos hallazgos-2",
      hallazgo("1 · ¿Cuánto creció?", sprintf("%s %% en un solo trimestre", signo(crec26)),
               columnas(s$anuncios, s$etiqueta, COL$presion),
               sprintf("De marzo a junio de 2026. En las mismas fechas de 2023 creció %s.", pct(crec23)), "mundial", "El Mundial"),
      hallazgo("2 · ¿Dónde?", "Junto al estadio, más del doble",
               barras(list(et = "A menos de 3 km, 2026", v = 100, txt = paste0(signo(CERCA$crec), " %"), col = COL$presion),
                      list(et = "A más de 15 km, 2026", v = 100 * LEJOS$crec / CERCA$crec, txt = paste0(signo(LEJOS$crec), " %"), col = COL$oferta),
                      list(et = "A menos de 3 km, 2023", v = 100 * max(cerca23, 0) / CERCA$crec, txt = paste0(signo(cerca23), " %"), col = COL23)),
               sprintf("Cuatro alcaldías suman %s del aumento.", pct(TOP4_PCT)), "alcaldias", "Alcaldías"),
      hallazgo("3 · ¿Quién entró?", "Seis de cada diez nunca vistos, sin reseñas",
               barras(list(et = "Nunca vistos", v = SIN$pct[1], txt = pct(SIN$pct[1]), col = COL$presion),
                      list(et = "Ya estaban", v = SIN$pct[3], txt = pct(SIN$pct[3]), col = COL$gris)),
               sprintf("%s de los nunca vistos viene de cuentas con un solo anuncio.", pct(tam("Nunca vistos", "1"))), "quien", "Quién entró"),
      hallazgo("4 · ¿Cuánto piden?", sprintf("Cerca del estadio piden %s más", pct(c1$dif)),
               barras(list(et = "Nuevos o reaparecen, a menos de 3 km", v = 100 * c1$`med_Nuevos o reaparecen` / mx, txt = pesos(c1$`med_Nuevos o reaparecen`), col = COL$presion),
                      list(et = "Ya estaban, a menos de 3 km", v = 100 * c1$`med_Ya estaban` / mx, txt = pesos(c1$`med_Ya estaban`), col = COL$gris)),
               "Mediana por noche. De 6 km en adelante piden lo mismo o menos.", "precio", "Cuánto piden"),
      hallazgo("5 · ¿Y la vivienda?", "La presión está en el centro",
               barras(list(et = "Centro, junio", v = 100, txt = num(VIV_JUN[["centro"]]), col = COL$presion),
                      list(et = "Junto al estadio, junio", v = 100 * VIV_JUN[["estadio"]] / VIV_JUN[["centro"]], txt = num(VIV_JUN[["estadio"]]), col = COL$oferta),
                      list(et = "Promedio de la ciudad", v = 100 * VIV_JUN[["ciudad"]] / VIV_JUN[["centro"]], txt = num(VIV_JUN[["ciudad"]]), col = COL$gris)),
               sprintf("Airbnb completos por cada 1,000 viviendas. Al centro llegó %s de lo nuevo.", pct(VB_M$entran_pct)), "vivienda", "Vivienda"))
  })
}

shinyApp(ui, server)
