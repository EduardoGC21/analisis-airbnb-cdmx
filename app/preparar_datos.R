# Prepara los insumos del tablero a partir de todos los productos del proyecto.
# Se ejecuta desde la raíz del repositorio:  Rscript --vanilla app/preparar_datos.R
# Necesita los datos crudos del proyecto (panel de anuncios, Censo 2020 y contexto urbano), que no vienen en el repositorio.
# Escribe app/datos/*.rds. No modifica ningún archivo fuente.

# Biblioteca local primero: la de OneDrive (.r-library) puede tener binarios sin descargar.
.libPaths(unique(c(file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", "4.6"), .libPaths(), normalizePath(".r-library"))))
suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tidyr); library(sf); library(h3jsr); library(jsonlite)
})
sf_use_s2(FALSE)

raiz <- normalizePath(".")
salida <- file.path(raiz, "app", "datos")
dir.create(salida, showWarnings = FALSE, recursive = TRUE)
leer_csv <- function(...) read.csv(file.path(raiz, ...), stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM")
guardar <- function(x, nombre) saveRDS(x, file.path(salida, paste0(nombre, ".rds")), compress = "xz")

CORTES <- as.Date(c("2023-03-29", "2023-06-27", "2023-09-22", "2023-12-26", "2025-06-25",
                    "2025-09-27", "2025-12-29", "2026-03-30", "2026-06-15"))
ULTIMO <- max(CORTES); MARZO <- as.Date("2026-03-30")
etiqueta_corte <- function(d) {
  meses <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
  paste(meses[as.integer(format(d, "%m"))], format(d, "%Y"))
}

# ---------------------------------------------------------------- anuncios
cat("Leyendo anuncios...\n")
a <- as.data.frame(read_parquet(file.path(raiz, "data", "processed", "airbnb_listings_panel.parquet"),
  col_select = c("snapshot_date", "listing_id", "host_id", "room_type", "is_entire_home", "accommodates",
                 "price_for_analysis_mxn", "availability_365", "number_of_reviews_ltm", "review_scores_rating",
                 "minimum_nights", "host_is_superhost", "alcaldia", "h3", "latitude", "longitude"))) |>
  mutate(corte = as.Date(snapshot_date), listing_id = as.character(listing_id), host_id = as.character(host_id)) |>
  select(-snapshot_date)
stopifnot(setequal(unique(a$corte), CORTES), nrow(a) == 233621)

celdas10 <- unique(a$h3)
padres <- data.frame(h3 = celdas10, h3_8 = unlist(get_parent(celdas10, res = 8)))
a <- left_join(a, padres, by = "h3")

# Tamaño de la cuenta dentro de cada corte (anuncios de la misma cuenta en ese corte)
a <- a |> group_by(corte, host_id) |> mutate(anuncios_cuenta = n(), alcaldias_cuenta = n_distinct(alcaldia)) |> ungroup() |>
  mutate(tamano = case_when(anuncios_cuenta == 1 ~ "1", anuncios_cuenta <= 4 ~ "2 a 4", anuncios_cuenta <= 19 ~ "5 a 19", TRUE ~ "20 o más"),
         tamano = factor(tamano, levels = c("1", "2 a 4", "5 a 19", "20 o más")),
         tipo = case_when(room_type == "Entire home/apt" ~ "Completo", room_type == "Private room" ~ "Habitación privada", TRUE ~ "Otro"))

# ---------------------------------------------------------------- malla H3 8, vivienda y perfiles
cat("Malla, censo y perfiles...\n")
malla <- as.data.frame(read_parquet(file.path(raiz, "reports", "analisis_integrado_v2", "malla_integrada_h3_8.parquet"),
  col_select = c("h3_8", "en_cdmx", "tvivparhab", "pobtot", "censo_ok", "indice_act", "indice_cos", "indice_mob",
                 "indice_nat", "indice_seg", "indice_vid")))
perfiles <- leer_csv("reports", "perfiles_granulares_v6", "perfiles_4_y_6.csv") |> select(h3_8, perfil = perfil_6)
subfam <- leer_csv("reports", "resultados_v11", "subfamilias_recalculadas_R.csv")
sel <- fromJSON(file.path(raiz, "reports", "perfiles_granulares_v6", "seleccion_perfiles.json"))
PERFIL_NOMBRE <- unlist(sel$nombres)

base <- malla |> left_join(perfiles, by = "h3_8") |> left_join(subfam, by = "h3_8")
celdas <- union(base$h3_8[base$en_cdmx], unique(a$h3_8))
base <- data.frame(h3_8 = celdas) |> left_join(base, by = "h3_8")

# Agregados por celda y corte
por_celda <- a |> group_by(h3_8, corte) |> summarise(
  anuncios = n(), completos = sum(is_entire_home, na.rm = TRUE), habitaciones = sum(tipo == "Habitación privada"),
  anfitriones = n_distinct(host_id), multi = sum(anuncios_cuenta > 1), grandes = sum(anuncios_cuenta >= 20),
  precio = median(price_for_analysis_mxn, na.rm = TRUE), disponibilidad = mean(availability_365, na.rm = TRUE),
  resenas_12m = sum(number_of_reviews_ltm, na.rm = TRUE), .groups = "drop")
serie_celda <- tidyr::complete(por_celda, h3_8, corte = CORTES,
  fill = list(anuncios = 0L, completos = 0L, habitaciones = 0L, anfitriones = 0L, multi = 0L, grandes = 0L, resenas_12m = 0L))

alcaldia_celda <- a |> filter(corte == ULTIMO) |> count(h3_8, alcaldia) |> group_by(h3_8) |> slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |> select(h3_8, alcaldia)
alcaldia_celda_todas <- a |> count(h3_8, alcaldia) |> group_by(h3_8) |> slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |> select(h3_8, alcaldia_hist = alcaldia)

ultimo <- serie_celda |> filter(corte == ULTIMO) |> select(-corte)
marzo <- serie_celda |> filter(corte == MARZO) |> select(h3_8, anuncios_mar = anuncios, completos_mar = completos) |>
  left_join(serie_celda |> filter(corte == as.Date("2025-06-25")) |> select(h3_8, anuncios_a = anuncios, completos_a = completos), by = "h3_8")

# Polígonos
cat("Polígonos H3...\n")
geo <- cell_to_polygon(celdas, simple = FALSE) |> rename(h3_8 = h3_address) |> st_make_valid()
city <- st_read(file.path(raiz, "data", "reference", "alcaldias_insideairbnb_2026-06-15.geojson"), quiet = TRUE) |>
  st_make_valid() |> select(alcaldia = neighbourhood)
centros <- suppressWarnings(st_centroid(geo))
alc_geo <- st_join(centros, city, join = st_within) |> st_drop_geometry() |> select(h3_8, alcaldia_geo = alcaldia)
coords <- st_coordinates(centros); centro_df <- data.frame(h3_8 = centros$h3_8, lng = coords[, 1], lat = coords[, 2])

zonas <- geo |> left_join(base, by = "h3_8") |> left_join(ultimo, by = "h3_8") |> left_join(marzo, by = "h3_8") |>
  left_join(alcaldia_celda, by = "h3_8") |> left_join(alcaldia_celda_todas, by = "h3_8") |> left_join(alc_geo, by = "h3_8") |>
  left_join(centro_df, by = "h3_8") |>
  mutate(across(c(anuncios, completos, habitaciones, anfitriones, multi, grandes, anuncios_mar, completos_mar, anuncios_a, completos_a), ~ coalesce(.x, 0L)),
         cambio_anual = anuncios - anuncios_a,
         alcaldia = coalesce(alcaldia, alcaldia_hist, alcaldia_geo),
         censo_ok = coalesce(censo_ok, FALSE),
         comparable = censo_ok & !is.na(perfil),
         viviendas = ifelse(censo_ok, tvivparhab, NA_real_),
         presion = ifelse(censo_ok, 1000 * completos / tvivparhab, NA_real_),
         cambio = anuncios - anuncios_mar,
         cambio_pct = ifelse(anuncios_mar >= 5, 100 * (anuncios - anuncios_mar) / anuncios_mar, NA_real_),
         multi_pct = ifelse(anuncios > 0, 100 * multi / anuncios, NA_real_),
         completos_pct = ifelse(anuncios > 0, 100 * completos / anuncios, NA_real_),
         predominio = case_when(anuncios == 0 ~ "Sin anuncios",
                                completos / anuncios >= .5 ~ "Mayoría alojamientos completos",
                                TRUE ~ "Mayoría habitaciones"),
         perfil_nombre = ifelse(is.na(perfil), NA, paste0(perfil, ". ", PERFIL_NOMBRE[perfil]))) |>
  select(-alcaldia_hist, -alcaldia_geo, -en_cdmx)

# Verificación contra las cifras ya publicadas del proyecto
comp <- st_drop_geometry(zonas) |> filter(comparable)
cat("Zonas comparables:", nrow(comp), " completos:", sum(comp$completos), "\n")
alta <- comp |> filter(presion >= 20)
cat(sprintf("Zonas >= 20 por mil: %d, %.1f%% completos, %.1f%% vivienda\n", nrow(alta),
            100 * sum(alta$completos) / sum(comp$completos), 100 * sum(alta$viviendas) / sum(comp$viviendas)))

guardar(st_transform(zonas, 4326), "zonas")
guardar(serie_celda, "serie_celda")
guardar(st_simplify(st_transform(city, 32614), dTolerance = 40) |> st_transform(4326), "alcaldias")

# ---------------------------------------------------------------- series por alcaldía y ciudad
cat("Series...\n")
resumen <- function(df) df |> summarise(
  anuncios = n(), completos = sum(is_entire_home, na.rm = TRUE), habitaciones = sum(tipo == "Habitación privada"),
  anfitriones = n_distinct(host_id), multi_pct = 100 * mean(anuncios_cuenta > 1), grandes_pct = 100 * mean(anuncios_cuenta >= 20),
  precio = median(price_for_analysis_mxn, na.rm = TRUE), precio_completo = median(price_for_analysis_mxn[tipo == "Completo"], na.rm = TRUE),
  disponibilidad = mean(availability_365, na.rm = TRUE), calificacion = mean(review_scores_rating, na.rm = TRUE), .groups = "drop")
serie <- bind_rows(a |> group_by(corte) |> resumen() |> mutate(alcaldia = "Ciudad de México"),
                   a |> group_by(corte, alcaldia) |> resumen()) |>
  mutate(precio = ifelse(is.nan(precio), NA, precio), etiqueta = etiqueta_corte(corte))
guardar(serie, "serie_alcaldia")
ref24 <- leer_csv("data", "reference", "airbnb_2024_published_benchmarks.csv") |>
  transmute(corte = as.Date(snapshot_date), anuncios = total_listings, completos = entire_home_count, fuente = source_title)
guardar(ref24, "referencia_2024")

# Composición por tamaño de cuenta en cada corte
tamanos <- a |> count(corte, tamano, name = "anuncios") |> group_by(corte) |> mutate(pct = 100 * anuncios / sum(anuncios)) |> ungroup()
guardar(tamanos, "tamano_cuentas")

# ---------------------------------------------------------------- flujos entre cortes
cat("Flujos...\n")
ids <- split(a$listing_id, a$corte)
alc_id <- split(setNames(a$alcaldia, a$listing_id), a$corte)
flujos <- list()
for (i in 2:length(CORTES)) {
  previo <- ids[[as.character(CORTES[i - 1])]]; actual <- ids[[as.character(CORTES[i])]]
  vistos <- unique(unlist(ids[as.character(CORTES[seq_len(i - 1)])]))
  clase <- c(setNames(ifelse(actual %in% previo, "Permanecen", ifelse(actual %in% vistos, "Reaparecen", "Primera vez")), actual),
             setNames(rep("Salen", sum(!previo %in% actual)), previo[!previo %in% actual]))
  alc <- c(alc_id[[as.character(CORTES[i])]][actual], alc_id[[as.character(CORTES[i - 1])]][previo[!previo %in% actual]])
  flujos[[i - 1]] <- data.frame(desde = CORTES[i - 1], hasta = CORTES[i], clase = unname(clase), alcaldia = unname(alc)) |>
    count(desde, hasta, alcaldia, clase, name = "anuncios")
}
flujos <- bind_rows(flujos)
flujos <- bind_rows(flujos, flujos |> group_by(desde, hasta, clase) |> summarise(anuncios = sum(anuncios), .groups = "drop") |>
                      mutate(alcaldia = "Ciudad de México")) |>
  mutate(intervalo = paste(etiqueta_corte(desde), "→", etiqueta_corte(hasta)), dias = as.numeric(hasta - desde))
guardar(flujos, "flujos")

# ---------------------------------------------------------------- precios pareados (mismo anuncio)
cat("Precios pareados...\n")
con_precio <- a |> filter(!is.na(price_for_analysis_mxn)) |> select(corte, listing_id, alcaldia, tipo, price_for_analysis_mxn)
cortes_precio <- sort(unique(con_precio$corte))
pares <- list()
for (i in 2:length(cortes_precio)) {
  x <- con_precio |> filter(corte == cortes_precio[i - 1]); y <- con_precio |> filter(corte == cortes_precio[i])
  m <- inner_join(x, y, by = "listing_id", suffix = c("_0", "_1"))
  pares[[i - 1]] <- data.frame(desde = cortes_precio[i - 1], hasta = cortes_precio[i], alcaldia = m$alcaldia_1, tipo = m$tipo_1,
                               cambio_pct = 100 * (m$price_for_analysis_mxn_1 / m$price_for_analysis_mxn_0 - 1))
}
pares <- bind_rows(pares) |> mutate(intervalo = paste(etiqueta_corte(desde), "→", etiqueta_corte(hasta)),
                                    meses = round(as.numeric(hasta - desde) / 30.4))
guardar(pares, "precios_pareados")
precios <- con_precio |> transmute(corte, alcaldia, tipo, precio = price_for_analysis_mxn)
guardar(precios, "precios")

# ---------------------------------------------------------------- red de cuentas compartidas entre alcaldías
cat("Red...\n")
red_nodos <- list(); red_aristas <- list()
for (d in as.character(CORTES)) {
  x <- a |> filter(corte == as.Date(d))
  ha <- x |> distinct(host_id, alcaldia)
  multi_hosts <- ha |> count(host_id) |> filter(n > 1) |> pull(host_id)
  red_nodos[[d]] <- x |> group_by(alcaldia) |> summarise(anuncios = n(), anfitriones = n_distinct(host_id),
    multi_pct = 100 * mean(host_id %in% multi_hosts), .groups = "drop") |> mutate(corte = as.Date(d))
  hm <- ha |> filter(host_id %in% multi_hosts)
  pares_h <- inner_join(hm, hm, by = "host_id", relationship = "many-to-many") |> filter(alcaldia.x < alcaldia.y)
  red_aristas[[d]] <- pares_h |> count(desde = alcaldia.x, hasta = alcaldia.y, name = "cuentas") |> mutate(corte = as.Date(d))
}
red_nodos <- bind_rows(red_nodos); red_aristas <- bind_rows(red_aristas)
x <- a |> filter(corte == ULTIMO); mh <- x |> distinct(host_id, alcaldia) |> count(host_id) |> filter(n > 1)
cat("Cuentas multialcaldía jun 2026:", nrow(mh), " anuncios:", sum(x$host_id %in% mh$host_id), "\n")
guardar(list(nodos = red_nodos, aristas = red_aristas), "red")

# ---------------------------------------------------------------- calificaciones por tamaño de cuenta
calif <- a |> filter(corte == ULTIMO, !is.na(review_scores_rating), tipo != "Otro") |>
  group_by(tipo, tamano) |> summarise(anuncios = n(), bajas = sum(review_scores_rating < 4.5), .groups = "drop") |>
  mutate(pct = 100 * bajas / anuncios)
guardar(calif, "calificaciones")

# ---------------------------------------------------------------- perfiles: índices y balance oferta-vivienda
indices <- leer_csv("reports", "perfiles_granulares_v6", "perfiles_6_indices.csv"); names(indices)[1] <- "perfil"
balance <- comp |> group_by(perfil) |> summarise(zonas = n(), viviendas = sum(viviendas), completos = sum(completos), .groups = "drop") |>
  mutate(vivienda_pct = 100 * viviendas / sum(viviendas), completos_pct = 100 * completos / sum(completos),
         nombre = PERFIL_NOMBRE[perfil])
guardar(list(indices = indices, balance = balance, nombres = PERFIL_NOMBRE), "perfiles")

# Anuncios del último corte, reducidos, para el mapa de puntos y la tabla
puntos <- a |> filter(corte == ULTIMO) |> transmute(listing_id, lat = latitude, lng = longitude, alcaldia, tipo, tamano,
  precio = price_for_analysis_mxn, disponibilidad = availability_365, resenas_12m = number_of_reviews_ltm, h3_8)
guardar(puntos, "anuncios_ultimo")

meta <- list(cortes = CORTES, etiquetas = etiqueta_corte(CORTES), ultimo = ULTIMO, observaciones = nrow(a),
             anuncios_unicos = n_distinct(a$listing_id), cuentas_unicas = n_distinct(a$host_id),
             variables_contexto = 112, zonas = nrow(zonas), zonas_comparables = nrow(comp),
             generado = format(Sys.time(), "%Y-%m-%d %H:%M"))
guardar(meta, "meta")
cat("Listo:", paste(list.files(salida), collapse = ", "), "\n")
