# Airbnb en la CDMX y el Mundial 2026: cuadro de mando narrativo
# Para correrlo desde entrega_final/:  shiny::runApp("app")
#
# La historia va en cuatro puntos, uno por página:
#   1. El repunte      -> la oferta cae y luego se dispara en junio de 2026
#   2. Dónde           -> mapa de Leaflet: el clic en una alcaldía cambia la gráfica y las cifras
#   3. Quién y cuánto  -> reseñas, tamaño de la cuenta y precio de los anuncios nuevos
#   4. Qué haríamos    -> lectura para quien decide dónde sumar inventario
# La página "Datos" tiene la tabla (DT) y usa la misma alcaldía elegida en el mapa.

library(shiny)     # la app en sí
library(bslib)     # páginas con barra de navegación, tarjetas y cajas de cifras
library(leaflet)   # mapa interactivo
library(DT)        # tabla interactiva
library(dplyr)     # filtrar y resumir
library(ggplot2)   # gráficas
library(sf)        # leer el contorno de las alcaldías
library(scales)    # etiquetas con comas

# ---------------------------------------------------------------- datos
# Todo vive en app/data/ y lo genera scripts/preparar_datos_final.py. Son archivos chicos.
leer <- function(f) read.csv(file.path("data", f), fileEncoding = "UTF-8", check.names = FALSE)
serie    <- leer("serie_cortes.csv")        # los nueve cortes
anuncios <- leer("anuncios_mar_jun.csv")    # un anuncio por fila (marzo y junio de 2026), sin identificadores
celdas   <- leer("celdas_mapa.csv")         # celdas de ~500 m con conteos, para el mapa
resumen  <- leer("alcaldias_resumen.csv")   # una fila por alcaldía
alc      <- st_read("data/alcaldias.geojson", quiet = TRUE)    # 16 polígonos en WGS84
clave    <- jsonlite::fromJSON("data/cifras_clave.json")        # cifras y coordenadas del estadio

alc <- left_join(alc, resumen, by = c("neighbourhood" = "alcaldia"))
celdas$nuevos_tot <- celdas$nuevos + celdas$reentran
celdas_nuevos <- celdas[celdas$nuevos_tot > 0, ]

ANILLOS <- c("0 a 3 km", "3 a 6 km", "6 a 10 km", "10 a 15 km", "más de 15 km")
anuncios$Anillo <- factor(anuncios$Anillo, levels = ANILLOS)
TODA <- "Toda la CDMX"   # nombre de la selección por defecto

# Colores del proyecto: azul para lo general y rojo para lo que destaca (el repunte, la franja junto al estadio).
# En la página 3, ROJO es siempre "Nunca vistos en el panel" (5,507) y ROJO_CLARO es
# "Nuevos o que reaparecen" (10,080: los nunca vistos más los que vuelven a aparecer).
INK <- "#202833"; MUTED <- "#687482"; ACCENT <- "#385B80"; PALE <- "#DDE3EA"; GRID <- "#E7EBEF"
ROJO <- "#B5483A"; ROJO_CLARO <- "#E0A196"

tema <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = GRID),
        axis.title = element_text(color = MUTED),
        axis.text = element_text(color = INK),
        legend.position = "top", legend.justification = "left")

meses <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
etq_fecha <- function(x) paste0(meses[as.integer(format(x, "%m"))], "\n", format(x, "%Y"))
pesos <- function(x) paste0("$", comma(round(x)))   # 1661.5 -> "$1,662"

# ---------------------------------------------------------------- gráficas (una función por gráfica)
vacia <- function(txt = "Sin anuncios con esta selección") {
  ggplot() + annotate("text", x = 0, y = 0, label = txt, color = MUTED) + theme_void()
}

# Punto 1: la serie de 2025 a 2026. En rojo el tramo de marzo a junio de 2026.
graf_serie <- function() {
  s <- serie
  s$fecha <- as.Date(s$fecha)
  s <- s[s$fecha >= as.Date("2025-01-01"), ]
  ggplot(s, aes(fecha, anuncios)) +
    geom_hline(yintercept = s$anuncios[1], linetype = "dashed", color = MUTED, linewidth = 0.4) +
    geom_line(color = ACCENT, linewidth = 1) +
    geom_line(data = tail(s, 2), color = ROJO, linewidth = 1.5) +
    geom_point(color = ACCENT, size = 2.6) +
    geom_point(data = tail(s, 1), color = ROJO, size = 3.5) +
    geom_text(aes(label = comma(anuncios), vjust = ifelse(anuncios < 25000, 2.1, -1.1)),
              size = 4.5, color = INK) +
    scale_x_date(breaks = s$fecha, labels = etq_fecha,
                 limits = as.Date(c("2025-05-01", "2026-08-01"))) +
    scale_y_continuous(labels = comma, limits = c(0, 36000), expand = c(0, 0)) +
    labs(x = NULL, y = "Anuncios") + tema
}

# Punto 2: crecimiento de marzo a junio por distancia al estadio, para la selección actual
graf_anillos <- function(d) {
  if (nrow(d) == 0) return(vacia())
  mar <- d[d$Estado %in% c("Permanece", "Sale"), ]
  jun <- d[d$Estado != "Sale", ]
  a <- data.frame(anillo = factor(ANILLOS, levels = rev(ANILLOS)),
                  marzo = as.vector(table(mar$Anillo)[ANILLOS]),
                  junio = as.vector(table(jun$Anillo)[ANILLOS]))
  a$crec <- ifelse(a$marzo > 0, (a$junio / a$marzo - 1) * 100, NA)        # sin base si no había anuncios en marzo
  signo <- ifelse(!is.na(a$crec) & a$crec >= 0, "+", "")                  # el "-" ya viene en el número
  a$etq <- ifelse(is.na(a$crec),
                  ifelse(a$junio > 0, paste0("sin base (0 a ", a$junio, ")"), "sin anuncios"),
                  paste0(signo, round(a$crec), " %  (", comma(a$marzo), " a ", comma(a$junio), ")"))
  tope <- max(a$crec, 60, na.rm = TRUE)
  piso <- min(a$crec, 0, na.rm = TRUE)                                     # negativo si alguna franja bajó
  ggplot(a, aes(crec, anillo)) +
    { if (piso < 0) geom_vline(xintercept = 0, color = MUTED, linewidth = 0.4) } +
    geom_col(aes(fill = anillo == "0 a 3 km"), width = 0.65, na.rm = TRUE) +
    # la etiqueta arranca donde termina la barra; si la barra es negativa, arranca en 0
    geom_text(aes(x = ifelse(is.na(crec), 0, pmax(crec, 0)), label = etq), hjust = -0.05, size = 4.5, color = INK) +
    scale_fill_manual(values = c(`TRUE` = ROJO, `FALSE` = ACCENT), guide = "none") +
    scale_x_continuous(limits = c(piso * 1.15, tope * 1.9), expand = c(0, 0)) +
    labs(x = "Crecimiento de marzo a junio de 2026 (%)", y = NULL) +
    tema + theme(panel.grid.major.y = element_blank())
}

# Punto 3a: porcentaje de anuncios sin reseñas. Separa los nunca vistos (rojo) de los que vuelven a aparecer
graf_resenas <- function(d) {
  d <- d[d$Estado != "Sale", ]
  if (nrow(d) == 0) return(vacia())
  r <- d |>
    group_by(Estado) |>
    summarise(n = n(), sin = mean(Reseñas == 0, na.rm = TRUE) * 100, .groups = "drop") |>
    mutate(Estado = factor(Estado, levels = c("Nuevo", "Reentra", "Permanece"),
                           labels = c("Nunca vistos\nen el panel", "Vuelven a\naparecer", "Ya estaban\nen marzo")))
  ggplot(r, aes(sin, Estado, fill = grepl("Nunca", Estado))) +
    geom_col(width = 0.6) +
    geom_text(aes(label = paste0(round(sin), " %  (", comma(n), ")")), hjust = -0.05, size = 4.5, color = INK) +
    scale_fill_manual(values = c(`TRUE` = ROJO, `FALSE` = ACCENT), guide = "none") +
    scale_x_continuous(limits = c(0, 110), expand = c(0, 0)) +
    labs(x = "Anuncios sin reseñas (%)", y = NULL) +
    tema + theme(panel.grid.major.y = element_blank())
}

# Punto 3b: tamaño de la cuenta, nunca vistos en el panel contra toda la oferta de junio
graf_cuenta <- function(d) {
  jun <- d[d$Estado != "Sale", ]
  nue <- d[d$Estado == "Nuevo", ]          # "Nuevo" en los datos = nunca visto en el panel
  if (nrow(jun) == 0 || nrow(nue) == 0) return(vacia("Sin anuncios nunca vistos con esta selección"))
  niv <- c("1 anuncio", "2 a 4", "5 a 19", "20 o más")
  pct <- function(x) as.vector(table(factor(x$`Tamaño de la cuenta`, levels = niv))) / nrow(x) * 100
  g <- data.frame(cuenta = factor(rep(niv, 2), levels = niv),
                  grupo = rep(c("Toda la oferta de junio", "Nunca vistos en el panel"), each = 4),
                  pct = c(pct(jun), pct(nue)))
  ggplot(g, aes(cuenta, pct, fill = grupo)) +
    # barras más delgadas y más separadas dentro de cada par, para que las etiquetas no se toquen
    geom_col(position = position_dodge(width = 0.85), width = 0.6) +
    geom_text(aes(label = paste0(round(pct), " %")), position = position_dodge(width = 0.85),
              vjust = -0.5, size = 4.5, color = INK) +
    scale_fill_manual(values = c(`Toda la oferta de junio` = PALE, `Nunca vistos en el panel` = ROJO), name = NULL) +
    scale_y_continuous(limits = c(0, max(g$pct) * 1.35), expand = c(0, 0),     # aire arriba para las etiquetas
                       breaks = breaks_extended(n = 3)) +                     # pocas marcas: las barras ya traen su cifra
    coord_cartesian(clip = "off") +     # si el panel queda bajo, la etiqueta más alta no se corta
    labs(x = "Anuncios que tiene la cuenta", y = "% de anuncios") +
    tema + theme(panel.grid.major.x = element_blank())
}

# Punto 3c: precio por noche, nuevos o que reaparecen (rojo claro) contra los que ya estaban, por distancia al estadio
graf_precio <- function(d) {
  d <- d[d$Estado != "Sale" & !is.na(d$`Precio por noche (MXN)`) & d$`Precio por noche (MXN)` > 0, ]
  if (nrow(d) < 10) return(vacia("Pocos anuncios con precio en esta selección"))
  d$grupo <- ifelse(d$Estado == "Permanece", "Ya estaban en marzo", "Nuevos o que reaparecen")
  ggplot(d, aes(Anillo, `Precio por noche (MXN)`, fill = grupo)) +
    geom_boxplot(outlier.shape = NA, width = 0.65, color = INK, linewidth = 0.3) +
    scale_y_log10(labels = dollar_format(prefix = "$", accuracy = 1), breaks = c(500, 1000, 2000, 4000, 8000)) +   # cada marca, el doble de la anterior
    coord_cartesian(ylim = c(250, 10000)) +
    scale_x_discrete(drop = FALSE) +
    scale_fill_manual(values = c(`Ya estaban en marzo` = PALE, `Nuevos o que reaparecen` = ROJO_CLARO), name = NULL) +
    labs(x = "Distancia al Estadio Azteca", y = "Precio por noche (MXN)") +
    tema
}

# ---------------------------------------------------------------- interfaz
# Tres niveles de texto: encabezado (el hallazgo, en negrita), gráficas y cifras, y notas en gris.
# Todas las tarjetas y cajas de cifras llevan el mismo borde discreto.
estilos <- tags$style(HTML(sprintf("
  .card, .bslib-value-box { border: 1px solid #DCE2E8 !important; box-shadow: none !important; border-radius: 8px; }
  .card-header { font-weight: 700; font-size: 18px; color: %s; background: #F6F8FA; padding: .55rem 1rem; }
  .card-footer, .nota { font-size: 13px; color: %s; padding: .45rem 1rem; }
  .nota { padding: 0 .2rem; margin-bottom: -4px; }
  .bslib-value-box .value-box-area { padding: .55rem 1rem !important; }
  .bslib-value-box .value-box-title { font-size: 14px; margin-bottom: .1rem; }
  .bslib-value-box .value-box-value { font-size: 30px; line-height: 1.15; }
  .bslib-value-box .value-box-area p:not(.value-box-title):not(.value-box-value) { font-size: 13px; color: %s; margin: .1rem 0 0 0; }
  .leaflet-control.instruccion { background: rgba(255,255,255,.92); padding: 6px 10px; border-radius: 6px;
                                 border: 1px solid #DCE2E8; font-size: 13px; color: %s; line-height: 1.35; }
", INK, MUTED, MUTED, INK)))

# Caja de cifras con su comparación en una línea gris debajo
caja <- function(titulo, valor, comparacion = NULL) {
  value_box(title = titulo, value = valor, if (!is.null(comparacion)) p(comparacion))   # sin tope de alto: si el texto ocupa dos líneas, la caja crece
}

ui <- page_navbar(
  id = "nav",                      # para saber qué pestaña está abierta (encuadre del mapa)
  title = "Airbnb en la CDMX y el Mundial 2026",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = ACCENT),
  header = estilos,
  fillable = TRUE,                 # cada página ocupa la altura de la ventana; las gráficas se estiran o encogen

  # ---- 1. El repunte
  nav_panel(
    "1. El repunte",
    layout_columns(
      fill = FALSE,
      caja("Anuncios en junio de 2026", comma(clave$anuncios_junio_2026), "Corte del 15 de junio, cuatro días después del partido inaugural"),
      caja("Contra marzo de 2026",
           paste0("+", round((clave$anuncios_junio_2026 / clave$anuncios_marzo_2026 - 1) * 100), " %"),
           paste0("En marzo había ", comma(clave$anuncios_marzo_2026), " anuncios")),
      caja("Contra junio de 2025",
           paste0("+", round((clave$anuncios_junio_2026 / clave$anuncios_junio_2025 - 1) * 100), " %"),
           paste0("En junio de 2025 había ", comma(clave$anuncios_junio_2025), " anuncios"))
    ),
    card(
      card_header("Tras caer 14 % en nueve meses, la oferta subió 38 % en solo tres"),
      plotOutput("serie"),
      card_footer("Anuncios en cada corte de Inside Airbnb; la línea punteada es el nivel de junio de 2025. Oferta visible, no reservas ni ocupación. No hay microdatos de 2024; en 2023 había entre 24,224 y 26,760 anuncios.")
    )
  ),

  # ---- 2. Dónde
  nav_panel(
    "2. Dónde",
    uiOutput("cifras", fill = FALSE),     # cifras arriba, como en la página 1
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Los anuncios nuevos o que reaparecen se concentran en el centro, pero crecen más junto al estadio"),
        leafletOutput("mapa", height = "100%"),
        card_footer("Cada círculo azul es una celda de unos 500 m: más grande, más anuncios que no estaban en marzo. Los círculos punteados rojos marcan 3, 6 y 10 km del estadio. Un segundo clic en la alcaldía la quita.")
      ),
      card(
        card_header(textOutput("h_anillos", inline = TRUE)),
        plotOutput("anillos"),
        card_footer(
          div(style = "display:flex; gap:12px; align-items:center; justify-content:space-between;",
              span("Entre paréntesis, anuncios en marzo y en junio de 2026. Sin base: no había anuncios en marzo en esa franja."),
              actionButton("reset", "Ver toda la CDMX", class = "btn-sm btn-outline-primary", style = "white-space:nowrap;"))
        )
      )
    )
  ),

  # ---- 3. Quién y cuánto
  nav_panel(
    "3. Quién y cuánto",
    div(class = "nota", textOutput("selec_texto", inline = TRUE)),
    uiOutput("cifras3", fill = FALSE),
    # Izquierda: reseñas arriba y cuenta abajo. Derecha: precio, que necesita más alto, a toda la columna.
    layout_columns(
      col_widths = c(6, 6),
      layout_columns(
        col_widths = c(12, 12),
        row_heights = c(0.9, 1.1),    # la de cuentas un poco más alta: sus etiquetas van encima de las barras
        card(card_header(textOutput("h_resenas", inline = TRUE)), plotOutput("resenas")),
        card(card_header(textOutput("h_cuenta", inline = TRUE)), plotOutput("cuenta"))
      ),
      card(card_header(textOutput("h_precio", inline = TRUE)),
           plotOutput("precio"),
           card_footer(textOutput("pie_precio")))     # el texto lo arma el servidor según la alcaldía
    )
  ),

  # ---- 4. Qué haríamos
  nav_panel(
    "4. Qué haríamos",
    card(
      fill = FALSE,     # la tarjeta mide lo que su texto, no se estira hasta el fondo
      card_header("Lectura para quien decide dónde sumar inventario para un evento grande"),
      HTML("
        <p><b>Lo que los datos sí dicen.</b> La oferta visible subió 38 % de marzo a junio de 2026 y 19 % contra junio de 2025. A menos de 3 km del Estadio Azteca más que se duplicó (+126 %), mientras que a más de 15 km creció 31 %. De los anuncios que aparecen por primera vez en el panel, el 61 % carece de reseñas y el 42 % proviene de cuentas con un solo anuncio, frente al 31 % de toda la oferta de junio.</p>
        <p><b>Qué significa para sumar inventario.</b> Cerca del estadio creció la oferta visible y se observa la mayor diferencia de medianas de precios de lista entre los anuncios nuevos o que reaparecen y los que ya estaban. La diferencia es menor entre 3 y 6 km. En los anillos más allá de 6 km, las medianas de los nuevos o que reaparecen son más bajas.</p>
        <p><b>Lo que no sabemos.</b> Inside Airbnb muestra oferta, no reservas ni ocupación, así que no podemos decir qué anuncios se llenaron ni cuánto se pagó. La coincidencia con el Mundial es una hipótesis, no una causa demostrada, y la serie no tiene 2024.</p>
        <p><b>Qué haríamos antes de decidir.</b> Para un próximo evento, estudiaríamos primero la zona a menos de 3 km del estadio. Antes de sumar inventario, compararíamos la ocupación y las tarifas efectivamente pagadas en esa zona con las del anillo de 3 a 6 km en fechas comparables.</p>
      ")
    )
  ),

  # ---- Datos
  nav_panel(
    "Datos",
    card(
      card_header("Anuncios de marzo y junio de 2026"),
      div(class = "nota", textOutput("nota_tabla", inline = TRUE)),
      DTOutput("tabla")
    )
  )
)

# ---------------------------------------------------------------- servidor
server <- function(input, output, session) {

  # La alcaldía elegida vive aquí y la comparten las páginas 2, 3 y Datos. Empieza con toda la ciudad.
  seleccion <- reactiveVal(TODA)

  # Clic en un polígono: input$mapa_shape_click$id es el layerId, o sea el nombre de la alcaldía
  observeEvent(input$mapa_shape_click, {
    clic <- input$mapa_shape_click$id
    if (!is.null(clic)) seleccion(if (identical(clic, seleccion())) TODA else clic)   # segundo clic = quitar
  })
  observeEvent(input$reset, seleccion(TODA))

  # Los anuncios de la selección actual
  datos_sel <- reactive({
    if (seleccion() == TODA) anuncios else anuncios[anuncios$Alcaldía == seleccion(), ]
  })

  # ---- Punto 1
  output$serie <- renderPlot(graf_serie(), res = 96)

  # ---- Punto 2: el mapa. La base (con paneles para ordenar las capas) se dibuja una vez ...
  output$mapa <- renderLeaflet({
    caja <- st_bbox(alc)
    leaflet(options = leafletOptions(zoomSnap = 0.25, zoomDelta = 0.5)) |>   # zooms intermedios: la ciudad llena el mapa
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      fitBounds(caja[["xmin"]], caja[["ymin"]], caja[["xmax"]], caja[["ymax"]]) |>
      addMapPane("p_alcaldias", zIndex = 410) |>      # abajo: alcaldías (aquí se hace el clic)
      addMapPane("p_celdas", zIndex = 420) |>         # arriba: celdas y anillos, que no interceptan el clic
      addCircleMarkers(data = celdas_nuevos, lng = ~celda_lon, lat = ~celda_lat,
                       radius = ~pmin(2 + sqrt(nuevos_tot) * 1.6, 16),
                       stroke = FALSE, fillColor = ACCENT, fillOpacity = 0.45,
                       options = pathOptions(pane = "p_celdas", interactive = FALSE)) |>
      addCircles(lng = clave$estadio_lon, lat = clave$estadio_lat, radius = c(3000, 6000, 10000),
                 fill = FALSE, color = ROJO, weight = 1.5, dashArray = "6",
                 options = pathOptions(pane = "p_celdas", interactive = FALSE)) |>
      addCircleMarkers(lng = clave$estadio_lon, lat = clave$estadio_lat, radius = 6,
                       color = ROJO, fillColor = ROJO, fillOpacity = 1,
                       label = "Estadio Azteca", labelOptions = labelOptions(noHide = TRUE, direction = "right"),
                       options = pathOptions(pane = "p_celdas", interactive = FALSE)) |>
      # Encuadre en el navegador: cada vez que una pestaña termina de mostrarse ("shown.bs.tab"),
      # si el mapa ya tiene ancho, recalcula su tamaño y encuadra las alcaldías.
      # (Si se encuadra con la pestaña oculta, el mapa mide 0 px y el zoom queda lejísimos.)
      htmlwidgets::onRender("
        function(el, x, b) {
          var mapa = this;
          function encuadrar() {
            if (el.offsetWidth === 0) return;
            mapa.invalidateSize();
            mapa.fitBounds([[b.ymin, b.xmin], [b.ymax, b.xmax]]);
          }
          $(document).on('shown.bs.tab', function() { setTimeout(encuadrar, 50); });
          setTimeout(encuadrar, 200);
        }", data = as.list(caja))
  })

  # El mapa está en una pestaña oculta y Shiny no lo crea hasta que se abre la página 2.
  # Si se le mandan las alcaldías antes, se pierden. Leaflet avisa que ya existe al mandar
  # input$mapa_bounds por primera vez; hasta entonces no se dibujan.
  mapa_listo <- reactiveVal(FALSE)
  observeEvent(input$mapa_bounds, mapa_listo(TRUE), once = TRUE)

  # ... y las alcaldías se redibujan con leafletProxy cuando cambia la selección.
  # La elegida lleva borde oscuro grueso y un relleno azul tenue; el recuadro de arriba la nombra.
  observe({
    req(mapa_listo())
    elegida <- alc$neighbourhood == seleccion()
    etq <- lapply(seq_len(nrow(alc)), function(i) htmltools::HTML(sprintf(
      "<b>%s</b><br>%s anuncios en junio de 2026<br>%s %% contra marzo",
      alc$neighbourhood[i], comma(alc$junio_2026[i]), round(alc$crecimiento_vs_marzo_pct[i]))))
    leafletProxy("mapa", data = alc) |>
      clearGroup("alcaldias") |>
      addPolygons(group = "alcaldias", layerId = ~neighbourhood,     # el clic devuelve el nombre
                  fillColor = ifelse(elegida, ACCENT, "#FFFFFF"), fillOpacity = ifelse(elegida, 0.18, 0.08),
                  color = ifelse(elegida, INK, "#8794A3"), weight = ifelse(elegida, 3.5, 1),
                  label = etq, options = pathOptions(pane = "p_alcaldias"),
                  highlightOptions = highlightOptions(weight = 3, color = INK)) |>
      removeControl("instruccion") |>
      addControl(htmltools::HTML(paste0("Haz clic en una alcaldía para ver sus cifras<br>Selección: ",
                                        htmltools::htmlEscape(seleccion()))),
                 position = "topright", layerId = "instruccion", className = "leaflet-control instruccion")
  })

  # ---- Encabezados: el hallazgo con toda la CDMX; un texto neutro con una alcaldía
  # (los hallazgos solo son ciertos para toda la ciudad, así que se calculan con todos los anuncios)
  hallazgo <- local({
    a <- anuncios
    mar03 <- sum(a$Anillo == "0 a 3 km" & a$Estado %in% c("Permanece", "Sale"))
    jun03 <- sum(a$Anillo == "0 a 3 km" & a$Estado != "Sale")
    nv <- a[a$Estado == "Nuevo", ]
    jun <- a[a$Estado != "Sale", ]
    list(crec03 = round((jun03 / mar03 - 1) * 100),
         uno_nv = round(mean(nv$`Tamaño de la cuenta` == "1 anuncio") * 100),
         uno_jun = round(mean(jun$`Tamaño de la cuenta` == "1 anuncio") * 100))
  })
  encabezado <- function(texto_cdmx, texto_neutro) {
    renderText(if (seleccion() == TODA) texto_cdmx else paste0(texto_neutro, ": ", seleccion()))
  }
  output$h_anillos <- encabezado(
    paste0("A menos de 3 km del estadio la oferta más que se duplicó (+", hallazgo$crec03, " %)"),
    "Crecimiento por distancia al estadio")
  output$h_resenas <- encabezado("Seis de cada diez anuncios nunca vistos aún no tienen reseñas",
                                 "Anuncios sin reseñas")
  output$h_cuenta <- encabezado(
    paste0("Los nunca vistos vienen más de cuentas con un solo anuncio (", hallazgo$uno_nv, " % contra ",
           hallazgo$uno_jun, " %)"),
    "Tamaño de la cuenta")
  output$h_precio <- encabezado("La mayor diferencia de medianas se observa a menos de 3 km del estadio",
                                "Precio por noche según la distancia")

  output$anillos <- renderPlot(graf_anillos(datos_sel()), res = 96)

  # Cifras de la selección
  output$cifras <- renderUI({
    d <- datos_sel()
    jun <- sum(d$Estado != "Sale")
    mar <- sum(d$Estado %in% c("Permanece", "Sale"))
    nuevos <- sum(d$Estado %in% c("Nuevo", "Reentra"))
    p_nuevos <- median(d$`Precio por noche (MXN)`[d$Estado %in% c("Nuevo", "Reentra")], na.rm = TRUE)
    p_ya     <- median(d$`Precio por noche (MXN)`[d$Estado == "Permanece"], na.rm = TRUE)
    layout_columns(
      fill = FALSE,
      caja("Anuncios en junio de 2026", comma(jun), seleccion()),
      caja("Contra marzo de 2026",
           if (mar > 0) paste0(ifelse(jun >= mar, "+", ""), round((jun / mar - 1) * 100), " %") else "sin base",
           paste0("En marzo había ", comma(mar), " anuncios")),
      caja("Nuevos o que reaparecen", comma(nuevos),
           if (jun > 0) paste0(round(nuevos / jun * 100), " % de la oferta de junio; no estaban en marzo")),
      caja("Precio mediano",
           if (is.finite(p_nuevos)) pesos(p_nuevos) else "sin dato",
           paste0("Nuevos o que reaparecen", if (is.finite(p_ya)) paste0("; ya estaban: ", pesos(p_ya))))
    )
  })

  # ---- Punto 3
  output$selec_texto <- renderText(paste("Selección actual:", seleccion(),
                                         "(se cambia con un clic en el mapa de la página 2)."))

  # Cifras de la página 3: una por gráfica, cada una con su comparación
  output$cifras3 <- renderUI({
    d <- datos_sel()
    nv  <- d[d$Estado == "Nuevo", ]                 # nunca vistos en el panel
    ya  <- d[d$Estado == "Permanece", ]             # ya estaban en marzo
    jun <- d[d$Estado != "Sale", ]                  # toda la oferta de junio
    pct <- function(x) if (length(x) > 0 && !all(is.na(x))) paste0(round(mean(x, na.rm = TRUE) * 100), " %") else "sin dato"
    p_nr <- median(d$`Precio por noche (MXN)`[d$Estado %in% c("Nuevo", "Reentra")], na.rm = TRUE)
    p_ya <- median(ya$`Precio por noche (MXN)`, na.rm = TRUE)
    layout_columns(
      fill = FALSE,
      caja("Nunca vistos sin reseñas", pct(nv$Reseñas == 0),
           paste0("Contra ", pct(ya$Reseñas == 0), " de los que ya estaban")),
      caja("Nunca vistos de cuentas con un solo anuncio", pct(nv$`Tamaño de la cuenta` == "1 anuncio"),
           paste0("Contra ", pct(jun$`Tamaño de la cuenta` == "1 anuncio"), " de toda la oferta de junio")),
      caja("Precio mediano",
           if (is.finite(p_nr)) pesos(p_nr) else "sin dato",
           paste0("Nuevos o que reaparecen", if (is.finite(p_ya)) paste0("; ya estaban: ", pesos(p_ya))))
    )
  })
  output$resenas <- renderPlot(graf_resenas(datos_sel()), res = 96)
  output$cuenta  <- renderPlot(graf_cuenta(datos_sel()), res = 96)
  output$precio  <- renderPlot(graf_precio(datos_sel()), res = 96)

  # Pie de la gráfica de precio: medianas de nuevos o que reaparecen contra los que ya estaban
  output$pie_precio <- renderText({
    medianas <- function(d) {
      p <- d$`Precio por noche (MXN)`
      ok <- !is.na(p) & p > 0
      nue <- p[ok & d$Estado %in% c("Nuevo", "Reentra")]
      ya  <- p[ok & d$Estado == "Permanece"]
      list(nue = median(nue), ya = median(ya), n_nue = length(nue), n_ya = length(ya))
    }
    pesos <- function(x) paste0("$", comma(round(x)))

    base <- "Precios de lista. En la escala logarítmica, duplicar un precio ocupa la misma distancia."

    m3 <- medianas(anuncios[anuncios$Anillo == "0 a 3 km", ])   # siempre de toda la CDMX
    m36 <- medianas(anuncios[anuncios$Anillo == "3 a 6 km", ])
    cdmx <- paste0(" Medianas en la CDMX de los nuevos o que reaparecen frente a los que ya estaban. ",
                   "A menos de 3 km, ", pesos(m3$nue), " frente a ", pesos(m3$ya),
                   ". Entre 3 y 6 km, ", pesos(m36$nue), " frente a ", pesos(m36$ya), ".")

    if (seleccion() == TODA) return(paste0(base, cdmx))

    m <- medianas(datos_sel())
    alc_txt <- if (m$n_nue >= 10 && m$n_ya >= 10) {
      paste0(" En ", seleccion(), ", con todas las distancias juntas: ", pesos(m$nue), " contra ", pesos(m$ya),
             " (", comma(m$n_nue), " y ", comma(m$n_ya), " anuncios con precio).")
    } else {
      paste0(" En ", seleccion(), " hay muy pocos anuncios con precio para comparar medianas.")
    }
    paste0(base, alc_txt, cdmx)
  })

  # ---- Datos: la tabla se filtra con la misma alcaldía
  output$nota_tabla <- renderText({
    paste0(comma(nrow(datos_sel())), " anuncios de ", seleccion(),
           ". Cambia la alcaldía con un clic en el mapa de la página 2. \"Sale\" son anuncios de marzo que ya no estaban en junio.")
  })

  output$tabla <- renderDT({
    datatable(
      datos_sel(), rownames = FALSE, filter = "top",
      fillContainer = TRUE,          # la tabla se desplaza dentro de la tarjeta y la paginación queda a la vista
      options = list(
        pageLength = 10, lengthMenu = c(10, 15, 25, 50),
        language = list(search = "Buscar:", lengthMenu = "Mostrar _MENU_ filas",
                        info = "Mostrando _START_ a _END_ de _TOTAL_ anuncios",
                        infoEmpty = "Sin anuncios", zeroRecords = "No hay anuncios con esos filtros",
                        paginate = list(previous = "Anterior", `next` = "Siguiente"))
      )
    ) |>
      formatCurrency("Precio por noche (MXN)", currency = "$", digits = 0) |>
      formatRound("Calificación", digits = 2)
  })
}

shinyApp(ui, server)
