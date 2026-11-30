# Paquetes de R para el cuadro de mando (app/app.R) y el reporte (reporte_final.Rmd).
# Correr una vez desde entrega_final/:  Rscript paquetes_R.R
# Solo instala los que falten.

paquetes <- c(
  # cuadro de mando
  "shiny", "bslib", "leaflet", "DT", "dplyr", "ggplot2", "sf", "scales",
  "jsonlite", "htmltools", "htmlwidgets",
  # reporte
  "rmarkdown", "knitr", "tidyr", "patchwork", "ggrepel", "igraph", "ggraph",
  "magick"   # recorta los márgenes blancos de las figuras (knitr::hook_pdfcrop)
)

faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan) > 0) {
  install.packages(faltan, repos = "https://cloud.r-project.org")
} else {
  message("Todos los paquetes ya están instalados.")
}

# Para compilar el PDF también hacen falta Pandoc y LaTeX.
# Si no tienen LaTeX:  install.packages("tinytex"); tinytex::install_tinytex()
