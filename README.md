# Airbnb en la CDMX y el Mundial 2026

Proyecto final de Visualización de Información (ITAM), Equipo 3. Esta carpeta tiene todo lo necesario para compilar el reporte técnico y correr el cuadro de mando en Shiny. Todas las rutas son relativas a esta carpeta.

## Qué contiene

| Carpeta o archivo | Qué es |
|---|---|
| `reporte_final.Rmd` | Fuente del reporte técnico. Es el único .Rmd y produce el PDF. |
| `reporte_final.pdf` | Reporte técnico compilado. |
| `app/app.R` | Cuadro de mando en Shiny: cuatro páginas narrativas y una de datos. |
| `app/data/` | Las seis tablas que lee la app. |
| `datos/` | Las tablas pequeñas y los mapas (geojson de alcaldías y de hexágonos) que lee el reporte. |
| `capturas/` | Las dos capturas del cuadro de mando que se insertan en el reporte. |
| `scripts/preparar_datos_final.py` | Genera `datos/` y `app/data/` a partir del panel de anuncios. |
| `requirements.txt` | Paquetes de Python del script. |
| `paquetes_R.R` | Instala los paquetes de R que falten. |

## Qué instalar

- **R 4.6 o más reciente.** Después, desde esta carpeta: `Rscript paquetes_R.R`.
- **Pandoc**, que viene con RStudio o se instala desde pandoc.org.
- **LaTeX**, para el PDF. Si no lo tienen, en R: `install.packages("tinytex"); tinytex::install_tinytex()`.
- **Python 3.11 o más reciente.** Solo hace falta para regenerar los datos: `python -m pip install -r requirements.txt`.

## Cómo compilar el reporte

Desde esta carpeta, en R:

```r
rmarkdown::render("reporte_final.Rmd")
```

Produce `reporte_final.pdf` en la misma carpeta. No necesita descargar nada: todo lo que lee está en `datos/` y `capturas/`.

## Cómo correr el cuadro de mando

Desde esta carpeta, en R:

```r
shiny::runApp("app")
```

Se abre en el navegador. En "2. Dónde", un clic en una alcaldía filtra las gráficas y cifras de esa pestaña y de "3. Quién y cuánto", además de la tabla de "Datos". La serie de "1. El repunte" siempre muestra el total de la ciudad. Un segundo clic en la alcaldía o el botón "Ver toda la CDMX" restablece la vista general.

## Cómo regenerar los datos (opcional)

`datos/` y `app/data/` ya vienen listos. Para generarlos desde cero hace falta el panel de anuncios `airbnb_listings_panel.parquet`, en una carpeta `datos_crudos/` dentro de esta carpeta. Después, desde esta carpeta:

```bash
python scripts/preparar_datos_final.py
```

El panel no se incluye por su tamaño. Se arma con los cortes de Inside Airbnb para la Ciudad de México, una fila por anuncio y por corte:

- **2025 y 2026**: [insideairbnb.com](https://insideairbnb.com/get-the-data/), ciudad "Mexico City", archivo `listings.csv.gz` de los cortes del 25 de junio de 2025, 27 de septiembre de 2025, 29 de diciembre de 2025, 30 de marzo de 2026 y 15 de junio de 2026.
- **2023**: Inside Airbnb ya no los ofrece gratis; usamos la copia pública en Kaggle (`hirampaulin/airbnb-mexico-city-2023`).
- **2024**: no hay microdatos disponibles.

El contexto urbano (112 variables por hexágono H3) y la vivienda del Censo 2020 tampoco se incluyen en crudo. El reporte usa solo sus resultados ya resumidos, que están en `datos/`.

## Para regenerar el PDF y el zip después de editar el texto

Desde la carpeta que contiene a `entrega_final/` (en el repositorio, `proyecto_final/`):

```bash
cd entrega_final && Rscript -e 'rmarkdown::render("reporte_final.Rmd")' && cd .. && rm -f ../../entrega_final.zip && zip -r ../../entrega_final.zip entrega_final -x '*/__pycache__/*' '*.DS_Store' '*.log' '*.tex' '*_files/*' '*/datos_crudos/*'
```

El zip queda dos carpetas arriba de `proyecto_final/`, fuera del repositorio.
