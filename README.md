# Airbnb en la CDMX y el Mundial 2026

Proyecto final de Visualización de Información (ITAM), Equipo 3. Repositorio: <https://github.com/EduardoGC21/analisis-airbnb-cdmx>. Esta carpeta tiene todo lo necesario para compilar el reporte técnico, correr el cuadro de mando en Shiny y abrir la presentación. Todas las rutas son relativas a esta carpeta.

## Qué contiene

| Carpeta o archivo | Qué es |
|---|---|
| `reporte_final.Rmd` | Fuente del reporte técnico. Es el único .Rmd y produce el PDF. |
| `reporte_final.pdf` | Reporte técnico compilado. |
| `app/app.R` | Cuadro de mando en Shiny: una página por pregunta de la historia del Mundial, más una de método y datos. |
| `app/datos/` | Las tablas que lee la app (`.rds`, `.csv` y, comprimidas, las de un renglón por anuncio: `.csv.gz`). |
| `app/www/` | Estilo y fuentes del cuadro de mando. |
| `app/DISENO.md` | Preguntas de diseño del cuadro de mando y las decisiones que tomamos. |
| `app/preparar_datos.R` | Genera los `.rds` de `app/datos/` a partir de los datos crudos del proyecto. |
| `presentacion/airbnb-mundial-cdmx.html` | La presentación: 14 láminas en un solo archivo, sin conexión a internet. |
| `presentacion/airbnb-mundial-cdmx.pdf` | La misma presentación en PDF. |
| `presentacion/guion.md` | Qué se ve y qué se dice en cada lámina. |
| `presentacion/construir.py`, `figuras.R`, `capturar.py`, `marco/` | Arman la presentación (ver abajo). `cifras.json` tiene las cifras que cita. |
| `datos/` | Las tablas pequeñas y los mapas (geojson de alcaldías y de hexágonos) que lee el reporte. |
| `capturas/` | Las dos capturas del cuadro de mando que se insertan en el reporte (copias de `m1_coyoacan.png` y `m2_fila.png` que genera `presentacion/capturar.py`). |
| `scripts/preparar_datos_final.py` | Genera `datos/` a partir del panel de anuncios. |
| `scripts/preparar_mundial.py` | Genera `app/datos/mundial_*.csv.gz` a partir del panel de anuncios. |
| `requirements.txt` | Paquetes de Python de los scripts y de la presentación. |
| `paquetes_R.R` | Instala los paquetes de R que falten. |

## Qué instalar

- **R 4.6 o más reciente.** Después, desde esta carpeta: `Rscript paquetes_R.R`.
- **Pandoc**, que viene con RStudio o se instala desde pandoc.org.
- **LaTeX**, para el PDF. Si no lo tienen, en R: `install.packages("tinytex"); tinytex::install_tinytex()`.
- **Python 3.11 o más reciente.** Solo hace falta para regenerar los datos o la presentación: `python -m pip install -r requirements.txt`.
- **Chrome o Edge**, solo para volver a imprimir el PDF de la presentación.

## Cómo compilar el reporte

Desde esta carpeta, en R:

```r
rmarkdown::render("reporte_final.Rmd")
```

Produce `reporte_final.pdf` en la misma carpeta. No necesita descargar nada: lee `datos/`, `capturas/` y, para que sus cifras coincidan con el tablero y la presentación, los insumos de `app/datos/` (anillos y precios de 2026, la referencia de 2023 y la vivienda por zona).

Las nueve gráficas del reporte son las mismas de la presentación, en versión sin título (`presentacion/figuras/r01_serie.png` a `r09_vivienda.png`). Las hace `presentacion/figuras.R`; si no existen, el reporte corre ese script antes de compilar.

## Cómo correr el cuadro de mando

Desde esta carpeta, en R:

```r
shiny::runApp("app")
```

Se abre en el navegador. Cada página responde una pregunta de la historia: cuánto creció la oferta antes del Mundial, dónde, quién entró, cuánto piden y qué significa para la vivienda. Un clic en una alcaldía del mapa filtra las cifras y gráficas de la página; un segundo clic, o el botón para ver toda la ciudad, regresa a la vista general.

## Cómo ver la presentación

Abrir `presentacion/airbnb-mundial-cdmx.html` en el navegador. Las flechas avanzan, `F` pone pantalla completa, `N` muestra las notas del guion y `O` la vista general. También está en PDF.

Para volver a armarla después de cambiar datos o texto, desde esta carpeta:

```bash
Rscript presentacion/figuras.R                                   # figuras y cifras: presentacion/figuras/ y presentacion/cifras.json
Rscript -e "shiny::runApp('app', port = 4321)"                   # en otra terminal, para las capturas
python -m playwright install chromium && python presentacion/capturar.py   # capturas del cuadro de mando: presentacion/capturas/
python presentacion/construir.py                                 # presentacion/airbnb-mundial-cdmx.html y .pdf
```

Las figuras y capturas (PNG) no se guardan en el repositorio: el HTML y el PDF ya las llevan dentro, y estos pasos las vuelven a generar.

## Cómo regenerar los datos (opcional)

`datos/` y `app/datos/` ya vienen listos. Para generarlos desde cero hace falta el panel de anuncios `airbnb_listings_panel.parquet`, en una carpeta `datos_crudos/` dentro de esta carpeta. Después, desde esta carpeta:

```bash
python scripts/preparar_datos_final.py   # datos/ del reporte
python scripts/preparar_mundial.py       # app/datos/mundial_*.csv.gz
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
