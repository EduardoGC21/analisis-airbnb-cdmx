# Airbnb en la Ciudad de México y el Mundial 2026

Presentación para exponer en clase. Contiene nueve diapositivas y una de respaldo con las capturas originales de Shiny.

## Cómo abrirla

Abre [index.html](index.html) en un navegador. La presentación carga el motor Reveal.js y todos los recursos desde esta carpeta. Puedes moverla o copiarla completa.

- **Flechas izquierda y derecha** o los botones de avance y retroceso para navegar.
- **Vista general** o **Escape** para seleccionar una diapositiva.
- **Presentar** para entrar en pantalla completa. **Escape** para salir.
- **Exportar PDF** para abrir la vista de impresión. En el diálogo del navegador, elige **Guardar como PDF**, orientación horizontal, sin márgenes y con gráficos de fondo. La diapositiva de respaldo es la última página.

La vista del presentador con notas se abre con **S** cuando la presentación se sirve por una dirección local. Para usarla, ejecuta lo siguiente desde <code>presentacion/</code> y abre <http://127.0.0.1:8000/>. El servidor puede funcionar sin conexión a internet.

~~~sh
python -m http.server 8000 --bind 127.0.0.1
~~~

## Cómo editarla

- [index.html](index.html) contiene el texto, las notas y las comparaciones de reseñas y tamaño de cuenta.
- [theme.css](theme.css) contiene los estilos. [presenter.js](presenter.js) y [presenter.css](presenter.css) contienen los controles y su diseño.
- [generar_graficas.py](generar_graficas.py) regenera la serie, las barras por anillo, los mapas y las cajas de precios como gráficos vectoriales escalables (SVG) en [assets](assets/). Ejecuta <code>python generar_graficas.py</code> desde esta carpeta con Python 3.11 o posterior. Las tablas de entrada ya están en [datos](../datos/) y el programa usa la biblioteca estándar. Las capturas de [Shiny](../capturas/) se copiaron completas.
- [vendor/reveal](vendor/reveal/) incluye Reveal.js 6.0.2, su licencia y el complemento de notas. Para reconstruir la copia local del motor con Node.js y npm, usa <code>npm ci</code> y después <code>npm run vendor</code>. La presentación distribuida ya incluye esos archivos.

## Fuentes

[Informe final](../reporte_final.pdf) y su [fuente editable](../reporte_final.Rmd), versión de <code>main</code> en el commit <code>b7731ae</code>. Las figuras de la presentación usan las tablas de ese informe. El saldo de Cuauhtémoc procede de [la tabla territorial del informe](../datos/aporte_alcaldias_dibujo.csv). La tabla que usa Shiny difiere en dos anuncios para esa alcaldía.

El mapa usa una proyección local aproximada centrada en el estadio. Las barras por anillo conservan las cifras del informe. Las cajas de precios se calculan en escala logarítmica con los precios positivos disponibles de junio, sin puntos atípicos y con el mismo intervalo visible que la figura 8 del informe.
