"""Captura el tablero (debe estar corriendo en http://localhost:4321) para la presentación y el reporte.

Uso, desde la raíz del repositorio:
    Rscript -e "shiny::runApp('app', port = 4321)"      # en otra terminal
    py presentacion/capturar.py

Guarda PNG a 2x en presentacion/capturas/: páginas completas (m1 a m7) y recortes de elementos.
"""
from pathlib import Path
from playwright.sync_api import sync_playwright

URL = "http://localhost:4321"
SALIDA = Path(__file__).resolve().parent / "capturas"
SALIDA.mkdir(exist_ok=True)


def esperar(page, extra=2500):
    page.wait_for_timeout(600)
    page.wait_for_function("!document.documentElement.classList.contains('shiny-busy')", timeout=90000)
    page.wait_for_timeout(extra)


def pagina(page, valor):
    page.evaluate(f"document.querySelector('a[data-value=\"{valor}\"]').click()")
    esperar(page, 3500)


def foto(page, nombre, selector=None, padding=0):
    ruta = SALIDA / f"{nombre}.png"
    if selector:
        el = page.locator(selector).first
        if padding:
            b = el.bounding_box()
            page.screenshot(path=str(ruta), clip={"x": b["x"] - padding, "y": b["y"] - padding,
                                                  "width": b["width"] + 2 * padding, "height": b["height"] + 2 * padding})
        else:
            el.screenshot(path=str(ruta))
    else:
        page.screenshot(path=str(ruta))
    print("ok", ruta.name)


def alcaldia(page, nombre):
    page.evaluate(f"$('#alcaldia')[0].selectize.setValue('{nombre}')")
    esperar(page, 4000)


with sync_playwright() as p:
    nav = p.chromium.launch(channel="chrome")
    page = nav.new_page(viewport={"width": 1600, "height": 900}, device_scale_factor=2, locale="es-MX")
    page.goto(URL)
    page.wait_for_selector("#mapa canvas, #mapa .leaflet-interactive", state="attached", timeout=120000)
    esperar(page, 4000)

    # 1. El Mundial
    foto(page, "m1_mundial")
    foto(page, "m1_serie", ".card:has(#serie)", 4)
    foto(page, "m1_anillos", ".card:has(#anillos)", 4)
    alcaldia(page, "Coyoacán")
    foto(page, "m1_coyoacan")
    alcaldia(page, "Ciudad de México")

    # 2. Alcaldías
    pagina(page, "alcaldias")
    foto(page, "m2_alcaldias")
    # Coyoacán elegida: el mapa se acerca y muestra el cambio por zona; la barra se marca en rojo.
    page.evaluate("Shiny.setInputValue('mapa_alc_shape_click', {id: 'Coyoacán', nonce: Math.random()})")
    esperar(page, 4000)
    foto(page, "m2_fila")

    # 3. Quién entró
    pagina(page, "quien")
    esperar(page, 3000)
    foto(page, "m3_quien")
    foto(page, "m3_red", ".card:has(#q_red)", 4)

    # 4. Cuánto piden
    pagina(page, "precio")
    foto(page, "m4_precio")

    # 5. Vivienda
    pagina(page, "vivienda")
    page.wait_for_selector("#mapa_v .leaflet-interactive", state="attached", timeout=60000)
    esperar(page, 3500)
    foto(page, "m5_vivienda")
    page.evaluate("$('#capa')[0].selectize.setValue('presion')")
    esperar(page, 3500)
    foto(page, "m5_presion")
    page.evaluate("$('#capa')[0].selectize.setValue('perfil')")
    esperar(page, 2500)

    # 6 y 7. Conclusiones y metodología
    pagina(page, "propuesta")
    foto(page, "m6_conclusiones")
    pagina(page, "metodo")
    foto(page, "m7_metodo")

    # Mapas grandes para portada y láminas: ventana cuadrada, sin controles de zoom, leyenda arriba a la derecha.
    page = nav.new_page(viewport={"width": 1300, "height": 1300}, device_scale_factor=2, locale="es-MX")
    page.goto(URL)
    page.wait_for_selector("#mapa canvas, #mapa .leaflet-interactive", state="attached", timeout=120000)
    esperar(page, 4000)
    page.add_style_tag(content=".leaflet-control-zoom{display:none!important}"
                               ".info.legend{font-size:15px!important;line-height:1.4!important;padding:9px 12px!important}"
                               ".info.legend strong{font-size:15px!important}"
                               ".leaflet-tooltip.rotulo-alc{font-size:14px!important}")

    def ajustar(id_mapa, oeste, sur, este, norte):
        page.evaluate(f"""() => {{
          const m = HTMLWidgets.find('#{id_mapa}').getMap();
          m.options.zoomSnap = 0.05;
          m.fitBounds([[{sur}, {oeste}], [{norte}, {este}]], {{padding: [10, 10], animate: false}});
          const ley = document.querySelector('#{id_mapa} .info.legend');
          if (ley) document.querySelector('#{id_mapa} .leaflet-top.leaflet-right').appendChild(ley);
        }}""")
        esperar(page, 3000)

    ajustar("mapa", -99.235, 19.255, -99.06, 19.49)
    foto(page, "mapa_mundial", "#mapa")

    pagina(page, "vivienda")
    page.wait_for_selector("#mapa_v .leaflet-interactive", state="attached", timeout=60000)
    esperar(page, 3000)
    ajustar("mapa_v", -99.30, 19.22, -98.98, 19.55)
    foto(page, "mapa_perfil", "#mapa_v")
    page.evaluate("$('#capa')[0].selectize.setValue('presion')")
    esperar(page, 3500)
    page.evaluate("""() => { const ley = document.querySelector('#mapa_v .info.legend');
      if (ley) document.querySelector('#mapa_v .leaflet-top.leaflet-right').appendChild(ley); }""")
    foto(page, "mapa_presion", "#mapa_v")
    nav.close()
