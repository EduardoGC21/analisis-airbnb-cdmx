"""Arma la presentación autónoma (HTML con fuentes, capturas y notas embebidas) y su PDF.

Uso, desde la raíz del repositorio:
    python scripts/preparar_mundial.py        # opcional: insumos de la historia (app/datos/mundial_*.csv.gz)
    Rscript presentacion/figuras.R            # figuras y cifras (presentacion/figuras/, presentacion/cifras.json)
    py presentacion/capturar.py               # capturas del tablero (debe estar corriendo)
    py presentacion/construir.py              # presentacion/airbnb-mundial-cdmx.html y .pdf

Guion de cada lámina: presentacion/guion.md.

El motor (lámina de 1920 × 1080, vista general, notas, pantalla completa, impresión a PDF) se adaptó del
de la presentación "Qué pagos revisar"; el estilo, las láminas y las figuras son propios.
"""
from __future__ import annotations

import io
import json
import os
import re
import sys
from base64 import b64encode
from datetime import date
from html import escape
from pathlib import Path
from shutil import which
from subprocess import run
from tempfile import TemporaryDirectory

from PIL import Image

AQUI = Path(__file__).resolve().parent
MARCO = AQUI / "marco"
CAPT = AQUI / "capturas"
RAIZ = AQUI.parent
FIGS = AQUI / "figuras"
SALIDA = AQUI / "airbnb-mundial-cdmx.html"


# ------------------------------------------------------------------ formato
def num(x, d=0):
    return f"{x:,.{d}f}"


def pct(x, d=0):
    return f"{x:,.{d}f}&nbsp;%"


def signo(x):
    return ("+" if x > 0 else "−" if x < 0 else "") + num(abs(x))


# Cifras citadas: se calculan aquí con los mismos insumos del tablero y del reporte.
import pandas as pd

DATOS = RAIZ / "app" / "datos"
R = json.loads((AQUI / "cifras.json").read_text(encoding="utf-8"))
AN = pd.read_csv(DATOS / "mundial_anuncios.csv.gz", dtype={"listing_id": str, "host_id": str})
MZ = pd.read_csv(DATOS / "mundial_marzo.csv.gz", dtype={"listing_id": str})
SER = pd.read_csv(DATOS / "mundial_serie.csv")
AN["entra"] = AN.estado != "permanece"

JUN, MAR = len(AN), len(MZ)
CREC = 100 * (JUN / MAR - 1)
JUN25 = int(SER.loc[SER.corte == "2025-06-25", "anuncios"].iloc[0])
CAIDA = 100 * (MAR / JUN25 - 1)
ANUAL = 100 * (JUN / JUN25 - 1)
EST = AN.estado.value_counts().to_dict()
SALEN = int((MZ.estado == "sale").sum())
ENTRAN = EST["nuevo"] + EST["reaparece"]
ANI = {a["anillo"]: a for a in R["anillos"]}
CERCA, LEJOS = ANI["0 a 3 km"], ANI["más de 15 km"]
ALC = R["alcaldias"]
TOP4 = R["top4"]
SIN = {x["estado"]: x["pct"] for x in R["sin_resenas"]}
TAMR = {(x["g"], x["tamano"]): x["p"] for x in R["tamano"]}
T1_NV = AN[AN.estado == "nuevo"].tamano.eq("1").mean() * 100
T1_TODO = AN.tamano.eq("1").mean() * 100
T20 = AN[AN.estado == "nuevo"].tamano.eq("20 o más").mean() * 100
CUENTAS = R["cuentas"]
ARISTA = R["aristas_top"][0]
PRE = {(x["anillo"], x["grupo"]): x["m"] for x in R["precios"]}
P_NV, P_YA = PRE[("0 a 3 km", "Nuevos o que reaparecen")], PRE[("0 a 3 km", "Ya estaban en marzo")]
DIF = 100 * (P_NV / P_YA - 1)
PERF = {x["perfil"]: x for x in R["perfiles"]}
PRES = R["presion"]

# Coyoacán: ejemplo de la interacción del tablero
coy_j, coy_m = AN[AN.alcaldia == "Coyoacán"], MZ[MZ.alcaldia == "Coyoacán"]
COY = {"jun": len(coy_j), "mar": len(coy_m), "entran": int(coy_j.entra.sum()),
       "c_mar": int((coy_m.anillo == "0 a 3 km").sum()), "c_jun": int((coy_j.anillo == "0 a 3 km").sum())}

# Vivienda: zonas según los Airbnb completos que tenían en marzo de 2026 (mismo cálculo que el tablero y el reporte)
BANDA = {b["banda"]: b for b in R["bandas"]}
VM, VP = BANDA["Muchos"], BANDA["Pocos"]
OBS = int(SER.anuncios.sum())

# Mismo periodo de 2023, sin Mundial: la referencia
AN23 = pd.read_csv(DATOS / "mundial_anuncios_2023.csv.gz", dtype={"listing_id": str})
MZ23 = pd.read_csv(DATOS / "mundial_marzo_2023.csv.gz", dtype={"listing_id": str})
CREC23 = 100 * (len(AN23) / len(MZ23) - 1)
CERCA23 = 100 * ((AN23.anillo == "0 a 3 km").sum() / (MZ23.anillo == "0 a 3 km").sum() - 1)
ZONAS_V = sum(b["zonas"] for b in R["bandas"])


# ------------------------------------------------------------------ imágenes
_cache: dict = {}


def imagen(nombre: str, recorte=None, ancho=1800, calidad=84) -> str:
    """PNG de capturas/ → WebP embebido. recorte en coordenadas CSS del tablero (1600 × 900); la captura es 2x."""
    clave = (nombre, recorte, ancho)
    if clave in _cache:
        return _cache[clave]
    origen = FIGS / f"{nombre[4:]}.png" if nombre.startswith("fig:") else CAPT / f"{nombre}.png"
    im = Image.open(origen).convert("RGB")
    if nombre.startswith("fig:"):   # las figuras se recortan a su contenido para que llenen la lámina
        from PIL import ImageChops
        marca = ImageChops.difference(im, Image.new("RGB", im.size, (255, 255, 255))).convert("L").point(lambda v: 255 if v > 10 else 0)
        caja = marca.getbbox()
        if caja:
            m = 30
            im = im.crop((max(caja[0] - m, 0), max(caja[1] - m, 0), min(caja[2] + m, im.width), min(caja[3] + m, im.height)))
    if recorte:
        x, y, w, h = recorte
        im = im.crop((2 * x, 2 * y, 2 * (x + w), 2 * (y + h)))
    if im.width > ancho:
        im = im.resize((ancho, round(im.height * ancho / im.width)), Image.LANCZOS)
    buf = io.BytesIO()
    im.save(buf, "WEBP", quality=calidad, method=6)
    _cache[clave] = "data:image/webp;base64," + b64encode(buf.getvalue()).decode("ascii")
    return _cache[clave]


def pantalla(nombre: str, focos=()) -> str:
    """Captura completa; los focos oscurecen el resto y llevan un número que remite a la lista de la derecha."""
    svg = ""
    if False:  # las capturas van limpias, sin oscurecer ni numerar
        huecos = "".join(f'<rect x="{x}" y="{y}" width="{w}" height="{h}" fill="#000"/>' for x, y, w, h in focos)
        bordes = "".join(f'<rect class="foco-borde" x="{x}" y="{y}" width="{w}" height="{h}"/>' for x, y, w, h in focos)
        marcas = "".join(f'<g class="foco-n"><circle cx="{x}" cy="{y}" r="17"/><text x="{x}" y="{y}">{i}</text></g>'
                         for i, (x, y, w, h) in enumerate(focos, 1))
        mid = f"m{nombre}{len(focos)}"
        svg = (f'<svg viewBox="0 0 1600 900" preserveAspectRatio="none" aria-hidden="true"><defs><mask id="{mid}">'
               f'<rect width="1600" height="900" fill="#fff"/>{huecos}</mask></defs>'
               f'<rect width="1600" height="900" fill="rgba(18,22,29,.5)" mask="url(#{mid})"/>{bordes}{marcas}</svg>')
    return f'<div class="pantalla"><div class="lienzo"><img src="{imagen(nombre, ancho=2400)}" alt="Captura del tablero">{svg}</div></div>'


def recorte(nombre, caja=None, ancho=1400, clase="recorte"):
    return f'<div class="{clase}"><img src="{imagen(nombre, caja, ancho)}" alt=""></div>'


def puntos(items) -> str:
    filas = []
    for i, (cifra, texto, *accion) in enumerate(items, 1):
        extra = f'<p class="accion">{accion[0]}</p>' if accion else ""
        filas.append(f'<li><b>{cifra}</b><p>{texto}</p></li>')
    return f'<ol class="puntos">{"".join(filas)}</ol>'


def lamina(titulo, contenido, kicker="", sub="", pie="", clase="") -> str:
    k = f'<p class="kicker">{kicker}</p>' if kicker else ""
    limpio = re.sub("<[^>]+>", "", titulo).replace("&nbsp;", " ")
    return (f'<section class="slide {clase}" data-title="{escape(limpio)}">{k}<h2>{titulo}</h2>'
            + (f'<p class="subtitulo">{sub}</p>' if sub else "") + contenido
            + (f"<footer>{pie}</footer>" if pie else "") + "</section>")


# ------------------------------------------------------------------ piezas
def figura(nombre, ancho=2000, clase="fig") -> str:
    """Figura del reporte (título con el hallazgo incluido) o captura, contenida en su espacio."""
    return f'<figure class="{clase}"><img src="{imagen(nombre, None, ancho)}" alt=""></figure>'


def estados_html() -> str:
    """Barra apilada de los 31,430 anuncios de junio por estado, y los que salieron de marzo."""
    partes = [("Ya estaban en marzo", EST["permanece"], "#cfd5dd", "var(--ink)"),
              ("Reaparecen", EST["reaparece"], "#9db6d1", "var(--ink)"),
              ("Nunca vistos", EST["nuevo"], "var(--presion)", "#fff")]
    seg = "".join(f'<div style="flex:{n};background:{c};color:{t}"><b>{num(n)}</b></div>' for _, n, c, t in partes)
    ley = "".join(f'<span><i style="background:{c}"></i>{e}</span>' for e, _, c, _ in partes)
    return (f'<div class="estados"><p class="bloque-t">Los {num(JUN)} anuncios de junio de 2026, frente a marzo</p>'
            f'<div class="apilada">{seg}</div><div class="ley">{ley}</div>'
            f'<p class="nota-e">Además, <b>{num(SALEN)}</b> anuncios de marzo ya no aparecen en junio.</p>'
            '<p class="bloque-t" style="margin-top:54px">Distancia al Estadio Azteca, en línea recta</p>'
            '<div class="anillos-l">' + "".join(f'<span style="background:{c}">{a}</span>' for a, c in
              (("0 a 3 km", "#b42318"), ("3 a 6 km", "#1f4e79"), ("6 a 10 km", "#4f7aa8"), ("10 a 15 km", "#8fb0d3"), ("más de 15 km", "#c5d4e4"))) +
            '</div></div>')


LOGOS = Path(__file__).resolve().parent / "marco" / "logos"


def logo(archivo: str, respaldo: str) -> str:
    f = LOGOS / archivo
    if f.exists() and f.stat().st_size > 0:
        tipo = "image/svg+xml" if f.suffix == ".svg" else "image/png"
        return f'<img src="data:{tipo};base64,{b64encode(f.read_bytes()).decode()}" alt="">'
    return respaldo


FIFA = logo("fifa2026.svg", '<span class="wm wm-fifa">Mundial<br>2026</span>')


def sello(x: float, y: float, alto: int = 30) -> str:
    """El logo del Mundial sobre el punto del Estadio Azteca de un mapa, centrado en (x, y) en px de la lámina (1920 × 1080).
    Las coordenadas se midieron sobre las figuras actuales: si una figura cambia de recorte o tamaño, hay que volver a medirlas."""
    return f'<div class="sello-azteca" style="left:{x:.0f}px;top:{y:.0f}px;--alto:{alto}px">{FIFA}</div>'


def linea_cortes() -> str:
    """Los nueve cortes de Inside Airbnb sobre una línea; los dos trimestres que se comparan, marcados con su cambio."""
    W, x0, paso, y = 1696, 60, 1576 / 9, 150
    X = {i: x0 + (i - 1) * paso for i in range(1, 11)}
    cortes = [(1, "mar"), (2, "jun"), (3, "sep"), (4, "dic"), (6, "jun"), (7, "sep"), (8, "dic"), (9, "mar"), (10, "jun")]
    o = [f'<svg class="cortes" viewBox="0 0 {W} 250" role="img" aria-label="Nueve cortes de Inside Airbnb">',
         f'<line x1="{X[1]}" x2="{X[4]}" y1="{y}" y2="{y}" class="ct-l"/><line x1="{X[6]}" x2="{X[10]}" y1="{y}" y2="{y}" class="ct-l"/>',
         f'<line x1="{X[4] + 20}" x2="{X[6] - 20}" y1="{y}" y2="{y}" class="ct-hueco"/>',
         f'<text x="{X[5]}" y="{y + 48}" class="ct-sin">sin datos de 2024</text>']
    for i, m in cortes:
        o.append(f'<circle cx="{X[i]}" cy="{y}" r="7" class="ct-p"/><text x="{X[i]}" y="{y + 48}" class="ct-m">{m}</text>')
    for a, b, col, cifra, nota in ((1, 2, "#6b7280", f"+{CREC23:.0f}&#160;%", "sin Mundial"),
                                   (9, 10, "var(--presion)", f"+{CREC:.0f}&#160;%", "con Mundial")):
        o.append(f'<line x1="{X[a]}" x2="{X[b]}" y1="{y}" y2="{y}" stroke="{col}" stroke-width="12" stroke-linecap="round"/>'
                 + "".join(f'<circle cx="{X[k]}" cy="{y}" r="12" fill="{col}" stroke="#fff" stroke-width="3"/>' for k in (a, b))
                 + f'<text x="{(X[a] + X[b]) / 2}" y="{y - 56}" class="ct-c" fill="{col}">{cifra}</text>'
                 + f'<text x="{(X[a] + X[b]) / 2}" y="{y - 26}" class="ct-n">{nota}</text>')
    for txt, a, b in (("2023", 1, 4), ("2025", 6, 8), ("2026", 9, 10)):
        o.append(f'<text x="{(X[a] + X[b]) / 2}" y="{y + 90}" class="ct-a">{txt}</text>')
    o.append("</svg>")
    return "".join(o)


# ------------------------------------------------------------------ láminas
P = []

# 1 · Portada
P.append(f"""<section class="slide portada" data-title="Portada">
<div class="texto">
  <h1>Airbnb en la Ciudad de México y el Mundial 2026</h1>
  <div class="curso"><p class="sello">Visualización de información · Otoño 2026</p>
  <p class="equipo">Braulio César · Rafael Harry Gomar<br>Eduardo García · Tania Hernández</p></div>
</div>
<figure class="mapa"><img src="{imagen('mapa_mundial', None, 1700)}" alt="">
<figcaption>Anuncios que entraron entre marzo y junio de 2026, por distancia al Estadio Azteca</figcaption></figure>
{sello(1386, 948, 68)}
</section>""")

# 2 · ODS y pregunta
P.append(lamina(
    "Antes del Mundial, ¿cuánto creció la oferta de renta corta, dónde, quién entró, cuánto pide y qué significa para la vivienda?",
    f"""<div class="ods">
  <figure class="ods-img"><div class="ods-grid"><div class="ods-t" style="background:#E5243B"><span>1</span><small>Fin de la pobreza</small></div><div class="ods-t" style="background:#DDA63A"><span>2</span><small>Hambre cero</small></div><div class="ods-t" style="background:#4C9F38"><span>3</span><small>Salud y bienestar</small></div><div class="ods-t" style="background:#C5192D"><span>4</span><small>Educación de calidad</small></div><div class="ods-t" style="background:#FF3A21"><span>5</span><small>Igualdad de género</small></div><div class="ods-t" style="background:#26BDE2"><span>6</span><small>Agua limpia y saneamiento</small></div><div class="ods-t" style="background:#FCC30B"><span>7</span><small>Energía asequible y no contaminante</small></div><div class="ods-t on" style="background:#A21942"><span>8</span><small>Trabajo decente y crecimiento económico</small></div><div class="ods-t" style="background:#FD6925"><span>9</span><small>Industria, innovación e infraestructura</small></div><div class="ods-t" style="background:#DD1367"><span>10</span><small>Reducción de las desigualdades</small></div><div class="ods-t on" style="background:#FD9D24"><span>11</span><small>Ciudades y comunidades sostenibles</small></div><div class="ods-t" style="background:#BF8B2E"><span>12</span><small>Producción y consumo responsables</small></div><div class="ods-t" style="background:#3F7E44"><span>13</span><small>Acción por el clima</small></div><div class="ods-t" style="background:#0A97D9"><span>14</span><small>Vida submarina</small></div><div class="ods-t" style="background:#56C02B"><span>15</span><small>Vida de ecosistemas terrestres</small></div><div class="ods-t" style="background:#00689D"><span>16</span><small>Paz, justicia e instituciones sólidas</small></div><div class="ods-t" style="background:#19486A"><span>17</span><small>Alianzas para lograr los objetivos</small></div><div class="ods-t ods-logo"><span>ODS</span><small>Agenda 2030</small></div></div>
    <figcaption>Los 17 Objetivos de Desarrollo Sostenible de la ONU; resaltados el 8 y el 11.</figcaption></figure>
  <div class="ods-texto">
    <div class="ods-meta ods-mundial"><div class="ods-fifa">{FIFA}</div><div><b>Mundial 2026</b>
      <p>El 11 de junio, el Estadio Azteca fue sede del partido inaugural.</p></div></div>
    <div class="ods-meta"><span class="ods-n" style="background:#a21942">8</span><div><b>Meta 8.9 · Turismo sostenible</b>
      <p>El Mundial trae visitantes e ingresos; la renta corta les da dónde quedarse.</p></div></div>
    <div class="ods-meta"><span class="ods-n" style="background:#fd9d24">11</span><div><b>Meta 11.1 · Vivienda adecuada y asequible</b>
      <p>Un departamento que se renta por noche deja de estar disponible para quien vive en la ciudad.</p></div></div>
  </div>
</div>
"""))

# 3 · Fuentes y datos: una columna por fuente, con su logo y la misma ficha
def ficha(logo_html: str, nombre: str, que: str, filas) -> str:
    dl = "".join(f"<dt>{a}</dt><dd>{b}</dd>" for a, b in filas)
    return (f'<div class="fd-c"><div class="fd-logo">{logo_html}</div><b class="fd-n">{nombre}</b>'
            f'<p class="fd-q">{que}</p><dl>{dl}</dl></div>')


P.append(lamina(
    "Fuentes y datos",
    '<div class="fd relleno">'
    + ficha(logo("airbnb.svg", '<span class="wm wm-airbnb">airbnb</span>'), "Inside Airbnb",
            "Los anuncios visibles en Airbnb el día de cada corte.",
            [("Unidad", "un anuncio en un corte"),
             ("Cobertura", f"{len(SER)} cortes, 2023 a 2026<br>{num(OBS)} filas"),
             ("Usamos", "ubicación, tipo, precio, reseñas y anfitrión")])
    + ficha(logo("inegi.png", '<span class="wm wm-inegi">INEGI</span>'), "Censo 2020, INEGI",
            "El conteo de población y vivienda de todo el país.",
            [("Unidad", "manzana"), ("Cobertura", "2020"),
             ("Usamos", "viviendas habitadas, sumadas en zonas de 0.7&nbsp;km²")])
    + ficha(logo("cdmx.svg", '<span class="wm wm-cdmx">CDMX</span>'), "Datos abiertos de la CDMX",
            "El contexto urbano de cada zona de la ciudad.",
            [("Unidad", "zona de 0.7&nbsp;km²"), ("Cobertura", "1,002 zonas"),
             ("Usamos", "112 variables urbanas, agrupadas en seis perfiles")])
    + "</div>"))

# 4 · ¿Cuánto creció?
P.append(lamina(
    "1 · ¿Cuánto creció la oferta?",
    f"""<div class="mundial-sello">{FIFA}</div><div class="fig-abajo relleno">{figura('fig:f01_serie_historia', 2070)}
<div class="cifras-f">
  <div><b class="c-presion">+{CREC:.0f}&nbsp;%</b><span>en tres meses: de {num(MAR)} a {num(JUN)} anuncios, entre marzo y junio de 2026</span></div>
  <div><b>+{CREC23:.0f}&nbsp;%</b><span>en las mismas fechas de 2023, sin Mundial</span></div>
  <div><b>{CAIDA:.0f}&nbsp;%</b><span>la caída previa, de junio de 2025 a marzo de 2026</span></div>
</div></div>"""))

# 5 · ¿Dónde? anillos
P.append(lamina(
    "2 · ¿Dónde creció? Junto al estadio, más del doble",
    f"""<div class="fig-sola relleno">{figura('fig:f02_anillos_lamina', 2300)}</div>""",
    pie=f"Cambio de anuncios de marzo a junio por distancia al Estadio Azteca. A menos de 3&nbsp;km pasaron de {num(CERCA['marzo'])} a {num(CERCA['junio'])}."))

# 6 · ¿Dónde? alcaldías
P.append(lamina(
    f"2 · ¿Dónde creció? Cuatro alcaldías suman {TOP4:.0f}&nbsp;% del aumento",
    f"""<div class="fig-sola relleno">{figura('fig:f04_alcaldias_lamina', 2200)}</div>{sello(535, 624)}""",
    pie="Anuncios en junio menos anuncios en marzo de 2026. El logo del Mundial marca el Estadio Azteca."))

# 7 · ¿Dónde? zonas, 2023 frente a 2026
P.append(lamina(
    "2 · ¿Dónde creció? Zona por zona, 2023 frente a 2026",
    f"""<div class="fig-sola relleno">{figura('fig:f03_mapa_lamina', 2300)}</div>{sello(434, 846)}{sello(1161, 846)}""",
    pie="Cada círculo es una zona de unos 5&nbsp;km²: anuncios de junio que no estaban en marzo. Misma escala en los dos años."))

# 8 · ¿Quién entró?
P.append(lamina(
    "3 · ¿Quién entró?",
    f"""<div class="fig-dos relleno">{figura('fig:f05_resenas', 1400)}{figura('fig:f06_cuentas', 1400)}</div>""",
    pie=f"Nunca visto: no aparece en ningún corte anterior. Las cuentas con 20 anuncios o más pesan lo mismo entre los nuevos que en toda la oferta ({T20:.0f}&nbsp;%)."))

# 9 · Red
P.append(lamina(
    "3 · ¿Quién entró? Las mismas cuentas unen el centro",
    f"""<div class="fig-sola relleno">{figura('fig:f07_red_lamina', 2100)}</div>""",
    pie=f"Círculo: alcaldía, del tamaño de su oferta. Línea: cuentas con anuncios en ambas. {num(CUENTAS['varias'])} cuentas publican en más de una alcaldía."))

# 10 · ¿Cuánto piden?
P.append(lamina(
    "4 · ¿Cuánto piden? Solo junto al estadio piden más",
    f"""<div class="fig-sola relleno">{figura('fig:f08_precio_lamina', 2300)}</div>""",
    pie=f"Mediana por noche a menos de 3&nbsp;km: ${num(P_NV)} los que entraron contra ${num(P_YA)} los que ya estaban (+{DIF:.0f}&nbsp;%). Precio de lista de junio de 2026, no el pagado."))

# 11 · ¿Y la vivienda? El Mundial se ve junto al estadio, pero donde Airbnb compite con la vivienda es el centro
E3 = R["viv_estadio"][0] if isinstance(R["viv_estadio"], list) else R["viv_estadio"]
_viv = sum(b["viviendas"] for b in R["bandas"])
FILAS_V = [  # nombre, detalle, marzo y junio por cada 100 viviendas, colores oscuro y claro
    ("Centro", f"las {VM['zonas']} zonas en rojo · entraron {num(VM['entran'])} anuncios, {VM['ent']:.0f}&nbsp;% del total",
     100 * VM["comp_mar"] / VM["viviendas"], 100 * VM["comp_jun"] / VM["viviendas"], "var(--presion)", "#f0a58f"),
    ("Junto al estadio", f"a menos de 3&nbsp;km · entraron {num(E3['entran'])} anuncios",
     100 * E3["comp_mar"] / E3["viviendas"], 100 * E3["comp_jun"] / E3["viviendas"], "var(--oferta)", "#9db6d1"),
    ("Toda la ciudad", "promedio",
     100 * sum(b["comp_mar"] for b in R["bandas"]) / _viv, 100 * sum(b["comp_jun"] for b in R["bandas"]) / _viv, "#6b7280", "#cfd3d9"),
]
TOPE_V = 10


def fila_v(nombre, det, mar, jun, c1, c2):
    f = (lambda x: f"{x:.0f}") if mar >= 1 else (lambda x: f"{x:.1f}")
    return (f'<div class="vr"><div class="vr-e"><b>{nombre}</b><span>{det}</span></div>'
            f'<div class="vr-p"><div style="width:{100 * mar / TOPE_V:.2f}%;background:{c1}"></div>'
            f'<div style="width:{100 * (jun - mar) / TOPE_V:.2f}%;background:{c2}"></div></div>'
            f'<b class="vr-n" style="color:{c1}">{f(mar)} → {f(jun)}</b></div>')


P.append(lamina(
    "5 · ¿Y la vivienda? Donde Airbnb compite con la vivienda no es el estadio, es el centro",
    f"""<div class="viv relleno">{figura('fig:f11_mapa_lamina', 1300)}
  <div class="viv-d">
    {figura('fig:f11_barras_lamina', 1700, 'fig viv-g')}
    <p class="viv-c">Junto al estadio, Airbnb se duplicó, pero sigue siendo menos de 1 de cada 100 viviendas.
      En el centro ya era 1 de cada {VM['uno_mar']:.0f} y ahí llegó la mitad de lo nuevo: es ahí donde la renta corta compite con quien vive en la zona.</p>
  </div>
</div>{sello(455, 843)}""",
    pie="Zonas de 0.7&nbsp;km². Centro: 20 o más Airbnb completos por cada 1,000 viviendas en marzo de 2026, antes del aumento. Junto al estadio: zonas con centro a menos de 3&nbsp;km. Viviendas habitadas del Censo 2020. Un anuncio no equivale a una vivienda retirada."))

# 12 · Limitaciones: una tabla sobria, límite · qué implica · qué hicimos
LIMITES = [
    ("Oferta, no reservas", "Vemos anuncios publicados, no noches ocupadas ni ingresos.",
     "Hablamos siempre de oferta; el precio es el de lista."),
    ("Coincidencia, no causa", "El corte de junio cae cuatro días después del partido inaugural y no hay cortes de 2024.",
     f"Comparamos con las mismas fechas de 2023: +{CREC23:.0f}&nbsp;% contra +{CREC:.0f}&nbsp;%."),
    ("Un solo corte después", "Todavía no sabemos cuántos anuncios se quedan después del torneo.",
     "El corte de septiembre de 2026 lo dirá; el tablero se actualiza con él."),
    ("Presión, no desplazamiento", "Un anuncio no es una vivienda perdida, y la vivienda es del Censo 2020.",
     "Medimos completos por cada 1,000 viviendas y agrupamos las zonas con datos de marzo."),
]
P.append(lamina(
    "Limitaciones",
    '<table class="lim-t relleno"><thead><tr><th></th><th>Qué implica</th><th>Qué hicimos</th></tr></thead><tbody>' +
    "".join(f"<tr><th>{t}</th><td>{a}</td><td>{h}</td></tr>" for t, a, h in LIMITES) + "</tbody></table>",
    pie="Además, Inside Airbnb desplaza las coordenadas unos cientos de metros; por eso usamos anillos de 3&nbsp;km y zonas de 0.7&nbsp;km²."))


# 13 · Conclusiones: una tarjeta por pregunta, con su gráfica mínima
def columnas_html(valores, etiquetas):
    m = max(valores)
    return '<div class="cc-col">' + "".join(
        f'<div class="ccc"><span class="ccc-v{" c-presion" if k == len(valores) - 1 else ""}">{num(v)}</span>'
        f'<div class="ccc-b" style="height:{78 * v / m:.0f}%;background:{"var(--presion)" if k == len(valores) - 1 else "#cfd5dd"}"></div>'
        f'<span class="ccc-e">{e}</span></div>' for k, (v, e) in enumerate(zip(valores, etiquetas))) + "</div>"


def barras_html(filas):
    return '<div class="cc-bar">' + "".join(
        f'<div class="ccb"><span class="ccb-e">{e}</span><div class="ccb-p"><div style="width:{v:.1f}%;background:{c}"></div></div>'
        f'<b style="color:{c}">{t}</b></div>' for e, v, t, c in filas) + "</div>"


def tarjeta_c(preg, tit, graf, linea):
    return f'<div class="cc"><p class="cc-p">{preg}</p><h3>{tit}</h3>{graf}<p class="cc-l">{linea}</p></div>'


S5 = SER[SER.corte >= "2025-06-25"]
ET5 = ["jun 2025", "sep 2025", "dic 2025", "mar 2026", "jun 2026"]
mx = max(P_NV, P_YA)
P.append(lamina(
    "Conclusiones",
    '<div class="concl relleno">'
    + tarjeta_c("1 · ¿Cuánto creció?", f"+{CREC:.0f}&nbsp;% en un solo trimestre", columnas_html(list(S5.anuncios), ET5),
                f"De marzo a junio de 2026. En las mismas fechas de 2023 creció {CREC23:.0f}&nbsp;%.")
    + tarjeta_c("2 · ¿Dónde?", "Junto al estadio, más del doble",
                barras_html([("A menos de 3 km, 2026", 100, f"+{CERCA['crec']:.0f}&nbsp;%", "var(--presion)"),
                             ("A más de 15 km, 2026", 100 * LEJOS["crec"] / CERCA["crec"], f"+{LEJOS['crec']:.0f}&nbsp;%", "var(--oferta)"),
                             ("A menos de 3 km, 2023", 100 * max(CERCA23, 0) / CERCA["crec"], f"+{CERCA23:.0f}&nbsp;%", "#6b7280")]),
                f"Cuatro alcaldías suman {TOP4:.0f}&nbsp;% del aumento.")
    + tarjeta_c("3 · ¿Quién entró?", "Seis de cada diez nunca vistos, sin reseñas",
                barras_html([("Nunca vistos", SIN["nuevo"], f"{SIN['nuevo']:.0f}&nbsp;%", "var(--presion)"),
                             ("Ya estaban", SIN["permanece"], f"{SIN['permanece']:.0f}&nbsp;%", "#9ca3af")]),
                f"{T1_NV:.0f}&nbsp;% de los nunca vistos viene de cuentas con un solo anuncio.")
    + tarjeta_c("4 · ¿Cuánto piden?", f"Cerca del estadio piden {DIF:.0f}&nbsp;% más",
                barras_html([("Entraron, a menos de 3 km", 100 * P_NV / mx, f"${num(P_NV)}", "var(--presion)"),
                             ("Ya estaban, a menos de 3 km", 100 * P_YA / mx, f"${num(P_YA)}", "#9ca3af")]),
                "Mediana por noche. De 6 km en adelante piden lo mismo o menos.")
    + "</div>"))

# 14 · El tablero
paginas = [("m1_mundial", "1 · El Mundial", "Mapa, serie y anillos, 2026 frente a 2023; un clic en una alcaldía los actualiza"),
           ("m2_alcaldias", "2 · Alcaldías", "Mapa, barras y tabla DT; un clic muestra las zonas de la alcaldía"),
           ("m3_quien", "3 · Quién entró", "Sin reseñas, tamaño de cuenta y red de alcaldías"),
           ("m4_precio", "4 · Cuánto piden", "Precio por anillo en caja o violín, nuevos contra los que ya estaban"),
           ("m5_vivienda", "5 · Vivienda", "Nivel de presión, reparto y anuncios por cada 1,000 viviendas"),
           ("m6_conclusiones", "6 · Conclusiones", "La respuesta a cada pregunta, con su cifra")]
P.append(lamina(
    "Tablero en Shiny: una página por pregunta",
    '<div class="paginas">' + "".join(f'<figure>{recorte(n, None, 900)}<figcaption><b>{k}</b>{t}</figcaption></figure>' for n, k, t in paginas) + "</div>",
    pie="La séptima página, Metodología, reúne datos, definiciones, límites y decisiones de diseño."))

HABLA = len(P)


# ------------------------------------------------------------------ ensamblar
def fuentes_embebidas() -> str:
    datos = b64encode((MARCO / "fuentes" / "inter.woff2").read_bytes()).decode("ascii")
    return (f"@font-face {{ font-family: 'Inter'; font-style: normal; font-weight: 400 700; "
            f"src: url(data:font/woff2;base64,{datos}) format('woff2'); font-display: swap; }}")


def notas(n: int) -> str:
    texto = (AQUI / "guion.md").read_text(encoding="utf-8")
    filas = re.findall(r"^## \d+ · ([^\n]+)\n\n\*\*Ver\.\*\* [^\n]+\n\n\*\*Decir\.\*\* ([^\n]+)", texto, re.M)
    if len(filas) != n:
        raise ValueError(f"El guion tiene {len(filas)} notas y la presentación {n} láminas.")
    return json.dumps([{"heading": t, "text": d} for t, d in filas], ensure_ascii=False).replace("<", "\\u003c")


def escribir() -> None:
    controles = (MARCO / "controles.html").read_text(encoding="utf-8")
    nav = (MARCO / "navegacion.js").read_text(encoding="utf-8")
    nav = nav.replace('slides.filter(slide => !slide.classList.contains("appendix")).length',
                      'slides.filter(slide => !slide.classList.contains("apendice")).length')
    controles = controles.replace("@@notas@@", notas(len(P))).replace("@@navegacion@@", nav)
    licencias = "\n".join(r.read_text(encoding="utf-8") for r in sorted((MARCO / "fuentes").glob("inter-OFL.txt")))
    estilos = (MARCO / "estilos.css").read_text(encoding="utf-8")
    SALIDA.write_text(
        f'<!doctype html>\n<!--\n{licencias}\n-->\n<html lang="es-MX"><head><meta charset="utf-8">'
        f'<meta name="viewport" content="width=device-width, initial-scale=1"><title>Airbnb y el Mundial 2026 · CDMX</title>'
        f"<style>{fuentes_embebidas()}{estilos}</style></head><body>"
        '<main class="viewport" aria-label="Presentación"><div class="stage">' + "\n".join(P) + "</div>" + controles,
        encoding="utf-8")
    print(f"ok {SALIDA.name}: {len(P)} láminas ({HABLA} de exposición), {SALIDA.stat().st_size / 1e6:.1f} MB")


def navegador() -> Path:
    for nombre in ("chrome", "msedge", "chromium"):
        if which(nombre):
            return Path(which(nombre))
    for var in ("ProgramFiles", "ProgramFiles(x86)", "LOCALAPPDATA"):
        raiz = os.environ.get(var)
        for ruta in ("Google/Chrome/Application/chrome.exe", "Microsoft/Edge/Application/msedge.exe"):
            if raiz and (Path(raiz) / ruta).is_file():
                return Path(raiz) / ruta
    raise FileNotFoundError("No se encontró Chrome ni Edge para exportar el PDF.")


def imprimir_pdf() -> None:
    pdf = SALIDA.with_suffix(".pdf")
    with TemporaryDirectory(prefix="deck-pdf-") as temp:
        borrador = Path(temp) / "deck.pdf"
        run([str(navegador()), "--headless", "--disable-gpu", "--no-first-run", "--no-pdf-header-footer",
             f"--user-data-dir={Path(temp) / 'perfil'}", f"--print-to-pdf={borrador}", SALIDA.resolve().as_uri() + "?print"],
            check=True, timeout=180, capture_output=True)
        contenido = borrador.read_bytes()
        if not contenido.startswith(b"%PDF-"):
            raise ValueError("El navegador no generó un PDF válido.")
        pdf.write_bytes(contenido)
    print(f"ok {pdf.name}: {pdf.stat().st_size / 1e6:.1f} MB")


if __name__ == "__main__":
    escribir()
    if "--sin-pdf" not in sys.argv:
        imprimir_pdf()
