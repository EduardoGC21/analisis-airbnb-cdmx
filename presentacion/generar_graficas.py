"""Regenera las figuras editables desde las tablas del repositorio."""
import csv
import json
import math
from collections import defaultdict
from datetime import date
from html import escape
from pathlib import Path
from statistics import quantiles

ROOT = Path(__file__).resolve().parent
DATA = ROOT.parent / "datos"
ASSETS = ROOT / "assets"

NAVY = "#112a49"
BLUE = "#175bad"
STEEL = "#476684"
MUTED = "#456078"
GRID = "#d3e1f0"
PALE = "#eaf3fc"
RINGS = ("0 a 3", "3 a 6", "6 a 10", "10 a 15", "Más de 15")


def rows(name):
    with (DATA / name).open(encoding="utf-8-sig", newline="") as source:
        return list(csv.DictReader(source))


def number(value):
    return f"{value:,.0f}".replace(",", "\u202f")


def label(x, y, value, kind="label", anchor="start"):
    return (f'<text x="{x:.1f}" y="{y:.1f}" text-anchor="{anchor}" '
            f'class="{kind}">{escape(str(value))}</text>')


def line(x1, y1, x2, y2, color=GRID, width=1, dashed=False):
    dash = ' stroke-dasharray="6 5"' if dashed else ""
    return (f'<line x1="{x1:.1f}" y1="{y1:.1f}" x2="{x2:.1f}" y2="{y2:.1f}" '
            f'stroke="{color}" stroke-width="{width}"{dash}/>')


def rect(x, y, width, height, color, extra=""):
    return (f'<rect x="{x:.1f}" y="{y:.1f}" width="{width:.1f}" '
            f'height="{height:.1f}" fill="{color}" {extra}/>')


def circle(x, y, radius, color, extra=""):
    return f'<circle cx="{x:.1f}" cy="{y:.1f}" r="{radius:.2f}" fill="{color}" {extra}/>'


def save(name, width, height, title, elements):
    style = f"""
      text {{ font-family: Arial, "Liberation Sans", sans-serif; fill: {NAVY}; }}
      .label {{ font-size: 23px; }}
      .tick {{ font-size: 20px; fill: {MUTED}; }}
      .value, .accent {{ font-size: 25px; font-weight: 700; }}
      .accent {{ fill: {BLUE}; }}
      .ring-label {{ font-size: 18px; fill: {MUTED}; paint-order: stroke; stroke: white; stroke-width: 4px; }}
      .map-label {{ font-size: 22px; font-weight: 700; paint-order: stroke;
                     stroke: white; stroke-width: 5px; stroke-linejoin: round; }}
    """
    body = "\n".join(elements)
    (ASSETS / f"{name}.svg").write_text(
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {width} {height}" role="img">\n'
        f"<title>{escape(title)}</title>\n<style>{style}</style>\n{body}\n</svg>\n",
        encoding="utf-8",
    )


def trend():
    series = rows("serie_cortes.csv")[-5:]
    day = [date.fromisoformat(row["fecha"]) for row in series]
    counts = [int(row["anuncios"]) for row in series]
    start, end = 108, 785

    def y(value):
        return 368 - (value - 20000) / 14000 * 308

    x = [start + (end - start) * (d - day[0]) / (day[-1] - day[0]) for d in day]
    marks = [label(10, 29, "Anuncios visibles")]
    for tick in (20000, 24000, 28000, 32000):
        marks += [line(start, y(tick), end, y(tick)), label(start - 14, y(tick) + 7, number(tick), "tick", "end")]
    marks += [line(start, y(counts[0]), end, y(counts[0]), STEEL, 1.5, dashed=True)]
    for i in range(1, len(x)):
        highlight = i == len(x) - 1
        marks += [line(x[i - 1], y(counts[i - 1]), x[i], y(counts[i]), BLUE if highlight else STEEL, 5 if highlight else 3)]
    for i, (cx, value, month) in enumerate(zip(x, counts, ("Jun.", "Sep.", "Dic.", "Mar.", "Jun."))):
        final = i == len(x) - 1
        value_x, anchor = (cx + 15, "start") if i == 0 else (cx, "middle")
        marks += [
            circle(cx, y(value), 8 if final else 6, BLUE if final else STEEL),
            label(value_x, y(value) + (31 if i in (2, 3) else -16), number(value), "accent" if final else "value", anchor),
            label(cx, 402, month, "tick", "middle"),
            label(cx, 427, day[i].year, "tick", "middle"),
        ]
    save("repunte", 840, 446, "Evolución de anuncios visibles entre junio de 2025 y junio de 2026", marks)


def annuli():
    annulus = rows("anillos.csv")
    start, span = 187, 450
    marks = [label(0, 31, "Distancia"), label(858, 31, "Anuncios de marzo a junio", "label", "end")]
    for pct in (0, 25, 50, 75, 100, 125):
        x = start + pct / 135 * span
        marks += [line(x, 58, x, 344), label(x, 373, pct, "tick", "middle")]
    for i, (ring, row) in enumerate(zip(RINGS, annulus)):
        y = 75 + i * 56
        width = float(row["crecimiento_pct"]) / 135 * span
        color = BLUE if i == 0 else STEEL
        counts = f'{number(int(row["marzo"]))} → {number(int(row["junio"]))}'
        marks += [
            label(0, y + 23, f"{ring} km"),
            rect(start, y, width, 29, color),
            label(start + width + 10, y + 23, f'+{float(row["crecimiento_pct"]):.0f} %', "accent" if i == 0 else "value"),
            label(858, y + 23, counts, "tick", "end"),
        ]
    marks += [label(start + span / 2, 417, "Crecimiento de marzo a junio de 2026 (%)", "label", "middle")]
    save("anillos", 865, 445, "Crecimiento de la oferta visible por anillo de distancia al Estadio Azteca", marks)


def city_maps():
    boundaries = json.loads((DATA / "alcaldias.geojson").read_text(encoding="utf-8-sig"))
    key = json.loads((DATA / "cifras_clave.json").read_text(encoding="utf-8-sig"))
    stadium_lon, stadium_lat = key["estadio_lon"], key["estadio_lat"]
    # Proyección local aproximada, centrada en la latitud del estadio.
    km_lat = 111.2
    km_lon = km_lat * math.cos(math.radians(stadium_lat))

    def canvas(cover):
        scale, cx, cy = (8.9, 266, 310) if cover else (7.5, 250, 259)

        def project(lon, lat):
            return cx + (lon - stadium_lon) * km_lon * scale, cy - (lat - stadium_lat) * km_lat * scale

        marks = [rect(17, 18, 500, 548, "#f5f9fe")] if cover else []
        for feature in boundaries["features"]:
            geometry = feature["geometry"]
            polygons = [geometry["coordinates"]] if geometry["type"] == "Polygon" else geometry["coordinates"]
            outlines = []
            for polygon in polygons:
                for ring in polygon:
                    points = " ".join(f"{x:.1f},{y:.1f}" for x, y in (project(*coord) for coord in ring))
                    outlines.append(f"M{points} Z")
            outlines = " ".join(outlines)
            marks.append(f'<path d="{outlines}" fill="#e9f2fb" stroke="#99b3cd" stroke-width="1.15" fill-rule="evenodd"/>')

        if not cover:
            cells = [
                (float(row["celda_lon"]), float(row["celda_lat"]), int(row["nuevos"]) + int(row["reentran"]))
                for row in rows("celdas_mapa.csv")
            ]
            for lon, lat, count in sorted(cells, key=lambda cell: cell[2], reverse=True):
                if count:
                    marks.append(circle(*project(lon, lat), math.sqrt(count) * 1.05, BLUE, 'fill-opacity=".55"'))

        for radius in (3, 6, 10, 15):
            marks.append(circle(cx, cy, radius * scale, "none", f'stroke="{STEEL}" stroke-width="1.1" stroke-dasharray="4 4"'))
        for radius in ((3, 6, 10, 15) if not cover else (3, 15)):
            x = cx + radius * scale * .47
            y = cy + radius * scale * .883
            marks.append(label(x + 4, y + 7, f"{radius} km", "ring-label"))
        marks += [
            circle(cx, cy, 9, "white"),
            circle(cx, cy, 5, NAVY),
            line(cx + 7, cy - 4, cx + 40, cy - 26, NAVY, 1.5),
            label(cx + 44, cy - 24, "Estadio Azteca", "map-label"),
        ]

        scale_x, scale_y = (42, 524) if cover else (35, 458)
        marks += [
            line(scale_x, scale_y, scale_x + 5 * scale, scale_y, NAVY, 2),
            line(scale_x, scale_y - 4, scale_x, scale_y + 4, NAVY, 2),
            line(scale_x + 5 * scale, scale_y - 4, scale_x + 5 * scale, scale_y + 4, NAVY, 2),
            label(scale_x, scale_y + 26, "5 km", "tick"),
        ]
        if cover:
            save("portada", 534, 584, "Ubicación del Estadio Azteca en la Ciudad de México", marks)
        else:
            marks += [
                label(456, 123, "Anuncios que aparecen", "value"),
                label(456, 151, "o reaparecen", "value"),
                label(456, 181, "en cada celda", "tick"),
            ]
            for count, y in ((5, 227), (20, 271), (60, 315)):
                marks += [circle(470, y - 6, math.sqrt(count) * 1.05, BLUE, 'fill-opacity=".55"'), label(505, y, count)]
            marks += [line(456, 368, 483, 368, STEEL, 1.5, dashed=True), label(498, 374, "Distancia al estadio", "tick")]
            save("mapa", 740, 500, "Anuncios que aparecen o reaparecen por celda en junio de 2026", marks)

    canvas(cover=True)
    canvas(cover=False)


def prices():
    groups = defaultdict(list)
    for row in rows("anuncios_mar_jun.csv"):
        price = row["Precio por noche (MXN)"]
        if row["Estado"] in {"Nuevo", "Reentra", "Permanece"} and price and float(price) > 0:
            groups[row["Anillo"].removesuffix(" km").capitalize(), row["Estado"] == "Permanece"].append(math.log10(float(price)))

    x0, x1 = 94, 842
    top, bottom = 98, 374
    low, high = math.log10(250), math.log10(10000)
    fills = ("#88bae8", "#dce6f1")

    def y(log_price):
        return bottom - (log_price - low) / (high - low) * (bottom - top)

    marks = [
        label(0, 29, "Precio de lista por noche (MXN)"),
        rect(0, 50, 27, 21, fills[0], f'stroke="{NAVY}"'),
        label(38, 69, "Aparecen o reaparecen"),
        rect(381, 50, 27, 21, fills[1], f'stroke="{NAVY}"'),
        label(419, 69, "Ya estaban en marzo"),
        rect(x0, top, (x1 - x0) / 5, bottom - top, "#f1f7fe"),
    ]
    for tick in (300, 600, 1000, 2000, 4000, 8000):
        tick_y = y(math.log10(tick))
        marks += [line(x0, tick_y, x1, tick_y), label(x0 - 12, tick_y + 7, number(tick), "tick", "end")]
    marks.append(f'<defs><clipPath id="plot"><rect x="{x0}" y="{top}" width="{x1-x0}" height="{bottom-top}"/></clipPath></defs>')
    marks.append('<g clip-path="url(#plot)">')
    for i, ring in enumerate(RINGS):
        center = x0 + (x1 - x0) / 5 * (i + .5)
        for j, stayed in enumerate((False, True)):
            logs = groups[ring, stayed]
            q1, med, q3 = quantiles(logs, n=4, method="inclusive")
            iqr = q3 - q1
            whiskers = [p for p in logs if q1 - 1.5 * iqr <= p <= q3 + 1.5 * iqr]
            cx = center + (-24 if j == 0 else 24)
            upper, lower = y(max(whiskers)), y(min(whiskers))
            marks += [
                line(cx, upper, cx, lower, STEEL, 1.25),
                line(cx - 11, upper, cx + 11, upper, STEEL, 1.25),
                line(cx - 11, lower, cx + 11, lower, STEEL, 1.25),
                rect(cx - 18, y(q3), 36, y(q1) - y(q3), fills[j], f'stroke="{NAVY}" stroke-width="1.3"'),
                line(cx - 18, y(med), cx + 18, y(med), NAVY, 3),
            ]
    marks.append("</g>")
    for i, ring in enumerate(RINGS):
        marks.append(label(x0 + (x1 - x0) / 5 * (i + .5), 405, ring, "tick", "middle"))
    marks.append(label((x0 + x1) / 2, 441, "Distancia al Estadio Azteca (km)", "label", "middle"))
    save("precios", 850, 456, "Distribución del precio de lista por noche en junio de 2026", marks)


if __name__ == "__main__":
    ASSETS.mkdir(exist_ok=True)
    trend()
    annuli()
    city_maps()
    prices()
