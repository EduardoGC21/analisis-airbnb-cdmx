"""
Prepara los datos chicos de la historia final (Airbnb CDMX, junio de 2026 y el Mundial).

Lee el panel de anuncios (datos_crudos/, no incluido por su tamaño) y escribe archivos
livianos en datos/ (los lee el reporte). Al final copia a app/data/ los que lee la app.
Los CSV no llevan identificadores de anuncio ni de anfitrión, ni nombres, ni coordenadas
exactas de cada anuncio. El mapa usa celdas de ~500 m con conteos.

Correr desde la carpeta entrega_final/:
    python scripts/preparar_datos_final.py
"""
import json
import shutil
from pathlib import Path

import numpy as np
import pandas as pd

RAIZ = Path(__file__).resolve().parents[1]                 # entrega_final/
PANEL = RAIZ / "datos_crudos" / "airbnb_listings_panel.parquet"   # no incluido: ver README.md
GEOJSON = RAIZ / "datos" / "alcaldias_insideairbnb_2026-06-15.geojson"
SALIDA = RAIZ / "datos"                                      # lo lee el reporte
APP = RAIZ / "app" / "data"                                  # lo lee la app
SALIDA.mkdir(exist_ok=True)
APP.mkdir(parents=True, exist_ok=True)
if not PANEL.exists():
    raise SystemExit(f"Falta el panel de anuncios: {PANEL.relative_to(RAIZ)}. Ver README.md, sección de datos.")

# Estadio Ciudad de México (Azteca), coordenadas aproximadas: sirve para medir distancias, no es dato del panel
ESTADIO = (19.3029, -99.1505)
CORTE_ANTES = "2026-03-30"      # último corte antes del Mundial
CORTE_DESPUES = "2026-06-15"    # cuatro días después del partido inaugural
CORTE_BASE = "2025-06-25"       # mismo mes un año antes: referencia contra la estacionalidad
ANILLOS = [0, 3, 6, 10, 15, 1000]
ETQ_ANILLOS = ["0 a 3 km", "3 a 6 km", "6 a 10 km", "10 a 15 km", "más de 15 km"]

d = pd.read_parquet(PANEL)
d["corte"] = d["snapshot_date"].dt.strftime("%Y-%m-%d")
d["precio"] = d["price_for_analysis_mxn"]


def distancia_km(lat, lon):
    """Distancia aproximada (plano local) al estadio, en km."""
    r, p = 6371.0, np.pi / 180
    x = (lon - ESTADIO[1]) * p * np.cos(ESTADIO[0] * p)
    y = (lat - ESTADIO[0]) * p
    return r * np.sqrt(x * x + y * y)


# ---------------------------------------------------------------- 1. serie de los nueve cortes
serie = (d.groupby("corte")
           .agg(anuncios=("listing_id", "size"), anfitriones=("host_id", "nunique"),
                precio_mediana=("precio", "median"),
                cobertura_precio=("precio", lambda s: s.notna().mean()))
           .reset_index().rename(columns={"corte": "fecha"}))
serie["precio_mediana"] = serie["precio_mediana"].round(0)
serie["cobertura_precio"] = serie["cobertura_precio"].round(3)
serie.to_csv(SALIDA / "serie_cortes.csv", index=False)

# ---------------------------------------------------------------- 2. anuncios de marzo y junio de 2026
a = d[d.corte == CORTE_ANTES].copy()
b = d[d.corte == CORTE_DESPUES].copy()
vistos_antes = set(d.loc[d.corte < CORTE_DESPUES, "listing_id"])
ids_a, ids_b = set(a.listing_id), set(b.listing_id)

b["estado"] = np.where(b.listing_id.isin(ids_a), "Permanece",
               np.where(b.listing_id.isin(vistos_antes), "Reentra", "Nuevo"))
a = a[~a.listing_id.isin(ids_b)].copy()
a["estado"] = "Sale"

# tamaño de la cuenta (cuántos anuncios tiene el anfitrión en ese corte)
for x in (a, b):
    x["anuncios_cuenta"] = x.groupby("host_id")["listing_id"].transform("size")
    x["dist_estadio_km"] = distancia_km(x.latitude.astype(float), x.longitude.astype(float)).round(2)

ambos = pd.concat([b, a], ignore_index=True)
ambos["tipo"] = np.where(ambos.is_entire_home, "Alojamiento completo", "Otro tipo")
ambos["tamano_cuenta"] = pd.cut(ambos.anuncios_cuenta, [0, 1, 4, 19, 10**6],
                                labels=["1 anuncio", "2 a 4", "5 a 19", "20 o más"]).astype(str)
ambos["anillo"] = pd.cut(ambos.dist_estadio_km, ANILLOS, labels=ETQ_ANILLOS, include_lowest=True).astype(str)

tabla = ambos[["estado", "alcaldia", "anillo", "dist_estadio_km", "tipo", "tamano_cuenta",
               "precio", "review_scores_rating", "number_of_reviews", "availability_365"]].copy()
tabla.columns = ["Estado", "Alcaldía", "Anillo", "Distancia al estadio (km)", "Tipo",
                 "Tamaño de la cuenta", "Precio por noche (MXN)", "Calificación", "Reseñas",
                 "Disponibilidad (días de 365)"]
tabla["Precio por noche (MXN)"] = tabla["Precio por noche (MXN)"].round(0)
tabla.to_csv(SALIDA / "anuncios_mar_jun.csv", index=False)

# ---------------------------------------------------------------- 3. anillos alrededor del estadio
def cuenta_anillos(x):
    return x.anillo.value_counts().reindex(ETQ_ANILLOS).fillna(0).astype(int)

mar_todos = ambos[ambos.estado.isin(["Permanece", "Sale"])]
jun_todos = ambos[ambos.estado != "Sale"]
anillos = pd.DataFrame({
    "anillo": ETQ_ANILLOS,
    "marzo": cuenta_anillos(mar_todos).values,
    "junio": cuenta_anillos(jun_todos).values,
    "nuevos": cuenta_anillos(ambos[ambos.estado == "Nuevo"]).values,
    "reentran": cuenta_anillos(ambos[ambos.estado == "Reentra"]).values,
    "salen": cuenta_anillos(ambos[ambos.estado == "Sale"]).values,
})
anillos["crecimiento_pct"] = ((anillos.junio / anillos.marzo - 1) * 100).round(1)
anillos.to_csv(SALIDA / "anillos.csv", index=False)

# ---------------------------------------------------------------- 4. celdas de ~500 m para el mapa
j = jun_todos.copy()
j["lat"] = j.latitude.astype(float)
j["lon"] = j.longitude.astype(float)
paso = 0.005                                                # ~550 m en latitud
j["celda_lat"] = (np.floor(j.lat / paso) * paso + paso / 2).round(4)
j["celda_lon"] = (np.floor(j.lon / paso) * paso + paso / 2).round(4)
celdas = (j.groupby(["celda_lat", "celda_lon"])
            .agg(junio=("estado", "size"),
                 nuevos=("estado", lambda s: int((s == "Nuevo").sum())),
                 reentran=("estado", lambda s: int((s == "Reentra").sum())))
            .reset_index())
celdas["marzo"] = celdas.junio - celdas.nuevos - celdas.reentran
celdas["dist_estadio_km"] = distancia_km(celdas.celda_lat, celdas.celda_lon).round(2)
celdas.to_csv(SALIDA / "celdas_mapa.csv", index=False)

# ---------------------------------------------------------------- 5. resumen por alcaldía
j25 = d[d.corte == CORTE_BASE]
res = pd.DataFrame({
    "alcaldia": sorted(d.alcaldia.dropna().unique())})
res["junio_2025"] = res.alcaldia.map(j25.alcaldia.value_counts()).fillna(0).astype(int)
res["marzo_2026"] = res.alcaldia.map(mar_todos.alcaldia.value_counts()).fillna(0).astype(int)
res["junio_2026"] = res.alcaldia.map(jun_todos.alcaldia.value_counts()).fillna(0).astype(int)
res["nuevos"] = res.alcaldia.map(ambos[ambos.estado == "Nuevo"].alcaldia.value_counts()).fillna(0).astype(int)
res["reentran"] = res.alcaldia.map(ambos[ambos.estado == "Reentra"].alcaldia.value_counts()).fillna(0).astype(int)
res["aumento_vs_marzo"] = res.junio_2026 - res.marzo_2026
res["crecimiento_vs_marzo_pct"] = ((res.junio_2026 / res.marzo_2026 - 1) * 100).round(1)
res["crecimiento_vs_junio_2025_pct"] = ((res.junio_2026 / res.junio_2025 - 1) * 100).round(1)
res["precio_mediano_junio"] = res.alcaldia.map(jun_todos.groupby("alcaldia").precio.median()).round(0)
res["distancia_mediana_estadio_km"] = res.alcaldia.map(jun_todos.groupby("alcaldia").dist_estadio_km.median()).round(1)
res.to_csv(SALIDA / "alcaldias_resumen.csv", index=False)

# ---------------------------------------------------------------- 6. concentración (tamaño de la cuenta)
orden = ["1 anuncio", "2 a 4", "5 a 19", "20 o más"]
conc = pd.DataFrame({
    "tamano_cuenta": orden,
    "anuncios_junio": jun_todos.assign(t=ambos.tamano_cuenta).groupby("t").size().reindex(orden).values,
    "anuncios_nuevos": ambos[ambos.estado == "Nuevo"].groupby("tamano_cuenta").size().reindex(orden).fillna(0).astype(int).values,
})
conc["pct_junio"] = (conc.anuncios_junio / conc.anuncios_junio.sum() * 100).round(1)
conc["pct_nuevos"] = (conc.anuncios_nuevos / conc.anuncios_nuevos.sum() * 100).round(1)
conc.to_csv(SALIDA / "concentracion.csv", index=False)

# ---------------------------------------------------------------- 7. mapa base de alcaldías
g = json.loads(GEOJSON.read_text(encoding="utf-8"))
for f in g["features"]:
    f["properties"] = {"neighbourhood": f["properties"]["neighbourhood"]}
(SALIDA / "alcaldias.geojson").write_text(json.dumps(g, ensure_ascii=False), encoding="utf-8")

# ---------------------------------------------------------------- 8. cifras clave (para el texto)
nuevos = ambos[ambos.estado == "Nuevo"]
clave = {
    "estadio_lat": ESTADIO[0], "estadio_lon": ESTADIO[1],
    "anuncios_junio_2025": int(len(j25)),
    "anuncios_marzo_2026": int(len(mar_todos)),
    "anuncios_junio_2026": int(len(jun_todos)),
    "nuevos_vs_marzo": int((ambos.estado.isin(["Nuevo", "Reentra"])).sum()),
    "reentran": int((ambos.estado == "Reentra").sum()),
    "nunca_vistos": int(len(nuevos)),
    "nunca_vistos_sin_resenas_pct": round(float((nuevos.number_of_reviews == 0).mean() * 100), 1),
    "permanecen_sin_resenas_pct": round(float((ambos[ambos.estado == "Permanece"].number_of_reviews == 0).mean() * 100), 1),
    "salen": int((ambos.estado == "Sale").sum()),
    "precio_mediano_nuevos_cerca_6km": float(nuevos[nuevos.dist_estadio_km < 6].precio.median()),
    "precio_mediano_nuevos_lejos_6km": float(nuevos[nuevos.dist_estadio_km >= 6].precio.median()),
}
(SALIDA / "cifras_clave.json").write_text(json.dumps(clave, ensure_ascii=False, indent=2), encoding="utf-8")
print(json.dumps(clave, ensure_ascii=False, indent=2))
print(anillos.to_string(index=False))
print(conc.to_string(index=False))
# La app lee solo seis de estos archivos: se copian a app/data/
for nombre in ["serie_cortes.csv", "anuncios_mar_jun.csv", "celdas_mapa.csv",
               "alcaldias_resumen.csv", "alcaldias.geojson", "cifras_clave.json"]:
    shutil.copy2(SALIDA / nombre, APP / nombre)
for f in sorted(APP.iterdir()):
    print(f"app/data/{f.name:28s}{f.stat().st_size / 1024:9.1f} KB")
