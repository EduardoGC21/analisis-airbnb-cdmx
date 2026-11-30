"""Insumos de la historia del Mundial para el tablero, el reporte y la presentación.

Lee el panel de anuncios (nueve cortes de Inside Airbnb) y escribe en app/datos/:
  mundial_anuncios.csv.gz  un renglón por anuncio de junio de 2026 con su estado frente a marzo,
                        distancia al Estadio Azteca, anillo, reseñas, tamaño de la cuenta y precio
  mundial_marzo.csv.gz     un renglón por anuncio de marzo de 2026 (para contar los que salen y la base de cada anillo)
  mundial_serie.csv     anuncios por corte (los nueve)

Estados (junio frente a marzo de 2026):
  permanece  estaba en marzo y sigue en junio
  reaparece  no estaba en marzo, pero sí en algún corte anterior del panel
  nuevo      nunca lo habíamos visto en el panel
  sale       estaba en marzo y ya no en junio (solo en mundial_marzo.csv.gz)

Uso, desde la raíz del repositorio:  python scripts/preparar_mundial.py
"""
from pathlib import Path
import h3
import numpy as np
import pandas as pd

RAIZ = Path(__file__).resolve().parents[1]
PANEL = RAIZ / "datos_crudos" / "airbnb_listings_panel.parquet"
SALIDA = RAIZ / "app" / "datos"
GZ = {"method": "gzip", "mtime": 0}   # los CSV por anuncio van comprimidos
ESTADIO = (19.3029, -99.1505)          # Estadio Azteca (Ciudad de México)
ANILLOS = [0, 3, 6, 10, 15, np.inf]
NOMBRES = ["0 a 3 km", "3 a 6 km", "6 a 10 km", "10 a 15 km", "más de 15 km"]
MAR, JUN = "2026-03-30", "2026-06-15"


def km(lat, lon):
    """Distancia en línea recta (haversine) al estadio."""
    la1, lo1 = np.radians(ESTADIO[0]), np.radians(ESTADIO[1])
    la2, lo2 = np.radians(lat), np.radians(lon)
    a = np.sin((la2 - la1) / 2) ** 2 + np.cos(la1) * np.cos(la2) * np.sin((lo2 - lo1) / 2) ** 2
    return 6371 * 2 * np.arcsin(np.sqrt(a))


def tamano(n):
    return pd.cut(n, [0, 1, 4, 19, np.inf], labels=["1", "2 a 4", "5 a 19", "20 o más"]).astype(str)


p = pd.read_parquet(PANEL)
p["snapshot_date"] = p["snapshot_date"].astype(str).str[:10]
p["listing_id"] = p["listing_id"].astype(str)

serie = p.groupby("snapshot_date").agg(anuncios=("listing_id", "nunique"),
                                         completos=("is_entire_home", "sum")).reset_index().rename(columns={"snapshot_date": "corte"})

mar = p[p.snapshot_date == MAR].copy()
jun = p[p.snapshot_date == JUN].copy()
antes = set(p.loc[p.snapshot_date < MAR, "listing_id"])
en_mar = set(mar.listing_id)
en_jun = set(jun.listing_id)

jun["estado"] = np.where(jun.listing_id.isin(en_mar), "permanece",
                         np.where(jun.listing_id.isin(antes), "reaparece", "nuevo"))
mar["estado"] = np.where(mar.listing_id.isin(en_jun), "permanece", "sale")

for d in (jun, mar):
    d["km"] = km(d.latitude.values, d.longitude.values)
    d["anillo"] = pd.cut(d.km, ANILLOS, labels=NOMBRES, right=False).astype(str)
    d["tamano"] = tamano(d.calculated_host_listings_count)

    d["h3_8"] = [h3.cell_to_parent(c, 8) if isinstance(c, str) else None for c in d.h3]   # zona del tablero
    d["h3_7"] = [h3.cell_to_parent(c, 7) if isinstance(c, str) else None for c in d.h3]   # zona amplia, vista de ciudad

jun["sin_resenas"] =(jun.number_of_reviews.fillna(0) == 0).astype(int)
jun["precio"] = jun.price_for_analysis_mxn.where(jun.price_is_usable.fillna(False))
cols = ["listing_id", "host_id", "alcaldia", "h3", "h3_8", "h3_7", "latitude", "longitude", "km", "anillo", "estado", "room_type",
        "is_entire_home", "sin_resenas", "tamano", "precio"]
SALIDA.mkdir(parents=True, exist_ok=True)
jun[cols].rename(columns={"latitude": "lat", "longitude": "lng", "is_entire_home": "completo"}).to_csv(SALIDA / "mundial_anuncios.csv.gz", index=False, compression=GZ)
mar[["listing_id", "alcaldia", "h3", "h3_8", "km", "anillo", "estado", "is_entire_home"]].rename(
    columns={"is_entire_home": "completo"}).to_csv(SALIDA / "mundial_marzo.csv.gz", index=False, compression=GZ)
serie.to_csv(SALIDA / "mundial_serie.csv", index=False)

# ---- mismo periodo de 2023 (sin Mundial), para comparar: 29 de marzo → 27 de junio de 2023.
# Como el panel empieza en marzo de 2023, aquí "entra" es todo anuncio de junio que no estaba en marzo.
M23, J23 = "2023-03-29", "2023-06-27"
mar23 = p[p.snapshot_date == M23].copy()
jun23 = p[p.snapshot_date == J23].copy()
jun23["estado"] = np.where(jun23.listing_id.isin(set(mar23.listing_id)), "permanece", "entra")
mar23["estado"] = np.where(mar23.listing_id.isin(set(jun23.listing_id)), "permanece", "sale")
for d in (jun23, mar23):
    d["km"] = km(d.latitude.values, d.longitude.values)
    d["anillo"] = pd.cut(d.km, ANILLOS, labels=NOMBRES, right=False).astype(str)
    d["h3_8"] = [h3.cell_to_parent(c, 8) if isinstance(c, str) else None for c in d.h3]
    d["h3_7"] = [h3.cell_to_parent(c, 7) if isinstance(c, str) else None for c in d.h3]
jun23["precio"] = jun23.price_for_analysis_mxn.where(jun23.price_is_usable.fillna(False))
jun23[["listing_id", "alcaldia", "h3_8", "h3_7", "latitude", "longitude", "km", "anillo", "estado", "room_type", "precio"]].rename(
    columns={"latitude": "lat", "longitude": "lng"}).to_csv(SALIDA / "mundial_anuncios_2023.csv.gz", index=False, compression=GZ)
mar23[["listing_id", "alcaldia", "h3_8", "h3_7", "km", "anillo", "estado"]].to_csv(SALIDA / "mundial_marzo_2023.csv.gz", index=False, compression=GZ)
g23 = pd.DataFrame({"marzo": mar23.groupby("anillo").size(), "junio": jun23.groupby("anillo").size()}).reindex(NOMBRES)
g23["crec"] = 100 * (g23.junio / g23.marzo - 1)
print("2023:", len(mar23), "→", len(jun23), "entran", (jun23.estado == "entra").sum()); print(g23.round(1))

# ---- verificación contra el reporte del equipo
print(serie.to_string(index=False))
g = pd.DataFrame({"marzo": mar.groupby("anillo").size(), "junio": jun.groupby("anillo").size()}).reindex(NOMBRES)
g["crec"] = 100 * (g.junio / g.marzo - 1)
print(g.round(1))
print(jun.estado.value_counts())
print("sin reseñas %:", (100 * jun.groupby("estado").sin_resenas.mean()).round(1).to_dict())
nv = jun[jun.estado == "nuevo"]
print("tamaño nuevos %:", (100 * nv.tamano.value_counts(normalize=True)).round(1).to_dict())
print("tamaño todos %:", (100 * jun.tamano.value_counts(normalize=True)).round(1).to_dict())
ent = jun[jun.estado != "permanece"]
cerca = jun[jun.anillo == "0 a 3 km"]
print("precio mediano 0-3 km: nuevos/reaparecen", cerca[cerca.estado != "permanece"].precio.median(), "ya estaban", cerca[cerca.estado == "permanece"].precio.median())
alc = (jun.groupby("alcaldia").size() - mar.groupby("alcaldia").size()).sort_values(ascending=False)
print(alc.head(6)); print("top4 %", round(100 * alc.head(4).sum() / alc.sum(), 1))
