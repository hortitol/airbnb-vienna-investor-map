import re
import pandas as pd
import numpy as np
import gender_guesser.detector as gender
from math import radians, sin, cos, sqrt, atan2
from datetime import date

# ── Cargar datos ────────────────────────────────────────────────────────────
df = pd.read_csv("listings_cleaned_out_neighImp.csv", sep=";", low_memory=False)

TODAY = date.today()

# ════════════════════════════════════════════════════════════════════════════
# 1. GÉNERO  (2 pasos: filtro empresa + gender_guesser)
# ════════════════════════════════════════════════════════════════════════════
d = gender.Detector()

COMPANY_RE = re.compile(
    r'\b(apt|apts|gmbh|inc|llc|hotel|hostel|the|vienna|wien|haus|home|'
    r'suites?|apartments?|rentals?|properties|group|management|'
    r'concierge|studio|residenc\w*)\b',
    re.IGNORECASE
)

def get_gender(name):
    if pd.isna(name) or str(name).strip() == "":
        return "unknown"
    if COMPANY_RE.search(str(name)):
        return "company"
    first_name = str(name).strip().split()[0]
    result = d.get_gender(first_name, "austria")
    if result in ("male", "mostly_male"):
        return "male"
    elif result in ("female", "mostly_female"):
        return "female"
    else:
        return "unknown"  # andy + unknown → ambiguo

df["first_name"]   = df["host_name"].str.strip().str.split().str[0]
df["genero"]       = df["host_name"].apply(get_gender)

print("=== Distribución género ===")
print(df["genero"].value_counts())
print("✓ genero creado")

# ════════════════════════════════════════════════════════════════════════════
# 2. DISTANCIA AL CENTRO (Haversine → Stephansplatz, Viena)
# ════════════════════════════════════════════════════════════════════════════
VIENNA_CENTER_LAT = 48.208493   # Stephansplatz
VIENNA_CENTER_LON = 16.373140

EARTH_RADIUS_KM = 6371.0

def haversine_km(lat1, lon1, lat2=VIENNA_CENTER_LAT, lon2=VIENNA_CENTER_LON):
    """Distancia en km entre dos puntos geográficos (fórmula de Haversine)."""
    if pd.isna(lat1) or pd.isna(lon1):
        return np.nan
    rlat1, rlon1, rlat2, rlon2 = map(radians, [lat1, lon1, lat2, lon2])
    dlat = rlat2 - rlat1
    dlon = rlon2 - rlon1
    a = sin(dlat / 2) ** 2 + cos(rlat1) * cos(rlat2) * sin(dlon / 2) ** 2
    return EARTH_RADIUS_KM * 2 * atan2(sqrt(a), sqrt(1 - a))

df["dist_centro_km"] = df.apply(
    lambda row: haversine_km(row["latitude"], row["longitude"]), axis=1
)
print("✓ dist_centro_km creada")

# ════════════════════════════════════════════════════════════════════════════
# 3. FEATURES DE FECHAS
# ════════════════════════════════════════════════════════════════════════════

# ── 3a. Antigüedad del host (días desde host_since) ─────────────────────────
df["host_since"] = pd.to_datetime(df["host_since"], errors="coerce")

df["host_antiguedad_dias"] = df["host_since"].apply(
    lambda d: (TODAY - d.date()).days if pd.notna(d) else np.nan
)
print("✓ host_antiguedad_dias creada")

# ── 3b. Días desde la primera reseña ────────────────────────────────────────
df["first_review"] = pd.to_datetime(df["first_review"], errors="coerce")

df["dias_desde_primera_resena"] = df["first_review"].apply(
    lambda d: (TODAY - d.date()).days if pd.notna(d) else np.nan
)

print("✓ dias_desde_primera_resena creada")

# ── 3c. Días desde la última reseña (actividad reciente) ────────────────────
df["last_review"] = pd.to_datetime(df["last_review"], errors="coerce")

df["dias_desde_ultima_resena"] = df["last_review"].apply(
    lambda d: (TODAY - d.date()).days if pd.notna(d) else np.nan
)

print("✓ dias_desde_ultima_resena creada")

# ════════════════════════════════════════════════════════════════════════════
# RESUMEN
# ════════════════════════════════════════════════════════════════════════════
new_cols = [
    "genero",
    "dist_centro_km",
    "host_antiguedad_dias",
    "dias_desde_primera_resena",
    "dias_desde_ultima_resena",
]

print("\n=== Estadísticas de nuevas features ===")
print(df[new_cols].describe(include="all").T.to_string())

# ════════════════════════════════════════════════════════════════════════════
# GUARDAR
# ════════════════════════════════════════════════════════════════════════════
df.to_csv("listings_cleaned_out_neighImp_featExtr.csv", sep=";", index=False)
print("\n✓ Archivo guardado: listings_cleaned_out_neighImp_featExtr.csv")