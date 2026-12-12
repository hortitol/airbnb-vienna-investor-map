"""
Airbnb Vienna Reviews – Full Preprocessing Pipeline
====================================================

Flujo secuencial de más a menos (raw → CSV listo para CA y LDA):

  1.  Carga de datos (reviews + listings)
  2.  Filtro por listing_id válido  →  merge con host_name / first_name
  3.  Filtro de fecha (verano 2025: 1 jun – 31 ago)
  4.  Eliminar comentarios nulos / vacíos
  5.  Limpieza superficial (HTML, emojis, espacios extra)
  6.  Filtro de longitud TEMPRANO (≥ mínimo absoluto en bruto) — descarte rápido
  7.  Filtro de idioma (solo inglés)
  8.  Redactar nombres del host (por listing)
  9.  Redactar nombres de persona restantes con NER (spaCy)
 10.  Pasar a minúsculas
 11.  Eliminar números
 12.  Eliminar puntuación y símbolos
 13.  Lematización (spaCy)
 14.  Eliminar stop words  (conservando negaciones con sus stems: doesn, isn, hadn…)
 15.  Filtro de longitud mínima de palabra (≥ 2 caracteres, elimina "t" residuales)
 16.  Normalización final + filtro de longitud DEFINITIVO (≥ percentil 30 del texto procesado)
 17.  Filtrar listings con ≥ 5 reseñas, muestrear 5, concatenar
 18.  Muestrear 500 listings y guardar CSV
"""

# ─────────────────────────────────────────────────────────────────────────────
# Imports
# ─────────────────────────────────────────────────────────────────────────────
import re
import pandas as pd
import spacy
from langdetect import detect, DetectorFactory

# ─────────────────────────────────────────────────────────────────────────────
# Configuración global
# ─────────────────────────────────────────────────────────────────────────────
DetectorFactory.seed = 0          # reproducibilidad en langdetect
RANDOM_STATE = 42

INPUT_REVIEWS  = "reviews.csv"
INPUT_LISTINGS = "listings_imputed_final_with_id.csv"
OUTPUT_PATH    = "reviews_cleaned_def_5.csv"

MIN_RAW_CHARS           = 50      # mínimo absoluto en bruto (filtro temprano, paso 6)
MIN_REVIEWS_PER_LISTING = 5       # mínimo de reseñas por listing para ser elegible
SAMPLE_PER_LISTING      = 5       # reseñas a muestrear por listing
MAX_LISTINGS            = 500     # número final de listings
NER_BATCH_SIZE          = 256     # tamaño de lote para spaCy

# ─────────────────────────────────────────────────────────────────────────────
# Modelo spaCy  (cargado una sola vez)
# ─────────────────────────────────────────────────────────────────────────────
nlp = spacy.load("en_core_web_sm")

# ─────────────────────────────────────────────────────────────────────────────
# Stop words
# ─────────────────────────────────────────────────────────────────────────────
# Palabras que deben conservarse aunque aparezcan en la lista de stop words.
#
# IMPORTANTE — stems de negación, no contracciones completas:
# La puntuación se elimina ANTES de quitar stop words, así que "doesn't"
# ya habrá sido convertido en "doesn t" cuando llegue aquí.
# Conservamos el stem ("doesn", "isn", "hadn"…) que transmite la negación,
# y la "t" residual se descarta después con el filtro de longitud mínima.
KEEP_WORDS = {
    "no", "nor", "not", "cannot",
    # stems de negación (resultado de eliminar el apóstrofe de las contracciones)
    "don",      # don't
    "doesn",    # doesn't
    "didn",     # didn't
    "isn",      # isn't
    "wasn",     # wasn't
    "weren",    # weren't
    "hasn",     # hasn't
    "haven",    # haven't
    "hadn",     # hadn't
    "won",      # won't  (ambigüedad aceptable: también pasado de "win")
    "wouldn",   # wouldn't
    "shouldn",  # shouldn't
    "couldn",   # couldn't
    "mustn",    # mustn't
    "but", "very", "too", "only", "so",
}

# Palabras específicas del dominio que queremos eliminar adicionalmente
EXTRA_STOP_WORDS = {
    "apartment", "apartments", "vienna", "stay", "stayed", "stays", "get", "can",  "homes", "home",
}

# Stop words finales: (lista spaCy + extras) menos las protegidas
STOP_WORDS = (nlp.Defaults.stop_words | EXTRA_STOP_WORDS) - KEEP_WORDS

# ─────────────────────────────────────────────────────────────────────────────
# Tokens genéricos que se ignoran al extraer nombres del host
# ─────────────────────────────────────────────────────────────────────────────
HOST_TOKEN_IGNORE = {
    "and", "friends", "team", "apartments", "apartment",
    "rental", "rentals", "company", "homes", "home", "host",
}

# ─────────────────────────────────────────────────────────────────────────────
# Expresiones regulares compiladas
# ─────────────────────────────────────────────────────────────────────────────
RE_HTML_BR     = re.compile(r"<br\s*/?>", re.IGNORECASE)
RE_EMOJI       = re.compile(
    "["
    "\U0001F300-\U0001F5FF"
    "\U0001F600-\U0001F64F"
    "\U0001F680-\U0001F6FF"
    "\U0001F700-\U0001F77F"
    "\U0001F780-\U0001F7FF"
    "\U0001F800-\U0001F8FF"
    "\U0001F900-\U0001F9FF"
    "\U0001FA00-\U0001FA6F"
    "\U0001FA70-\U0001FAFF"
    "\U00002700-\U000027BF"
    "\U000024C2-\U0001F251"
    "]+",
    re.UNICODE,
)
RE_NUMBERS     = re.compile(r"\d+")
RE_PUNCTUATION = re.compile(r"[^\w\s]")          # elimina todo excepto letras, dígitos y espacios
RE_WORD        = re.compile(r"[A-Za-zÀ-ÖØ-öø-ÿ][A-Za-zÀ-ÖØ-öø-ÿ'-]*")
RE_ORP_POSSESS = re.compile(r"(?:(?<=^)|(?<=\s))[\u2019']s\b", re.IGNORECASE)
RE_SPACES      = re.compile(r"\s+")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 1 – Carga de datos
# ═════════════════════════════════════════════════════════════════════════════
print("── Paso 1: Carga de datos ───────────────────────────────────────────────")

reviews  = pd.read_csv(INPUT_REVIEWS)
listings = pd.read_csv(INPUT_LISTINGS, sep=";", usecols=["id", "host_name", "first_name"])

# Asegurar tipos numéricos en los IDs
listings["id"] = pd.to_numeric(listings["id"], errors="coerce")
listings        = listings.dropna(subset=["id"]).copy()
listings["id"]  = listings["id"].astype("int64")

reviews["listing_id"] = pd.to_numeric(reviews["listing_id"], errors="coerce")
reviews                = reviews.dropna(subset=["listing_id"]).copy()
reviews["listing_id"]  = reviews["listing_id"].astype("int64")

print(f"  Reseñas cargadas:  {len(reviews):,}")
print(f"  Listings cargados: {len(listings):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 2 – Filtrar por listing_id válido y añadir datos del host
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 2: Filtro por listing_id válido ─────────────────────────────────")

valid_ids = set(listings["id"])
reviews   = reviews[reviews["listing_id"].isin(valid_ids)].copy()

# Merge para obtener host_name y first_name (necesarios en el Paso 8)
reviews = reviews.merge(
    listings.rename(columns={"id": "listing_id"}),
    on="listing_id",
    how="left",
)

print(f"  Reseñas tras filtro de IDs: {len(reviews):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 3 – Filtro de fecha: verano 2025 (1 jun – 31 ago)
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 3: Filtro de fecha (verano 2025) ────────────────────────────────")

reviews["date"] = pd.to_datetime(reviews["date"], errors="coerce")
reviews = reviews[
    reviews["date"].between("2025-06-01", "2025-08-31", inclusive="both")
].copy()

print(f"  Reseñas tras filtro de fecha: {len(reviews):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 4 – Eliminar comentarios nulos o vacíos
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 4: Eliminar comentarios nulos / vacíos ──────────────────────────")

reviews = reviews[reviews["comments"].notna()].copy()
reviews["comments"] = reviews["comments"].astype(str)
reviews = reviews[reviews["comments"].str.strip().ne("")].copy()

print(f"  Reseñas tras eliminar nulos: {len(reviews):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 5 – Limpieza superficial: HTML, emojis y espacios extra
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 5: Limpieza superficial (HTML, emojis, espacios) ────────────────")

def basic_clean(text: str) -> str:
    text = RE_HTML_BR.sub(" ", text)      # <br> → espacio
    text = RE_EMOJI.sub("", text)         # eliminar emojis
    text = RE_SPACES.sub(" ", text).strip()
    return text

reviews["comments"] = reviews["comments"].apply(basic_clean)
reviews = reviews[reviews["comments"].str.strip().ne("")].copy()

print(f"  Reseñas tras limpieza superficial: {len(reviews):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 6 – Filtro de longitud TEMPRANO: descartar reseñas trivialmente cortas
#
# No usamos el percentil 30 aquí porque el texto aún no está procesado;
# ese umbral se aplica en el Paso 15, sobre el texto final.
# Este filtro solo evita que textos claramente insignificantes pasen por
# el pipeline costoso de NER y lematización.
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 6: Filtro de longitud temprano (≥ mínimo absoluto en bruto) ─────")

reviews = reviews[reviews["comments"].str.len() >= MIN_RAW_CHARS].copy()

print(f"  Mínimo absoluto: {MIN_RAW_CHARS} caracteres en bruto")
print(f"  Reseñas tras filtro temprano: {len(reviews):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 7 – Filtro de idioma: solo inglés
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 7: Detección de idioma (solo inglés) ────────────────────────────")

def safe_detect_lang(text: str) -> str:
    try:
        return detect(text)
    except Exception:
        return "unknown"

reviews["lang"] = reviews["comments"].apply(safe_detect_lang)
reviews = reviews[reviews["lang"] == "en"].copy()
reviews = reviews.drop(columns=["lang"])

print(f"  Reseñas tras filtro de idioma: {len(reviews):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 8 – Redactar nombres del host en cada reseña
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 8: Redacción de nombres del host ────────────────────────────────")

def extract_host_tokens(host_name, first_name) -> set:
    """Devuelve tokens alfabéticos (en minúscula) de los campos de nombre del host."""
    tokens = set()
    for value in (host_name, first_name):
        if pd.isna(value):
            continue
        for match in RE_WORD.finditer(str(value)):
            token = match.group(0).lower()
            if token.endswith("'s") or token.endswith("\u2019s"):
                token = token[:-2]
            token = "".join(ch for ch in token if ch.isalpha())
            if len(token) > 2 and token not in HOST_TOKEN_IGNORE:
                tokens.add(token)
    return tokens

def remove_host_tokens(text: str, host_tokens: set) -> str:
    """Sustituye por espacio cualquier token que coincida con el nombre del host."""
    if not host_tokens:
        return text

    def replace_if_host_name(match):
        word = match.group(0)
        normalized = "".join(ch for ch in word.lower() if ch.isalpha())
        return "" if normalized in host_tokens else word

    text = RE_WORD.sub(replace_if_host_name, text)
    text = RE_ORP_POSSESS.sub(" ", text)       # limpiar 's huérfanos
    return RE_SPACES.sub(" ", text).strip()

# Caché para no recalcular tokens por listing
_host_token_cache: dict[int, set] = {}

def redact_host_row(row) -> str:
    lid = row["listing_id"]
    if lid not in _host_token_cache:
        _host_token_cache[lid] = extract_host_tokens(row["host_name"], row["first_name"])
    return remove_host_tokens(row["comments"], _host_token_cache[lid])

reviews["comments"] = reviews.apply(redact_host_row, axis=1)
reviews = reviews[reviews["comments"].str.strip().ne("")].copy()

print(f"  Reseñas tras redacción del host: {len(reviews):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 9 – Redactar nombres de personas restantes con NER (spaCy)
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 9: Redacción de personas con NER (spaCy) ────────────────────────")

def redact_persons_from_doc(text: str, doc) -> str:
    """Elimina entidades PERSON detectadas por spaCy (incluyendo el 's possesivo)."""
    spans_to_remove = []
    for ent in doc.ents:
        if ent.label_ != "PERSON":
            continue
        start, end = ent.start_char, ent.end_char
        if text[end : end + 2].lower() in {"'s", "\u2019s"}:
            end += 2
        if spans_to_remove and start < spans_to_remove[-1][1]:
            continue                        # evitar solapamientos
        spans_to_remove.append((start, end))

    if not spans_to_remove:
        return text

    parts, cursor = [], 0
    for start, end in spans_to_remove:
        parts.append(text[cursor:start])
        cursor = end
    parts.append(text[cursor:])

    result = "".join(parts)
    result = RE_ORP_POSSESS.sub(" ", result)
    return RE_SPACES.sub(" ", result).strip()

texts_for_ner = reviews["comments"].tolist()
ner_results   = [
    redact_persons_from_doc(text, doc)
    for text, doc in zip(
        texts_for_ner,
        nlp.pipe(texts_for_ner, batch_size=NER_BATCH_SIZE),
    )
]
reviews["comments"] = ner_results
reviews = reviews[reviews["comments"].str.strip().ne("")].copy()

print(f"  Reseñas tras NER: {len(reviews):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 10 – Pasar a minúsculas
# (debe hacerse ANTES de quitar números, puntuación y stop words)
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 10: Minúsculas ──────────────────────────────────────────────────")

reviews["comments"] = reviews["comments"].str.lower()


# ═════════════════════════════════════════════════════════════════════════════
# PASO 11 – Eliminar números
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 11: Eliminar números ────────────────────────────────────────────")

reviews["comments"] = reviews["comments"].str.replace(RE_NUMBERS, "", regex=True)


# ═════════════════════════════════════════════════════════════════════════════
# PASO 12 – Eliminar puntuación y símbolos
#
# Va ANTES de las stop words deliberadamente:
# "doesn't" → "doesn t",  "won't" → "won t",  "isn't" → "isn t" …
# Los stems resultantes ("doesn", "won", "isn"…) están en KEEP_WORDS,
# y la "t" residual desaparecerá en el filtro de longitud mínima (Paso 15).
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 12: Eliminar puntuación y símbolos ──────────────────────────────")

reviews["comments"] = reviews["comments"].str.replace(RE_PUNCTUATION, " ", regex=True)
reviews["comments"] = reviews["comments"].apply(lambda t: RE_SPACES.sub(" ", t).strip())


# ═════════════════════════════════════════════════════════════════════════════
# PASO 13 – Lematización (spaCy)
#
# Va ANTES de las stop words para maximizar la cobertura:
# p.ej. "staying" → "stay", que sí está en EXTRA_STOP_WORDS y se eliminará
# en el paso siguiente. Si lematizáramos después, esa variante se escaparía.
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 13: Lematización ────────────────────────────────────────────────")

texts_for_lemma = reviews["comments"].tolist()
lemmatised = [
    " ".join(token.lemma_ for token in doc if not token.is_space)
    for doc in nlp.pipe(
        texts_for_lemma,
        batch_size=NER_BATCH_SIZE,
        disable=["ner", "parser"],   # no necesitamos NER ni parser aquí
    )
]
reviews["comments"] = lemmatised


# ═════════════════════════════════════════════════════════════════════════════
# PASO 14 – Eliminar stop words (conservando negaciones y modificadores clave)
#
# Los tokens ya son letras puras y están en su forma lema, así que la
# comparación con KEEP_WORDS y STOP_WORDS es directa y tiene máxima cobertura.
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 14: Eliminar stop words ─────────────────────────────────────────")

def remove_stop_words(text: str) -> str:
    return " ".join(word for word in text.split() if word not in STOP_WORDS)

reviews["comments"] = reviews["comments"].apply(remove_stop_words)


# ═════════════════════════════════════════════════════════════════════════════
# PASO 15 – Filtro de longitud mínima de palabra: eliminar tokens de 1 carácter
#
# Tras eliminar puntuación, contracciones como "don't" generan una "t"
# suelta. Este filtro la elimina sin tocar palabras válidas de 2+ letras
# (como "no", que está en KEEP_WORDS y tiene 2 caracteres).
# Las preposiciones cortas de 2 letras ("in", "at", "of"…) ya habrán
# sido eliminadas por las stop words.
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 15: Filtro de longitud mínima de palabra (≥ 2 caracteres) ───────")

reviews["comments"] = reviews["comments"].apply(
    lambda text: " ".join(word for word in text.split() if len(word) >= 2)
)
reviews = reviews[reviews["comments"].str.strip().ne("")].copy()


# ═════════════════════════════════════════════════════════════════════════════
# PASO 16 – Normalización final + filtro de longitud DEFINITIVO
#
# Ahora sí aplicamos el percentil 30, sobre el texto completamente procesado.
# Es aquí donde tiene sentido: eliminamos reseñas que, tras todo el
# preprocesamiento, han quedado demasiado cortas para ser informativas.
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 16: Limpieza final + filtro de longitud definitivo ──────────────")

reviews["comments"] = reviews["comments"].apply(lambda t: RE_SPACES.sub(" ", t).strip())
reviews = reviews[reviews["comments"].str.strip().ne("")].copy()

reviews["char_len"] = reviews["comments"].str.len()
p30     = reviews["char_len"].quantile(0.30)
reviews = reviews[reviews["char_len"] >= p30].copy()
reviews = reviews.drop(columns=["char_len"])

print(f"  Umbral percentil 30 (texto procesado): {p30:.0f} caracteres")
print(f"  Reseñas finales antes de agrupar: {len(reviews):,}")
print(f"  Distribución de longitudes (texto procesado):")
print(reviews["comments"].str.len().describe().to_string())


# ═════════════════════════════════════════════════════════════════════════════
# PASO 17 – Filtrar listings con ≥ 5 reseñas, muestrear 5 y concatenar
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 17: Agrupación, muestreo y concatenación ────────────────────────")

# Solo listings con suficientes reseñas
eligible = reviews.groupby("listing_id").filter(
    lambda g: len(g) >= MIN_REVIEWS_PER_LISTING
)

# Muestrear exactamente SAMPLE_PER_LISTING reseñas por listing
sampled = eligible.groupby("listing_id").sample(
    n=SAMPLE_PER_LISTING,
    random_state=RANDOM_STATE,
)

# Concatenar las reseñas muestreadas en un único documento por listing
combined = (
    sampled.groupby("listing_id")["comments"]
    .apply(lambda s: " ".join(s.tolist()))
    .reset_index(name="combined_review")
)

print(f"  Listings elegibles: {len(combined):,}")


# ═════════════════════════════════════════════════════════════════════════════
# PASO 18 – Muestrear 500 listings y guardar CSV
# ═════════════════════════════════════════════════════════════════════════════
print("\n── Paso 18: Muestrear 500 listings y guardar ────────────────────────────")

if len(combined) > MAX_LISTINGS:
    combined = combined.sample(n=MAX_LISTINGS, random_state=RANDOM_STATE)

combined = combined[["listing_id", "combined_review"]].sort_values("listing_id")
combined.to_csv(OUTPUT_PATH, index=False)

print(f"  Filas en el CSV de salida: {len(combined)}")
print(f"  Guardado en: {OUTPUT_PATH}")