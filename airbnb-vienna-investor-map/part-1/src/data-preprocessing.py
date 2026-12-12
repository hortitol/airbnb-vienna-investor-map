import pandas as pd
import numpy as np
import re

def preprocess_listings(input_file, output_file):
    print("Leyendo el CSV...")
    df = pd.read_csv(input_file, low_memory=False)

    # 1. Eliminar variables solicitadas (las que pusiste solas en la lista)
    # Añado 'host_picture_url' y 'neighbourhood_group_cleansed' que son los nombres exactos en el CSV de Airbnb
    cols_to_drop = [
        'listing_url',
        'scrape_id',
        'last_scraped',
        'source',
        'picture_url',
        'host_url',
        'host_thumbnail_url',
        'host_picture_url',  # equivalente a host_picture
        'neighbourhood_group_cleansed', # equivalente a neighbourd_group_cleansed
        'bathrooms',
        'calendar_updated',
        'calendar_last_scraped',
        'license',
        'minimum_minimum_nights',
        'maximum_minimum_nights',
        'minimum_maximum_nights',
        'minimum_nights_avg_ntm',
        'maximum_nights_avg_ntm'
    ]
    
    cols_to_drop_existing = [c for c in cols_to_drop if c in df.columns]
    df = df.drop(columns=cols_to_drop_existing)
    print(f"Columnas eliminadas: {cols_to_drop_existing}")

    # 2. Funciones de mapeo a binario para las variables booleanas (t/f)
    binary_map = {'t': 1, 'f': 0, 'True': 1, 'False': 0, True: 1, False: 0}
    
    cols_to_encode = [
        'host_is_superhost',
        'host_has_profile_pic',
        'host_identity_verified',
        'has_availability',
        'instant_bookable'
    ]
    
    for col in cols_to_encode:
        if col in df.columns:
            df[col] = df[col].map(binary_map)
            print(f"Variable '{col}' codificada a binario (1 y 0).")

    # 3. host_verifications -> múltiples columnas binarias por cada tipo
    if 'host_verifications' in df.columns:
        # Limpiar corchetes y comillas (ej: "['email', 'phone']" -> "email, phone")
        cleaned_verifs = df['host_verifications'].fillna('').astype(str).str.replace(r"\[|\]|'|\"", "", regex=True)
        # Separar por coma y espacio, creando dummies (1 si existe, 0 si no)
        dummies = cleaned_verifs.str.get_dummies(sep=', ')
        # Añadir un prefijo para identificar las columnas fácilmente
        dummies = dummies.add_prefix('host_verif_')
        # Concatenar con el dataframe
        df = pd.concat([df, dummies], axis=1)
        # Eliminar la variable original
        df = df.drop(columns=['host_verifications'])
        print(f"Variable 'host_verifications' desglosada en {dummies.shape[1]} columnas binarias.")

    # 4. bathrooms_text -> codificar per saber quants hi ha i si és shared
    if 'bathrooms_text' in df.columns:
        def parse_bathrooms(text):
            if pd.isna(text):
                return np.nan, 0 # asumimos np.nan si no hay info, shared = 0
            text = str(text).lower()
            
            # ¿Es compartida?
            is_shared = 1 if 'shared' in text else 0
            
            # ¿Cuántos baños?
            num = re.findall(r'[\d\.]+', text)
            if num:
                qty = float(num[0]) # extrae por ej. 1.5 de "1.5 baths"
            elif 'half-bath' in text:
                qty = 0.5
            else:
                qty = np.nan
                
            return qty, is_shared

        df[['bathrooms_qty', 'bathrooms_is_shared']] = df['bathrooms_text'].apply(
            lambda x: pd.Series(parse_bathrooms(x))
        )
        df = df.drop(columns=['bathrooms_text'])
        print("Variable 'bathrooms_text' separada en 'bathrooms_qty' y 'bathrooms_is_shared', y luego eliminada.")

    # 5. amenities -> categorizar según The 2026 Airbnb Amenities Checklist
    if 'amenities' in df.columns:
        # Tier 3: Luxury & Premium (Revenue Maximizers)
        # Artículo: hot tub (+14% ADR), pool, sauna/steam, home theater/projector,
        # EV charger, fire pit, kayak/paddleboard, telescope, record player, espresso,
        # smart home, video doorbell, bluetooth speaker, starlink
        # + sound system (art.: "High-end Bluetooth speaker"), piano (experience amenity),
        # lake access (waterfront premium), concierge, beachfront, waterfront, boat
        tier_3_keywords = [
            'hot tub', 'pool', 'sauna', 'steam', 'projector', 'home theater',
            'ev charger', 'fire pit', 'kayak', 'paddleboard', 'boat', 'telescope',
            'record player', 'espresso', 'concierge', 'smart home', 'beachfront', 'waterfront',
            'video doorbell', 'bluetooth speaker', 'starlink',
            'sound system', 'piano', 'lake access'
        ]
        
        # Tier 2: Competitive Edge (Booking Drivers)
        # Artículo: workspace/ergonomic, blackout curtains, sound/white noise machine,
        # robes/slippers, dishwasher, spices, blender, wine glasses, cookware,
        # free parking, outdoor dining, grill/BBQ, bikes, board games/books,
        # pack'n play/crib/high chair/baby gate/outlet covers/window guards (family-friendly)
        # + elevator (ventaja competitiva en edificios antiguos europeos),
        # pets/luggage/long term (ventajas competitivas), vistas, gym, breakfast, etc.
        tier_2_keywords = [
            'workspace', 'office', 'ergonomic', 'blackout curtains', 'room-darkening shades',
            'sound machine', 'white noise', 'robes', 'slippers', 'dishwasher', 'spice',
            'blender', 'wine glasses', 'baking sheet', 'barbecue', 'bbq', 'grill', 'outdoor dining',
            'free parking', 'parking on premises', 'bikes', 'board games', 'books',
            'pack \u2019n play', 'travel crib', 'crib', 'high chair', 'baby gate', 'children',
            'outlet covers', 'window guards', 'baby bath', 'changing table', 'game console',
            'elevator', 'pets allowed', 'luggage dropoff allowed', 'long term stays allowed',
            'patio or balcony', 'outdoor furniture', 'backyard', 'single level home',
            'paid parking', 'street parking', 'host greets you', 'cleaning available during stay',
            'safe', 'courtyard view', 'city skyline view', 'garden view', 'park view',
            'exercise equipment', 'gym', 'breakfast',
            'sun loungers', 'outdoor shower', 'hammock'
        ]
        
        # Tier 1: Non-Negotiable (Table Stakes)
        # Artículo: WiFi, AC/heating, hot water, towels/linens, kitchen basics,
        # coffee maker, fridge, microwave, hair dryer, iron, smoke/CO alarm,
        # first aid, fire extinguisher, hangers, pillows/blankets, TV, self check-in,
        # washer/dryer, cleaning supplies
        # + essentials, dishes, shampoo, oven, stove, etc. (cocina y baño básicos)
        tier_1_keywords = [
            'wifi', 'internet', 'air conditioning', 'heating', 'hot water',
            'linens', 'towels', 'kitchen', 'cooking basics', 'coffee maker', 'coffee',
            'refrigerator', 'microwave', 'hair dryer', 'iron', 'smoke alarm',
            'carbon monoxide', 'first aid', 'fire extinguisher', 'hangers',
            'pillows', 'blankets', 'tv', 'self check-in', 'keypad', 'smart lock',
            'lockbox', 'washer', 'dryer', 'cleaning products',
            'essentials', 'dishes and silverware', 'shampoo', 'oven', 'stove', 'freezer', 'toaster',
            'bathtub', 'shower gel', 'body soap', 'conditioner', 'private entrance', 'clothing storage',
            'portable fans', 'laundromat nearby', 'lock on bedroom door', 'exterior security cameras',
            'mini fridge', 'smoking allowed', 'trash compactor',
            'bidet', 'mosquito net', 'ceiling fan', 'rice maker', 'bread maker',
            'noise decibel monitors'
        ]
        
        def assign_amenity_tier(amenity_str):
            if pd.isna(amenity_str) or str(amenity_str).strip() in ['[]', '']:
                return 0 # Nivel 0: Sin información
            
            amenities_lower = str(amenity_str).lower()
            
            # Si tiene al menos una de las características Premium/Lujo
            if any(k in amenities_lower for k in tier_3_keywords):
                return 3
            
            # Si tiene características de Ventaja Competitiva
            if any(k in amenities_lower for k in tier_2_keywords):
                return 2
            
            # Si tiene comodidades básicas
            if any(k in amenities_lower for k in tier_1_keywords):
                return 1
            
            # Si hay comodidades descritas pero no se ajustan a ninguna keyword de arriba 
            return 1 
            
        df['amenities_tier'] = df['amenities'].apply(assign_amenity_tier)
        df = df.drop(columns=['amenities'])
        print("Variable 'amenities' clasificada en 'amenities_tier' (Tiers 0, 1, 2, 3 según guía).")

    # 6. Limpiar price quitando '$' y convirtiendo a numérico
    if 'price' in df.columns:
        df['price'] = df['price'].astype(str).str.replace(r'[\$,]', '', regex=True).astype(float)
        print("Variable 'price' limpiada de símbolos y convertida a numérica.")

    # 7. Convertir porcentajes a proporciones (ej: 100% -> 1.00, 95% -> 0.95)
    for col in ['host_response_rate', 'host_acceptance_rate']:
        if col in df.columns:
            # Eliminamos el % y forzamos a numérico (si hay 'N/A' se volverá NaN)
            df[col] = pd.to_numeric(df[col].astype(str).str.replace('%', '', regex=False), errors='coerce') / 100.0
            print(f"Variable '{col}' convertida a proporciones decimales (0.xx).")

    # 8. neighbourhood_cleansed -> arreglar encoding y crear neighbourhood
    if 'neighbourhood_cleansed' in df.columns:
        encoding_fix = {
            'Landstra§e': 'Landstraße',
            'Rudolfsheim-F\x9fnfhaus': 'Rudolfsheim-Fünfhaus',
            'W\x8ahring': 'Währing',
            'D\x9abling': 'Döbling'
        }

        df['neighbourhood_cleansed'] = df['neighbourhood_cleansed'].replace(encoding_fix)
        df['neighbourhood'] = df['neighbourhood_cleansed']
        df = df.drop(columns=['neighbourhood_cleansed'])
        print("Variable 'neighbourhood_cleansed' corregida, copiada a 'neighbourhood' y eliminada.")

    # Guardamos el resultado preprocesado optimizado para Excel en español
    print(f"Guardando el CSV resultante en {output_file}...")
    df.to_csv(output_file, index=False, sep=';', decimal=',')
    print("¡Listo! Archivo guardado con éxito optimizado para Excel.")

if __name__ == "__main__":
    input_csv = "listings.csv"
    output_csv = "listings_preprocessed.csv"
    preprocess_listings(input_csv, output_csv)
