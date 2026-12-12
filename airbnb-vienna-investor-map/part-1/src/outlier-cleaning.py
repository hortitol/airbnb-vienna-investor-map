import pandas as pd

# IDs a eliminar
ids_to_remove = [
    45516093, 45695910, 45696184, 45696401, 45696999,
    45697310, 45697418, 45697534, 45697626, 9172502, 11820112, 19676329, 26833704,
    29380588, 35109154, 40192328, 49868560
]

read_path = "listings_preprocesado.csv"
save_path = "listings_cleaned_out.csv"

df = pd.read_csv(read_path, sep=";")

rows_before = len(df)
df = df[~df["id"].isin(ids_to_remove)]
rows_after = len(df)

print(f"Filas antes: {rows_before}")
print(f"Filas eliminadas: {rows_before - rows_after}")
print(f"Filas después: {rows_after}")

# Poner a missing variables outlier de IDs específicos
import numpy as np
outlier_to_missing = {
    7008709: ["minimum_nights"],
    36375746: ["maximum_nights"],
    36376292: ["maximum_nights"],
    36406300: ["maximum_nights"],
    40104517: ["maximum_nights"],
    50415989: ["price"],
}
for id_val, cols in outlier_to_missing.items():
    mask = df["id"] == id_val
    if mask.any():
        df.loc[mask, cols] = np.nan
        print(f"id={id_val}: {cols} -> NaN")
    else:
        print(f"id={id_val}: no trobat (potser eliminat)")

df.to_csv("listings_cleaned_out.csv", sep=";", index=False)
print(f"\nArchivo guardado: {save_path}")
