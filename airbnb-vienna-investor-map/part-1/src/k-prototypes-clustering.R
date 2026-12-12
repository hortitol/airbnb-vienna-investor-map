# =============================================================================
# CLUSTERING: K-Prototypes (Gower²) + Jerárquico sobre centroides
# Base de datos: Airbnb listings
# =============================================================================

# --- 1. LIBRERÍAS -------------------------------------------------------------
library(clustMixType)   # kproto con distancia Gower²
library(dplyr)
library(cluster)        # daisy (Gower para jerárquico)
library(tidyr)

# --- 2. CARGA DE DATOS -------------------------------------------------------
df_raw <- read.csv(
  "listings_imputed_final.csv",
  sep      = ";",
  fileEncoding = "latin1",   # maneja ä ö ü ß ñ etc.
  stringsAsFactors = FALSE
)

str(df_raw)
# --- 3. SELECCIÓN DE VARIABLES -----------------------------------------------
# Excluimos: identificadores, texto libre, fechas
vars_excluir <- c(
  "name", "description", "neighborhood_overview",
  "host_name", "host_about",
  "host_since", "first_review", "last_review", "has_availability",
  "host_verif_phone", "host_has_profile_pic", "host_verif_email",
  "host_identity_verified", "availability_eoy", "availability_60"
)

df <- df_raw %>% select(-all_of(vars_excluir))
str(df)
# Variables categóricas: convertir a factor
vars_cat <- c(
  "host_response_time",
  "host_is_superhost",
  "neighbourhood",
  "host_neighbourhood",
  "host_location",
  "property_type",
  "room_type",
  "instant_bookable",
  "bathrooms_is_shared",
  "host_verif_work_email",
  "amenities_tier"
)

# Solo convertimos las que existen en el df
vars_cat <- intersect(vars_cat, colnames(df))

df[vars_cat] <- lapply(df[vars_cat], as.factor)

# Variables numéricas: el resto (que no sean factor ni carácter)
vars_num <- colnames(df)[sapply(df, is.numeric)]

cat("Variables numéricas:", length(vars_num), "\n")
cat("Variables categóricas:", length(vars_cat), "\n")

# --- 4. K-PROTOTYPES CON DISTANCIA GOWER² ------------------------------------
# clustMixType usa distancia Gower por defecto.
# lambda = NULL → se estima automáticamente equilibrando num/cat.

set.seed(123)
K <- 20

kproto_model <- kproto(
  x       = df,
  k       = K,
  lambda  = NULL,    # estimación automática del peso cat/num
  d.power = 2,       # Gower²
  nstart  = 10,      # repeticiones para evitar mínimos locales
  verbose = TRUE
)

cat("\nTamaño de cada cluster:\n")
print(table(kproto_model$cluster))

# Añadimos la asignación al dataframe original
df_raw$cluster_kproto <- kproto_model$cluster

# --- 5. CÁLCULO DE CENTROIDES (mediana / moda) --------------------------------
# Para cada uno de los 20 clusters calculamos:
#   - Mediana  → variables numéricas
#   - Moda     → variables categóricas

moda <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

df_cluster <- df
df_cluster$cluster_kproto <- kproto_model$cluster

centroides <- df_cluster %>%
  group_by(cluster_kproto) %>%
  summarise(
    across(all_of(vars_num), \(x) mean(x, na.rm = TRUE)),
    across(all_of(vars_cat), moda),
    .groups = "drop"
  )

cat("\nCentroides calculados (", nrow(centroides), "filas ×",
    ncol(centroides) - 1, "variables)\n")

# --- 6. CLUSTERING JERÁRQUICO SOBRE LOS 20 CENTROIDES -----------------------
# Usamos distancia Gower (daisy) sobre la matriz de centroides
# y linkage Single.

# Preparar centroides: mantener tipos correctos
centroides_mat <- centroides %>% select(-cluster_kproto)
centroides_mat[vars_cat] <- lapply(centroides_mat[vars_cat], as.factor)

# Distancia Gower entre los 20 centroides
dist_gower <- daisy(centroides_mat, metric = "gower")

# Clustering jerárquico con Single linkage
hc_model <- hclust(dist_gower, method = "ward.D2")

# --- 7. VISUALIZACIÓN DEL DENDROGRAMA ----------------------------------------
plot(
  hc_model,
  main   = "Dendrograma jerárquico sobre 20 centroides (ward.D2 linkage, Gower)",
  xlab   = "Cluster K-Prototypes",
  ylab   = "Distancia Gower",
  labels = paste0("C", centroides$cluster_kproto),
  hang   = -1
)

# --- 8. CORTE DEL DENDROGRAMA ------------------------------------------------
# Elige el número de grupos finales según el dendrograma.
# Ejemplo: 5 grupos finales
N_FINAL <- 4

grupos_finales <- cutree(hc_model, k = N_FINAL)
centroides$cluster_jerarquico <- grupos_finales

cat("\nAsignación jerárquica de los 20 clusters:\n")
print(centroides[, c("cluster_kproto", "cluster_jerarquico")])

# Propagamos el cluster jerárquico final a cada observación
df_raw$cluster_final <- grupos_finales[df_raw$cluster_kproto]
df$cluster <- grupos_finales[df_raw$cluster_kproto]

cat("\nDistribución final (", N_FINAL, "grupos):\n")
print(table(df$cluster))

centroides_finales <- df %>%
  group_by(cluster) %>%
  summarise(
    across(all_of(vars_num), \(x) mean(x, na.rm = TRUE)),
    across(all_of(vars_cat), moda),
    .groups = "drop"
  )

cat("\nCentroides FINALES calculados (", nrow(centroides_finales), "filas ×",
    ncol(centroides_finales) - 1, "variables)\n")

# --- 10. EXPORTAR RESULTADOS --------------------------------------------------

# 1. Guardar el dataframe limpio (df) con el cluster final para profiling estadístico
write.csv(df, "df_clustering_limpio.csv", row.names = FALSE)

