# ==============================================================================
# PREPROCESSING: Detecció d'Outliers (Multivariant + Desglòs Univariant)
# Date: Febrer 2026
# Description: Identifica outliers mitjançant 4 mètodes multivariants. 
# Per a cada candidat, identifica quina variable el fa atípic i la seva gravetat.
# ==============================================================================
options(warn = -1)
options(scipen = 999) # Prevenir notació científica en els resultats

list.of.packages = c("solitude", "Rlof", "stats", "dplyr", "MASS")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if (length(new.packages) > 0) {
  install.packages(new.packages, repos = "http://cran.us.r-project.org")
}
lapply(list.of.packages, require, character.only = TRUE)

# 1. Carreguem les bases de dades ==============================================
dades <- read.csv("listings_preprocesado.csv", sep = ";", dec = ",")

# Seleccionem variables numériques (descartant IDs per al model)
tipus <- sapply(dades, class)
varNum <- names(tipus)[which(tipus %in% c("integer", "numeric"))]
varNum_model <- varNum[!varNum %in% c("id", "host_id", "id_listings")]

df_num <- dades[, varNum_model]

# Casos complerts per als models multivariants
df_comp <- na.omit(df_num)
filas_orig <- as.integer(rownames(df_comp))

# Evitem columnes constants i alta colinealitat per Mahalanobis
variancies <- apply(df_comp, 2, var)
df_comp <- df_comp[, variancies > 1e-6]

cor_mat <- cor(df_comp)
cor_mat[lower.tri(cor_mat, diag = TRUE)] <- 0
cols_a_eliminar <- colnames(df_comp)[apply(abs(cor_mat) > 0.95, 2, any)]
if (length(cols_a_eliminar) > 0) {
  df_comp <- df_comp[, !colnames(df_comp) %in% cols_a_eliminar]
}

# ==============================================================================
# MÈTODES MULTIVARIANTS (Votació)
# ==============================================================================

# 1. Mahalanobis
cov_mat <- cov(df_comp)
inv_cov <- MASS::ginv(cov_mat)
df_centered <- sweep(as.matrix(df_comp), 2, colMeans(df_comp))
mdist <- rowSums((df_centered %*% inv_cov) * df_centered)
cutoff_md <- qchisq(p = 0.99, df = ncol(df_comp))
out_maha <- as.integer(mdist > cutoff_md)

# 2. LOF
lof_scores <- Rlof::lof(df_comp, k = 5)
out_lof <- as.integer(lof_scores > 1.5)

# 3. Isolation Forest
isoforest <- isolationForest$new(
  sample_size = as.integer(nrow(df_comp) / 2),
  num_trees   = 500,
  replace     = TRUE,
  seed        = 123
)
isoforest$fit(df_comp)
pred_iso <- isoforest$predict(df_comp)
cutoff_iso <- quantile(pred_iso$average_depth, 0.01)
out_iso <- as.integer(pred_iso$average_depth <= cutoff_iso)

# 4. PCA Error
pca_mod <- prcomp(df_comp, scale. = TRUE)
n_comp <- min(3, ncol(df_comp))
X_scaled <- scale(df_comp)
X_reconstr <- pca_mod$x[, 1:n_comp] %*% t(pca_mod$rotation[, 1:n_comp])
error_pca <- rowMeans((X_scaled - X_reconstr)^2)
cutoff_pca <- quantile(error_pca, 0.99)
out_pca <- as.integer(error_pca > cutoff_pca)

# Suma de vots
vots <- out_maha + out_lof + out_iso + out_pca
candidats_idx <- which(vots >= 2)

# ==============================================================================
# RESULTATS DETALLATS (Votació + Desglòs Univariant)
# ==============================================================================
# Creem primer el dataframe de vots multivariants
# Forcem el format de ID per evitar notació científica (important per a IDs molt llargs)
taula_vots <- data.frame(
  ID = format(dades[filas_orig, "id"], scientific = FALSE, trim = TRUE),
  Mahalanobis = as.integer(out_maha),
  LOF = as.integer(out_lof),
  IsoForest = as.integer(out_iso),
  PCA = as.integer(out_pca),
  Total_Vots = as.integer(vots),
  stringsAsFactors = FALSE
)

outliers_final_list <- data.frame()

for (idx in candidats_idx) {
  row_data <- df_comp[idx, ]
  vots_id <- taula_vots[idx, ]
  
  found_any_var <- FALSE
  for (col in colnames(df_comp)) {
    val <- row_data[[col]]
    col_values <- df_comp[[col]]
    
    q <- quantile(col_values, probs = c(0.25, 0.75), na.rm = TRUE)
    iqr_val <- q[2] - q[1]
    
    # Límits
    m_inf <- q[1] - 1.5 * iqr_val
    m_sup <- q[2] + 1.5 * iqr_val
    e_inf <- q[1] - 3 * iqr_val
    e_sup <- q[2] + 3 * iqr_val
    
    severity <- NA
    if (val < e_inf | val > e_sup) {
      severity <- "Extremo"
    } else if (val < m_inf | val > m_sup) {
      severity <- "Moderado"
    }
    
    if (!is.na(severity)) {
      found_any_var <- TRUE
      # Combinem la info de vots amb la variable i severitat
      new_row <- cbind(vots_id, Variable = col, Severidad = severity)
      outliers_final_list <- rbind(outliers_final_list, new_row)
    }
  }
  
  # Si per algun motiu és outlier multivariant però no trobem cap variable univariant
  if (!found_any_var) {
    new_row <- cbind(vots_id, Variable = "Multivariante pura", Severidad = "N/A")
    outliers_final_list <- rbind(outliers_final_list, new_row)
  }
}

# ==============================================================================
# GUARDAR RESULTATS
# ==============================================================================
# Guardem amb quote=TRUE per assegurar que el ID es tracti com a cadena a tot arreu
write.csv(outliers_final_list, "outliers_final_report.csv", row.names = FALSE, quote = TRUE)

cat("Anàlisi finalitzada correctament.\n")
cat("Instàncies atípiques (vots >= 2):", length(unique(outliers_final_list$ID)), "\n")
cat("Resultats detallats guardats a: outliers_final_report.csv\n")
