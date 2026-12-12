# ==============================================================================
#              PREPROCESSING: Imputació de Missings - Airbnb Vienna
# ==============================================================================

# 0. PAQUETES ==================================================================
list.of.packages <- c("ggplot2", "dplyr", "tidyr", "naniar", "visdat",
                      "Hmisc", "mice", "VIM", "missForest",
                      "DMwR2", "cluster", "StatMatch")

new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if (length(new.packages) > 0) install.packages(new.packages)
lapply(list.of.packages, require, character.only = TRUE)
rm(list.of.packages, new.packages); gc()

GLOBAL_SEED <- 42


# 1. CARGA DE DATOS ============================================================
dd <- read.csv("listings_preprocessed_out.csv", sep = ";", header = TRUE,
               stringsAsFactors = FALSE, dec = ",")

dd[, c("id", "host_id")] <- NULL

str(dd)
summary(dd)


# 2. DEFINICION DE TIPOS Y CONVERSION A FACTORES ===============================

cat_vars     <- c("host_response_time", "room_type", "property_type",
                  "neighbourhood", "amenities_tier")

bin_vars     <- c("host_is_superhost", "host_has_profile_pic",
                  "host_identity_verified", "has_availability",
                  "instant_bookable", "bathrooms_is_shared",
                  "host_verif_email", "host_verif_phone",
                  "host_verif_work_email", "host_response_rate")

ord_as_cat_vars <- c("bathrooms_qty", "beds", "bedrooms")

num_vars_miss <- c("price",
                   "review_scores_rating", "review_scores_accuracy",
                   "review_scores_cleanliness", "review_scores_checkin",
                   "review_scores_communication", "review_scores_location",
                   "review_scores_value", "reviews_per_month",
                   "host_acceptance_rate", "estimated_revenue_l365d",
                   "minimum_nights", "maximum_nights",
                   "maximum_maximum_nights", "host_listings_count")

int_vars <- c("minimum_nights", "maximum_nights",
              "maximum_maximum_nights", "host_listings_count")

# -- Conversion numerica
for (v in setdiff(num_vars_miss, int_vars)) {
  x <- dd[[v]]
  if (is.factor(x)) x <- as.character(x)
  x <- trimws(x)
  x[x %in% c("", "NA", "NaN", "null", "NULL")] <- NA
  dd[[v]] <- suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
}
for (v in int_vars) {
  x <- dd[[v]]
  if (is.factor(x)) x <- as.character(x)
  x <- trimws(x)
  x[x %in% c("", "NA", "NaN", "null", "NULL")] <- NA
  dd[[v]] <- suppressWarnings(as.integer(round(as.numeric(gsub(",", ".", x, fixed = TRUE)))))
}

# -- Conversion a factor
for (v in cat_vars) {
  x <- trimws(as.character(dd[[v]]))
  x[x %in% c("", "NA", "NaN")] <- NA
  dd[[v]] <- factor(x)
}
for (v in bin_vars) {
  x <- trimws(as.character(dd[[v]]))
  x[x %in% c("", "NA", "NaN")] <- NA
  xn <- suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
  dd[[v]] <- factor(ifelse(is.na(xn), NA, as.character(as.integer(xn))), levels = c("0","1"))
}
for (v in ord_as_cat_vars) {
  x <- trimws(as.character(dd[[v]]))
  x[x %in% c("", "NA", "NaN")] <- NA
  dd[[v]] <- factor(x)
}

str(dd[, c(cat_vars, bin_vars, ord_as_cat_vars, num_vars_miss)])


# 3. ANALISIS INICIAL DE MISSINGS ==============================================

# -- Por fila
mis_ind <- rowSums(is.na(dd))
m1      <- which(mis_ind > 0)
cat("Filas con algun missing:", length(m1), "\n")
table(mis_ind)

# -- Por columna
mis_col <- colSums(is.na(dd))
cat("\nMissings por columna (solo > 0):\n")
print(sort(mis_col[mis_col > 0], decreasing = TRUE))

# -- Little's MCAR test
dd_num_only <- dd[, num_vars_miss]
vars_mcar <- c("price", "reviews_per_month", "host_acceptance_rate",
               "estimated_revenue_l365d", "minimum_nights", "host_listings_count")
naniar::mcar_test(dd_num_only[, vars_mcar])

# -- Visualizacion
vis_dat(dd[, c(num_vars_miss, bin_vars, cat_vars, ord_as_cat_vars)])
vis_miss(dd[, c(num_vars_miss, bin_vars, cat_vars, ord_as_cat_vars)])

gg_miss_var(dd[, c(num_vars_miss, bin_vars, cat_vars, ord_as_cat_vars)]) +
  labs(title = "Missings por variable")

aggr(dd_num_only,
     col = c('navyblue', 'yellow'), numbers = TRUE, sortVars = TRUE,
     labels = names(dd_num_only), cex.axis = 0.6,
     gap = 3, ylab = c("Missing data", "Pattern"))

# -- Scatter con missings resaltados (ejemplos)
ggplot(dd, aes(x = price, y = review_scores_rating)) +
  geom_miss_point() +
  labs(title = "Missing pattern: price vs review_scores_rating")

ggplot(dd, aes(x = review_scores_rating, y = reviews_per_month)) +
  geom_miss_point() +
  labs(title = "Missing pattern: rating vs reviews_per_month")

# -- Estadisticos de missings
miss_var_summary(dd_num_only)
miss_case_table(dd_num_only)


# ==============================================================================
#                    METODOS DE IMPUTACION — VARIABLES NUMERICAS
# ==============================================================================

# Variables "clave" para los graficos de validacion
vars_plot <- c("price", "review_scores_rating", "reviews_per_month",
               "host_acceptance_rate")

# Helper: grafico de densidades original vs imputado (todas las vars_plot)
plot_densities <- function(original_df, imputed_df, method_name) {
  orig_long <- original_df[, vars_plot] %>%
    pivot_longer(everything(), names_to = "Variable", values_to = "Valor") %>%
    mutate(Version = "Original") %>%
    na.omit()

  imp_long <- imputed_df[, vars_plot] %>%
    pivot_longer(everything(), names_to = "Variable", values_to = "Valor") %>%
    mutate(Version = method_name)

  bind_rows(orig_long, imp_long) %>%
    ggplot(aes(x = Valor, fill = Version)) +
    geom_density(alpha = 0.3) +
    facet_wrap(~Variable, scales = "free") +
    labs(title = paste("Distribucion:", method_name, "vs Original"),
         x = "Valor", y = "Densidad") +
    theme_minimal() +
    scale_fill_manual(values = c("black", "red"))
}


# 4. METODO 1 — MEDIA GLOBAL ===================================================
cat("\n--- Metodo 1: Media Global ---\n")

dd_imp_mean <- dd_num_only
for (v in num_vars_miss) {
  dd_imp_mean[[v]][is.na(dd_imp_mean[[v]])] <- mean(dd_imp_mean[[v]], na.rm = TRUE)
}


# 5. METODO 2 — MEDIA LOCAL (por bedrooms) ====================================
cat("\n--- Metodo 2: Media Local por por bedrooms ---\n")

dd_local  <- dd[, c(num_vars_miss, "bedrooms")]
means_grp <- aggregate(dd_local[, num_vars_miss],
                       by = list(dd_local$bedrooms),
                       FUN = mean, na.rm = TRUE)

dd_imp_local <- dd_local
for (v in num_vars_miss) {
  for (g in means_grp[, "Group.1"]) {
    idx <- is.na(dd_imp_local[[v]]) & dd_imp_local$bedrooms == g
    dd_imp_local[[v]][idx] <- means_grp[means_grp[, "Group.1"] == g, v]
  }
  still_na <- is.na(dd_imp_local[[v]])
  if (any(still_na)) dd_imp_local[[v]][still_na] <- mean(dd_num_only[[v]], na.rm = TRUE)
}


# 6. METODO 3 — KNN ============================================================
cat("\n--- Metodo 3: KNN (k=5) ---\n")

# KNN es lento con datasets grandes — usamos muestra de 5000
set.seed(GLOBAL_SEED)
n_knn          <- min(5000, nrow(dd_num_only))
idx_knn        <- sample(nrow(dd_num_only), n_knn)
dd_knn_muestra <- VIM::kNN(dd_num_only[idx_knn, ], k = 5, imp_var = FALSE)


# 7. METODO 4 — MiMMi ==========================================================
cat("\n--- Metodo 4: MiMMi ---\n")

# Funciones MiMMi (tal cual el profe)
uncompleteVar <- function(vector) { any(is.na(vector)) }

Mode <- function(x) {
  x <- as.factor(x)
  levels(x)[which.max(table(x))]
}

MiMMi <- function(data, priork = -1) {
  colsMiss   <- which(sapply(data, uncompleteVar))
  if (length(colsMiss) == 0) { print("No missing values found"); return(data) }
  K          <- ncol(data)
  colsNoMiss <- setdiff(1:K, as.vector(colsMiss))

  dissimMatrix <- daisy(data[, colsNoMiss], metric = "gower", stand = TRUE)
  distMatrix   <- dissimMatrix^2
  hcdata       <- hclust(distMatrix, method = "ward.D2")
  plot(hcdata, main = "MiMMi Dendrogram", labels = FALSE, hang = -1)

  if (priork == -1) {
    print("WARNING: mira el dendrograma y elige k")
    nk <- as.integer(readline("k: "))
  } else { nk <- priork }

  partition <- cutree(hcdata, nk)

  CompleteData             <- data
  CompleteData[, K + 1]   <- partition
  names(CompleteData)[K + 1] <- "ClassAux"

  setOfClasses    <- as.numeric(levels(as.factor(partition)))
  imputationTable <- data.frame(row.names = setOfClasses)
  p <- 1

  for (k in colsMiss) {
    rowsWithFull    <- !is.na(CompleteData[, k])
    if (is.numeric(CompleteData[, k])) {
      imputingValues <- aggregate(CompleteData[rowsWithFull, k],
                                  by = list(partition[rowsWithFull]), FUN = mean)
    } else {
      imputingValues <- aggregate(CompleteData[rowsWithFull, k],
                                  by = list(partition[rowsWithFull]), FUN = Mode)
    }
    for (c in setOfClasses) {
      CompleteData[is.na(CompleteData[, k]) & partition == c, k] <- imputingValues[c, 2]
    }
    imputationTable[, p]      <- imputingValues[, 2]
    names(imputationTable)[p] <- names(data)[k]
    p <- p + 1
  }

  rownames(imputationTable) <- paste0("c", 1:nk)
  out <- new.env()
  out$imputedData <- CompleteData
  out$imputation  <- imputationTable
  return(out)
}

# Usamos muestra de 5000 para MiMMi (es lento con todo el dataset)
cols_completas <- c("accommodates", "latitude", "longitude",
                    "number_of_reviews", "availability_365",
                    "calculated_host_listings_count")

set.seed(GLOBAL_SEED)
idx_sample       <- sample(nrow(dd), 5000)
dd_mimmi_in      <- dd[idx_sample, c(cols_completas, num_vars_miss)]
mimmi_result     <- MiMMi(dd_mimmi_in, priork = 5)

print(mimmi_result$imputation)
dd_imp_mimmi_sample <- mimmi_result$imputedData[, num_vars_miss]


# 8. METODO 5 — MICE ===========================================================
cat("\n--- Metodo 5: MICE (PMM) ---\n")

# Las review_scores_* son colineales → las imputamos separadas para evitar matriz singular
vars_reviews <- c("review_scores_rating", "review_scores_accuracy",
                  "review_scores_cleanliness", "review_scores_checkin",
                  "review_scores_communication", "review_scores_location",
                  "review_scores_value")
vars_resto <- setdiff(num_vars_miss, vars_reviews)

# MICE simple que suele evitar singularidad: pocos predictores + ridge
make_pred_simple <- function(df_num, max_pred = 2) {
  pred <- mice::quickpred(df_num, mincor = 0.3, minpuc = 0.6, include = names(df_num))
  diag(pred) <- 0

  for (target in rownames(pred)) {
    cand <- setdiff(colnames(pred)[pred[target, ] == 1], target)
    if (length(cand) > max_pred) {
      cors <- sapply(cand, function(v) suppressWarnings(abs(cor(df_num[[v]], df_num[[target]], use = "pairwise.complete.obs"))))
      cors[is.na(cors)] <- -Inf
      keep <- names(sort(cors, decreasing = TRUE))[1:max_pred]
      pred[target, ] <- 0
      pred[target, keep] <- 1
    }
  }

  pred
}

set.seed(GLOBAL_SEED)
pred_reviews <- make_pred_simple(dd_num_only[, vars_reviews], max_pred = 2)
pred_resto   <- make_pred_simple(dd_num_only[, vars_resto],   max_pred = 2)

imp_reviews <- mice(dd_num_only[, vars_reviews], m = 5, maxit = 20,
                    predictorMatrix = pred_reviews,
                    ridge = 1e-02,
                    seed = GLOBAL_SEED, printFlag = FALSE)

imp_resto <- mice(dd_num_only[, vars_resto], m = 5, maxit = 20,
                  predictorMatrix = pred_resto,
                  ridge = 1e-02,
                  seed = GLOBAL_SEED, printFlag = FALSE)

if (!is.null(imp_reviews$loggedEvents) && nrow(imp_reviews$loggedEvents) > 0) {
  cat("\nMICE loggedEvents (reviews):\n")
  print(imp_reviews$loggedEvents)
}
if (!is.null(imp_resto$loggedEvents) && nrow(imp_resto$loggedEvents) > 0) {
  cat("\nMICE loggedEvents (resto):\n")
  print(imp_resto$loggedEvents)
}

dd_imp_mice <- cbind(
  mice::complete(imp_reviews, action = 1),
  mice::complete(imp_resto,   action = 1)
)[, num_vars_miss]


# 9. METODO 6 — missForest =====================================================
cat("\n--- Metodo 6: missForest ---\n")

set.seed(GLOBAL_SEED)
mf_result <- missForest(dd_num_only, variablewise = TRUE, verbose = TRUE)
dd_imp_mf <- mf_result$ximp

cat("OOB error por variable:\n")
print(mf_result$OOBerror)


# 10. GRAFICO COMPARATIVO — TODOS LOS METODOS SUPERPUESTOS ====================
cat("\n--- Grafico comparativo: todos los metodos por variable ---\n")

for (v in num_vars_miss) {
  knn_full <- rep(NA_real_, nrow(dd))
  knn_full[idx_knn] <- dd_knn_muestra[[v]]

  mimmi_full        <- rep(NA_real_, nrow(dd))
  mimmi_full[idx_sample] <- dd_imp_mimmi_sample[[v]]

  df_compare <- data.frame(
    Valor  = c(na.omit(dd_num_only[[v]]),
               dd_imp_mean[[v]],
               dd_imp_local[[v]],
               na.omit(knn_full),
               dd_imp_mice[[v]],
               dd_imp_mf[[v]],
               na.omit(mimmi_full)),
    Metodo = c(rep("0_Original",   sum(!is.na(dd_num_only[[v]]))),
               rep("1_MediaGlobal", nrow(dd_imp_mean)),
               rep("2_MediaLocal",  nrow(dd_imp_local)),
               rep("3_KNN",         sum(!is.na(knn_full))),
               rep("4_MICE",        nrow(dd_imp_mice)),
               rep("5_missForest",  nrow(dd_imp_mf)),
               rep("6_MiMMi",       sum(!is.na(mimmi_full))))
  )
  df_compare <- na.omit(df_compare)
  cap_val    <- quantile(df_compare$Valor, 0.99, na.rm = TRUE)
  df_compare <- df_compare[df_compare$Valor <= cap_val, ]

  p <- ggplot() +
    geom_density(data = df_compare[df_compare$Metodo != "0_Original", ],
                 aes(x = Valor, colour = Metodo), linewidth = 0.7) +
    geom_density(data = df_compare[df_compare$Metodo == "0_Original", ],
                 aes(x = Valor), colour = "black", linewidth = 1.8) +
    scale_colour_manual(values = c(
      "1_MediaGlobal" = "red",
      "2_MediaLocal"  = "blue",
      "3_KNN"         = "green3",
      "4_MICE"        = "orange",
      "5_missForest"  = "purple",
      "6_MiMMi"       = "cyan3")) +
    labs(title    = paste("Todos los metodos —", v),
         subtitle = "Negro grueso = distribución original (na.omit)",
         x = v, y = "Density") +
    theme_minimal()

  print(p)
}

# Resumen comparativo numerico (sin graficos intermedios)
safe_ks <- function(x, y) {
  x <- x[!is.na(x)]
  y <- y[!is.na(y)]
  if (length(x) < 5 || length(y) < 5) return(NA_real_)
  out <- try(suppressWarnings(ks.test(x, y)), silent = TRUE)
  if (inherits(out, "try-error")) return(NA_real_)
  as.numeric(out$statistic)
}

numeric_method_summary <- data.frame()
for (v in num_vars_miss) {
  rows <- list(
    data.frame(Variable = v, Method = "MediaGlobal",
               KS_vs_Original = safe_ks(dd_num_only[[v]], dd_imp_mean[[v]])),
    data.frame(Variable = v, Method = "MediaLocal",
               KS_vs_Original = safe_ks(dd_num_only[[v]], dd_imp_local[[v]])),
    data.frame(Variable = v, Method = "KNN",
               KS_vs_Original = safe_ks(dd_num_only[[v]][idx_knn], dd_knn_muestra[[v]])),
    data.frame(Variable = v, Method = "MICE",
               KS_vs_Original = safe_ks(dd_num_only[[v]], dd_imp_mice[[v]])),
    data.frame(Variable = v, Method = "missForest",
               KS_vs_Original = safe_ks(dd_num_only[[v]], dd_imp_mf[[v]])),
    data.frame(Variable = v, Method = "MiMMi",
               KS_vs_Original = safe_ks(dd_num_only[[v]][idx_sample], dd_imp_mimmi_sample[[v]]))
  )
  numeric_method_summary <- rbind(numeric_method_summary, do.call(rbind, rows))
}

numeric_best_methods <- numeric_method_summary %>%
  dplyr::group_by(Variable) %>%
  dplyr::slice_min(order_by = KS_vs_Original, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup()

cat("\n--- Resumen numericas (KS menor = mejor) ---\n")
print(numeric_method_summary)
cat("\n--- Mejor metodo por variable numerica ---\n")
print(numeric_best_methods)


# ==============================================================================
#              TABLA DE FRECUENCIAS — VARIABLES CATEGORICAS
# ==============================================================================
cat("\n--- Tabla de frecuencias: variables categoricas con missings ---\n")

vars_cat_miss <- c("host_response_time", "host_is_superhost",
                   "host_response_rate",  "host_has_profile_pic",
                   "host_identity_verified", "has_availability",
                   ord_as_cat_vars)

for (v in vars_cat_miss) {
  cat("\n========== Variable:", v, "==========\n")
  vec      <- as.character(dd[[v]])
  vec[vec == "NA"] <- NA
  all_cats <- sort(unique(vec[!is.na(vec)]))
  cat("Categorias:", all_cats, "\n")
  cat("N missings:", sum(is.na(vec)), "\n")
  freq <- round(prop.table(table(factor(vec, levels = all_cats), useNA = "no")) * 100, 2)
  cat("Frecuencias (%):\n")
  print(freq)
}


# ==============================================================================
#            IMPUTACION FINAL — METODO FIJO POR VARIABLE
#            (cambia el metodo aqui cuando decidas cual usar con los graficos)
# ==============================================================================
cat("\n--- Imputacion final ---\n")

dd_final <- dd

# --- NUMERICAS: MICE en dos grupos (evita singularidad por colinealidad) ------
set.seed(GLOBAL_SEED)
pred_reviews_final <- make_pred_simple(dd_num_only[, vars_reviews], max_pred = 2)
pred_resto_final   <- make_pred_simple(dd_num_only[, vars_resto],   max_pred = 2)

imp_rev_final <- mice(dd_num_only[, vars_reviews], m = 5, maxit = 20,
                      predictorMatrix = pred_reviews_final,
                      ridge = 1e-02,
                      seed = GLOBAL_SEED, printFlag = FALSE)
imp_resto_final <- mice(dd_num_only[, vars_resto], m = 5, maxit = 20,
                        predictorMatrix = pred_resto_final,
                        ridge = 1e-02,
                        seed = GLOBAL_SEED, printFlag = FALSE)
dd_imp_num_final <- cbind(
  mice::complete(imp_rev_final,   action = 1),
  mice::complete(imp_resto_final, action = 1)
)

for (v in num_vars_miss) {
  na_idx <- is.na(dd_final[[v]])
  dd_final[[v]][na_idx] <- dd_imp_num_final[[v]][na_idx]
}
for (v in int_vars) {
  dd_final[[v]] <- as.integer(round(dd_final[[v]]))
}

# --- CATEGORICAS: MICE para todas (cambia aqui variable a variable) -----------
# --- CATEGORICAS: metodo fijo por variable ------------------------------------

# Helper moda global
impute_mode_global <- function(dd_orig, v) {
  vec <- as.character(dd_orig[[v]])
  vec[vec == "NA"] <- NA
  all_cats <- sort(unique(vec[!is.na(vec)]))
  moda <- names(which.max(table(vec, useNA = "no")))
  vec[is.na(vec)] <- moda
  factor(vec, levels = unique(c(all_cats, moda)))
}

# Helper missForest para una variable categorica
impute_missforest_cat <- function(dd_orig, v) {
  vec <- as.character(dd_orig[[v]])
  vec[vec == "NA"] <- NA
  all_cats <- sort(unique(vec[!is.na(vec)]))

  dd_tmp <- dd_orig[, c(v, "accommodates", "number_of_reviews",
                         "availability_365", "price", "review_scores_rating")]
  dd_tmp[[v]] <- factor(vec, levels = all_cats)
  dd_tmp$price <- as.numeric(as.character(dd_tmp$price))
  dd_tmp$review_scores_rating <- as.numeric(as.character(dd_tmp$review_scores_rating))

  set.seed(GLOBAL_SEED)
  mf_cat <- missForest(dd_tmp, variablewise = TRUE, verbose = FALSE)
  factor(as.character(mf_cat$ximp[[v]]), levels = all_cats)
}

# Helper mice categorica
impute_mice_cat <- function(dd_orig, v) {
  vec      <- as.character(dd_orig[[v]]); vec[vec == "NA"] <- NA
  all_cats <- sort(unique(vec[!is.na(vec)]))
  n_levels <- length(all_cats)
  dd_tmp   <- dd_orig[, c(v, "accommodates", "number_of_reviews",
                           "availability_365", "price", "review_scores_rating")]
  dd_tmp[[v]]    <- factor(vec, levels = all_cats)
  dd_tmp$price   <- as.numeric(as.character(dd_tmp$price))
  dd_tmp$review_scores_rating <- as.numeric(as.character(dd_tmp$review_scores_rating))
  metodo   <- ifelse(n_levels == 2, "logreg", "polyreg")
  set.seed(GLOBAL_SEED)
  res <- mice(dd_tmp, m = 1, maxit = 10,
              method = c(metodo, "pmm", "pmm", "pmm", "pmm", "pmm"),
              printFlag = FALSE)
  factor(as.character(mice::complete(res, 1)[[v]]), levels = all_cats)
}

# --- DIAGNOSTICO PREVIO CATEGORICAS: comparar metodos antes de imputar --------
cat("\n--- Diagnostico previo categoricas: proporciones por metodo ---\n")

impute_cat_by_method <- function(dd_in, v, method_name) {
  if (method_name == "Moda_Global") return(impute_mode_global(dd_in, v))
  if (method_name == "MICE") return(impute_mice_cat(dd_in, v))
  if (method_name == "missForest") return(impute_missforest_cat(dd_in, v))
  stop("Metodo no soportado: ", method_name)
}

build_cat_prop_table <- function(dd_in, v, method_name) {
  x0 <- as.character(dd_in[[v]])
  x0[x0 == "NA"] <- NA

  x1 <- as.character(impute_cat_by_method(dd_in, v, method_name))
  levs <- sort(unique(c(x0[!is.na(x0)], x1[!is.na(x1)])))

  p_before <- prop.table(table(factor(x0, levels = levs), useNA = "no"))
  p_after  <- prop.table(table(factor(x1, levels = levs), useNA = "no"))

  out <- data.frame(
    Variable = v,
    Method = method_name,
    Categoria = levs,
    Prop_Antes = as.numeric(p_before),
    Prop_Despues = as.numeric(p_after),
    Delta_pp = 100 * (as.numeric(p_after) - as.numeric(p_before))
  )

  tv <- 0.5 * sum(abs(out$Prop_Despues - out$Prop_Antes), na.rm = TRUE)
  score <- data.frame(
    Variable = v,
    Method = method_name,
    TV_Distance = tv,
    AvgAbsDelta_pp = mean(abs(out$Delta_pp), na.rm = TRUE),
    MaxAbsDelta_pp = max(abs(out$Delta_pp), na.rm = TRUE)
  )

  list(table = out, score = score)
}

cat_prop_tables <- data.frame()
cat_method_scores <- data.frame()

for (v in vars_cat_miss) {
  cat("\n========== Diagnostico variable:", v, "==========\n")
  for (m in c("Moda_Global", "MICE", "missForest")) {
    eval_m <- try(build_cat_prop_table(dd, v, m), silent = TRUE)
    if (inherits(eval_m, "try-error")) {
      cat("Metodo", m, "-> ERROR\n")
      next
    }
    cat("\nMetodo:", m, "\n")
    print(eval_m$table)
    cat_prop_tables <- rbind(cat_prop_tables, eval_m$table)
    cat_method_scores <- rbind(cat_method_scores, eval_m$score)
  }
}

cat_best_methods <- cat_method_scores %>%
  dplyr::group_by(Variable) %>%
  dplyr::slice_min(order_by = TV_Distance, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup()

cat("\n--- Resumen metodos categoricos (menor TV_Distance = mejor) ---\n")
print(cat_method_scores)
cat("\n--- Recomendacion de metodo por variable categorica ---\n")
print(cat_best_methods)


# Imputacion por variable (decision final)
dd_final[["host_response_time"]]     <- impute_mode_global(dd, "host_response_time")
dd_final[["host_is_superhost"]]      <- impute_missforest_cat(dd, "host_is_superhost")
dd_final[["host_response_rate"]]     <- impute_mice_cat(dd, "host_response_rate")
dd_final[["host_has_profile_pic"]]   <- impute_mode_global(dd, "host_has_profile_pic")
dd_final[["host_identity_verified"]] <- impute_mode_global(dd, "host_identity_verified")
dd_final[["has_availability"]]       <- impute_mode_global(dd, "has_availability")
dd_final[["bathrooms_qty"]]          <- impute_missforest_cat(dd, "bathrooms_qty")
dd_final[["beds"]]                   <- impute_mice_cat(dd, "beds")
dd_final[["bedrooms"]]               <- impute_mice_cat(dd, "bedrooms")


# --- VERIFICACION FINAL -------------------------------------------------------
all_target <- c(num_vars_miss, vars_cat_miss)
remaining  <- colSums(is.na(dd_final[, all_target[all_target %in% names(dd_final)]]))
cat("\nMissings restantes en dd_final:\n")
print(remaining[remaining > 0])

cat("\n=== RESUMEN FINAL COMPARATIVO (NUMERICAS + CATEGORICAS) ===\n")
cat("\n[Mejor metodo por variable numerica]\n")
print(numeric_best_methods)
cat("\n[Mejor metodo sugerido por variable categorica (TV Distance)]\n")
print(cat_best_methods)

cat("\n=== Imputacion completa. dd_final listo. ===\n")

# --- GUARDAR ------------------------------------------------------------------
write.csv(dd_final, "listings_imputed_final.csv", row.names = FALSE)
cat("Guardado: listings_imputed_final.csv\n")
