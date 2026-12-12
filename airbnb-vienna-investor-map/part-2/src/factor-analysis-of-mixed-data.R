################################################################################
###   PART III - ANÀLISI FACTORIAL DE DADES MIXTES (FAMD)                    ###
###   Dataset: listings_imputed_final.csv (Airbnb Viena)                      ###
################################################################################

library(FactoMineR)
library(factoextra)
library(ggplot2)
library(ggrepel)
library(dplyr)
library(cluster)
library(grid)

set.seed(123)


# Càrrega de dades
df <- read.csv("listings_imputed_final.csv",
               sep = ";",
               header = TRUE,
               stringsAsFactors = FALSE,
               fileEncoding = "latin1")

cat("Dimensions del dataset original:", dim(df), "\n\n")


################################################################################
### 0) SELECCIÓ DE VARIABLES ACTIVES                                          ###
################################################################################

# Numèriques: tractades com a PCA. Categòriques: tractades com a MCA.
# Es descarten variables redundants, colineals o amb un sol nivell.

vars_num <- c(
  "price", "accommodates", "bedrooms", "bathrooms_qty",
  "review_scores_rating", "review_scores_cleanliness",
  "review_scores_location", "review_scores_value",
  "number_of_reviews", "reviews_per_month", "dist_centro_km",
  "estimated_revenue_l365d", "estimated_occupancy_l365d",
  "host_antiguedad_dias"
)

vars_cat <- c(
  "room_type", "host_is_superhost", "instant_bookable",
  "bathrooms_is_shared", "amenities_tier", "genero"
)

cat("Variables numèriques actives:", length(vars_num), "\n")
print(vars_num)
cat("\nVariables categòriques actives:", length(vars_cat), "\n")
print(vars_cat)


# Construcció del data.frame actiu
data_famd <- data.frame(row.names = seq_len(nrow(df)))

data_famd$price                     <- as.numeric(df$price)
data_famd$accommodates              <- as.numeric(df$accommodates)
data_famd$bedrooms                  <- as.numeric(df$bedrooms)
data_famd$bathrooms_qty             <- as.numeric(df$bathrooms_qty)
data_famd$review_scores_rating      <- as.numeric(df$review_scores_rating)
data_famd$review_scores_cleanliness <- as.numeric(df$review_scores_cleanliness)
data_famd$review_scores_location    <- as.numeric(df$review_scores_location)
data_famd$review_scores_value       <- as.numeric(df$review_scores_value)
data_famd$number_of_reviews         <- as.numeric(df$number_of_reviews)
data_famd$reviews_per_month         <- as.numeric(df$reviews_per_month)
data_famd$dist_centro_km            <- as.numeric(df$dist_centro_km)
data_famd$estimated_revenue_l365d   <- as.numeric(df$estimated_revenue_l365d)
data_famd$estimated_occupancy_l365d <- as.numeric(df$estimated_occupancy_l365d)
data_famd$host_antiguedad_dias      <- as.numeric(df$host_antiguedad_dias)

data_famd$room_type        <- factor(df$room_type)
data_famd$superhost        <- factor(df$host_is_superhost,
                                     labels = c("SH_no", "SH_yes"))
data_famd$instant_bookable <- factor(df$instant_bookable,
                                     labels = c("IB_no", "IB_yes"))
data_famd$shared_bathroom  <- factor(df$bathrooms_is_shared,
                                     labels = c("bath_priv", "bath_shared"))
data_famd$amenities_tier   <- factor(df$amenities_tier,
                                     levels = c(1, 2, 3, 4),
                                     labels = c("T1_low", "T2_mid",
                                                "T3_high", "T4_top"))
data_famd$genero           <- factor(df$genero)

# Eliminar files amb NA
n_antes   <- nrow(data_famd)
data_famd <- na.omit(data_famd)
data_famd <- droplevels(data_famd)
n_despues <- nrow(data_famd)
cat("\nFiles eliminades per NA:", n_antes - n_despues,
    "| Files actives:", n_despues, "\n")

cat("\nEstructura del data.frame per al FAMD:\n")
str(data_famd)
cat("\nDistribució de les variables categòriques:\n")
for (v in names(data_famd)[sapply(data_famd, is.factor)]) {
  cat("\n ->", v, ":\n")
  print(table(data_famd[[v]]))
}


################################################################################
### 1) EXECUCIÓ DEL FAMD + RETENCIÓ DE DIMENSIONS                             ###
################################################################################

# Criteri principal: dimensions que acumulin >= 85% d'inèrcia.
# Criteri complementari: valor propi > 1 (Kaiser adaptat al FAMD).

# ncp = 20 per tenir marge a l'hora de decidir quantes dimensions retenir
res.famd <- FAMD(data_famd, ncp = 20, graph = FALSE)

eig.val <- as.data.frame(res.famd$eig)
colnames(eig.val) <- c("eigenvalue", "variance.percent", "cumulative.variance.percent")

cat("\n=== Valors propis i variància explicada ===\n")
print(round(eig.val, 4))

n_dim_85     <- which(eig.val$cumulative.variance.percent >= 85)[1]
n_dim_90     <- which(eig.val$cumulative.variance.percent >= 90)[1]
n_dim_kaiser <- sum(eig.val$eigenvalue > 1)

cat("\n=================================================================\n")
cat("  CRITERI DE RETENCIÓ DE DIMENSIONS\n")
cat("=================================================================\n")
cat(sprintf("  Dimensions per assolir el 85%% d'inèrcia : %d dims\n", n_dim_85))
cat(sprintf("  Dimensions per assolir el 90%% d'inèrcia : %d dims\n", n_dim_90))
cat(sprintf("  Dimensions amb valor propi > 1 (Kaiser)  : %d dims\n", n_dim_kaiser))
cat(sprintf("\n  -> Se seleccionen %d dimensions (llindar 85%% d'inèrcia)\n", n_dim_85))
cat(sprintf("     Inèrcia acumulada exacta: %.2f%%\n",
            eig.val$cumulative.variance.percent[n_dim_85]))
cat("=================================================================\n\n")

n_dim_retenidas <- n_dim_85

# Scree plot amb línia de tall
fviz_screeplot(res.famd, ncp=20, addlabels = TRUE, ylim = c(0, 40),
               ggtheme = theme_minimal()) +
  geom_vline(xintercept = n_dim_retenidas + 0.5,
             linetype = "dashed", color = "red", linewidth = 0.8) +
  annotate("text",
           x     = n_dim_retenidas + 0.7,
           y     = 35,
           label = paste0(n_dim_retenidas, " dims\n",
                          round(eig.val$cumulative.variance.percent[n_dim_retenidas], 1),
                          "% inèrcia"),
           color = "red", hjust = 0, size = 3.5) +
  labs(title    = paste0("Scree Plot FAMD | Tall en Dim", n_dim_retenidas,
                         " -> ",
                         round(eig.val$cumulative.variance.percent[n_dim_retenidas], 1),
                         "% d'inèrcia acumulada"),
       subtitle = "Criteri: mínimes dimensions amb >= 85% d'inercia (linia vermella)",
       x = "Dimensió", y = "% d'inèrcia explicada")

# Gràfic d'inèrcia acumulada
ggplot(data.frame(dim = seq_len(nrow(eig.val)),
                  cum = eig.val$cumulative.variance.percent),
       aes(x = dim, y = cum)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2) +
  geom_hline(yintercept = 85, linetype = "dashed", color = "orange",
             linewidth = 0.8) +
  geom_hline(yintercept = 90, linetype = "dashed", color = "red",
             linewidth = 0.8) +
  geom_vline(xintercept = n_dim_retenidas, linetype = "dotted",
             color = "grey40") +
  annotate("text", x = nrow(eig.val) * 0.7, y = 86,
           label = "85% d'inercia", color = "orange", size = 3.5) +
  annotate("text", x = nrow(eig.val) * 0.7, y = 91,
           label = "90% d'inercia", color = "red", size = 3.5) +
  scale_x_continuous(breaks = seq_len(nrow(eig.val))) +
  labs(title    = "Inercia acumulada per nombre de dimensions - FAMD",
       subtitle = paste0("Es retenen ", n_dim_retenidas, " dimensions (",
                         round(eig.val$cumulative.variance.percent[n_dim_retenidas], 1),
                         "% d'inercia)"),
       x = "Numero de dimensions", y = "% d'inercia acumulada") +
  theme_minimal()


################################################################################
### 2) ANÀLISI DE VARIABLES                                                   ###
################################################################################

# Mapa general de variables (quanti + quali)
fviz_famd_var(res.famd, repel = TRUE,
              col.var = "contrib",
              gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
              ggtheme = theme_minimal()) +
  labs(title    = "Variables FAMD (Dim1 vs Dim2)")

fviz_famd_var(res.famd, axes = c(1, 3), repel = TRUE,
              col.var = "contrib",
              gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
              ggtheme = theme_minimal()) +
  labs(title = "Variables FAMD (Dim1 vs Dim3)")


# Variables quantitatives
quanti.var <- get_famd_var(res.famd, "quanti.var")

cat("\n=== Coordenades de les variables quantitatives ===\n")
print(round(quanti.var$coord, 4))
cat("\n=== Cos2 de les variables quantitatives ===\n")
print(round(quanti.var$cos2, 4))
cat("\n=== Contribucions de les variables quantitatives ===\n")
print(round(quanti.var$contrib, 4))

fviz_famd_var(res.famd, "quanti.var", repel = TRUE,
              col.var = "contrib",
              gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
              ggtheme = theme_minimal()) +
  labs(title    = "Variables quantitatives - FAMD")

fviz_famd_var(res.famd, "quanti.var", repel = TRUE,
              col.var = "cos2",
              gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
              ggtheme = theme_minimal()) +
  labs(title    = "Variables quantitatives - FAMD")


# Variables qualitatives
quali.var <- get_famd_var(res.famd, "quali.var")

cat("\n=== Coordenades de les variables qualitatives ===\n")
print(round(quali.var$coord, 4))
cat("\n=== Cos2 de les variables qualitatives ===\n")
print(round(quali.var$cos2, 4))
cat("\n=== Contribucions de les variables qualitatives ===\n")
print(round(quali.var$contrib, 4))

fviz_famd_var(res.famd, "quali.var", repel = TRUE,
              col.var = "contrib",
              gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
              ggtheme = theme_minimal()) +
  labs(title    = "Categories - FAMD (Dim1 vs Dim2)")


# Contribucions de variables a cada dimensió
for (d in 1:min(n_dim_retenidas, 5)) {
  print(
    fviz_contrib(res.famd, choice = "var", axes = d, top = 15,
                 ggtheme = theme_minimal()) +
      labs(title = paste0("Contribució de variables a la Dimensió ", d))
  )
}


# Descripció automàtica de dimensions
res.desc <- dimdesc(res.famd, axes = 1:min(n_dim_retenidas, 5))

for (d in 1:min(n_dim_retenidas, 5)) {
  cat(paste0("\n===== Descripció Dim ", d, " =====\n"))
  print(res.desc[[d]])
}


################################################################################
### 3) ANÀLISI D'INDIVIDUS + DETECCIÓ D'OUTLIERS                              ###
################################################################################

# Extracció de resultats per a individus
ind <- get_famd_ind(res.famd)

cat("\n=== Coordenades dels individus (primeres 6 files) ===\n")
print(round(head(ind$coord), 4))


# Mapa d'individus acolorit per cos2
fviz_famd_ind(res.famd, col.ind = "cos2",
              gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
              label = "none", repel = FALSE,
              ggtheme = theme_minimal()) +
  labs(title    = "Individus FAMD (Dim1 vs Dim2)")

fviz_famd_ind(res.famd, axes = c(1, 3), col.ind = "cos2",
              gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
              label = "none", repel = FALSE,
              ggtheme = theme_minimal()) +
  labs(title = "Individus FAMD (Dim1 vs Dim3)")


# Individus acolorits per variables categòriques
fviz_famd_ind(res.famd, habillage = "room_type",
              addEllipses = TRUE, ellipse.type = "confidence",
              label = "none",
              palette = c("#00AFBB", "#E7B800", "#FC4E07", "#8B008B"),
              ggtheme = theme_minimal()) +
  labs(title = "Individus per room_type - FAMD")

fviz_famd_ind(res.famd, habillage = "superhost",
              addEllipses = TRUE, ellipse.type = "confidence",
              label = "none",
              palette = c("#FC4E07", "#00AFBB"),
              ggtheme = theme_minimal()) +
  labs(title = "Individus per superhost - FAMD")

fviz_famd_ind(res.famd, habillage = "amenities_tier",
              addEllipses = TRUE, ellipse.type = "confidence",
              label = "none",
              palette = c("#D55E00", "#E69F00", "#56B4E9", "#009E73"),
              ggtheme = theme_minimal()) +
  labs(title = "Individus per amenities_tier - FAMD")

fviz_famd_ind(res.famd, habillage = "genero",
              addEllipses = TRUE, ellipse.type = "confidence",
              label = "none",
              ggtheme = theme_minimal()) +
  labs(title = "Individus per gènere - FAMD")

fviz_ellipses(res.famd, c("room_type", "superhost"),
              geom = "point",
              ggtheme = theme_minimal()) +
  labs(title = "Elipses de confiança - room_type i superhost")


# Detecció d'outliers: distància a l'origen en Dim1-Dim2 > mitjana + 3*sd
coord_ind <- as.data.frame(ind$coord[, 1:2])
colnames(coord_ind) <- c("Dim1", "Dim2")
coord_ind$dist_origen <- sqrt(coord_ind$Dim1^2 + coord_ind$Dim2^2)

umbral_outlier <- mean(coord_ind$dist_origen) + 3 * sd(coord_ind$dist_origen)
outliers_idx   <- which(coord_ind$dist_origen > umbral_outlier)

cat("\n=== OUTLIERS MULTIVARIANTS (distància a l'origen > mitjana + 3sd) ===\n")
cat("Llindar:", round(umbral_outlier, 4), "\n")
cat("Nombre d'outliers detectats:", length(outliers_idx), "\n")
if (length(outliers_idx) > 0) {
  cat("Índexs de fila:\n")
  print(outliers_idx)
  cat("\nCoordenades dels outliers:\n")
  print(round(coord_ind[outliers_idx, ], 4))
}

coord_ind$es_outlier <- ifelse(coord_ind$dist_origen > umbral_outlier,
                               "Outlier", "Normal")

ggplot(coord_ind, aes(x = Dim1, y = Dim2, color = es_outlier)) +
  geom_point(alpha = 0.4, size = 0.8) +
  scale_color_manual(values = c("Normal" = "steelblue", "Outlier" = "red")) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(title    = "Detecció d'outliers multivariants - FAMD",
       subtitle = paste0("Umbral: mitjana + 3sd | ",
                         length(outliers_idx), " outliers identificats"),
       color = "Tipus") +
  theme_minimal()

# Eliminar outliers per al clustering
if (length(outliers_idx) > 0) {
  data_famd_clean <- data_famd[-outliers_idx, ]
  cat("\nData.frame net (sense outliers):", nrow(data_famd_clean), "files\n")
} else {
  data_famd_clean <- data_famd
  cat("\nNo s'han eliminat outliers. data_famd_clean = data_famd\n")
}


################################################################################
### 4) BIPLOTS: INDIVIDUS + VARIABLES SUPERPOSADES                            ###
################################################################################

# Fletxes en la mateixa direcció = correlació; perpendiculars = independència.

# Biplot natiu de FactoMineR
plot(res.famd, choix = "ind", axes = c(1, 2), label = "var",
     invisible = "none",
     title = "Biplot FAMD - Dim1 vs Dim2 | Individus + Variables")

plot(res.famd, choix = "ind", axes = c(1, 3), label = "var",
     invisible = "none",
     title = "Biplot FAMD - Dim1 vs Dim3 | Individus + Variables")


# Coordenades d'individus. S'alineen per rownames després del na.omit.
df_ind <- as.data.frame(res.famd$ind$coord[, 1:2])
colnames(df_ind) <- c("Dim1", "Dim2")
df_ind$room_type      <- data_famd[rownames(df_ind), "room_type"]
df_ind$superhost      <- data_famd[rownames(df_ind), "superhost"]
df_ind$amenities_tier <- data_famd[rownames(df_ind), "amenities_tier"]

# Coordenades de variables quantitatives (van a [-1, 1])
df_quanti <- as.data.frame(quanti.var$coord[, 1:2])
colnames(df_quanti) <- c("Dim1", "Dim2")
df_quanti$variable <- rownames(df_quanti)

# Fletxes escalades al 45% del rang dels individus perquè siguin visibles
rango_ind    <- max(abs(df_ind[, 1:2]), na.rm = TRUE)
scale_factor <- rango_ind * 0.45
df_quanti_sc <- df_quanti
df_quanti_sc$Dim1 <- df_quanti$Dim1 * scale_factor
df_quanti_sc$Dim2 <- df_quanti$Dim2 * scale_factor

# Categories normalitzades al mateix radi que les fletxes (llegibilitat)
df_quali <- as.data.frame(quali.var$coord[, 1:2])
colnames(df_quali) <- c("Dim1", "Dim2")
df_quali$categoria <- rownames(df_quali)
max_quali <- max(sqrt(df_quali$Dim1^2 + df_quali$Dim2^2), na.rm = TRUE)
norm_factor <- scale_factor / max_quali
df_quali_sc <- df_quali
df_quali_sc$Dim1 <- df_quali$Dim1 * norm_factor
df_quali_sc$Dim2 <- df_quali$Dim2 * norm_factor

# Biplot acolorit per room_type
ggplot() +
  geom_point(data = df_ind,
             aes(x = Dim1, y = Dim2, color = room_type),
             alpha = 0.25, size = 0.7) +
  geom_segment(data = df_quanti_sc,
               aes(x = 0, y = 0, xend = Dim1, yend = Dim2),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
               color = "black", linewidth = 0.7) +
  geom_text_repel(data = df_quanti_sc,
                  aes(x = Dim1, y = Dim2, label = variable),
                  color = "black", size = 3, fontface = "bold",
                  max.overlaps = 20) +
  geom_point(data = df_quali_sc,
             aes(x = Dim1, y = Dim2),
             shape = 17, color = "darkred", size = 3.5) +
  geom_text_repel(data = df_quali_sc,
                  aes(x = Dim1, y = Dim2, label = categoria),
                  color = "darkred", size = 2.8, max.overlaps = 30) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  scale_color_manual(values = c("#00AFBB", "#E7B800", "#FC4E07", "#8B008B")) +
  labs(title    = "Biplot FAMD - Dim1 vs Dim2",
       subtitle = "Individus (color=room_type) | Variables numèriques (fletxes) | Categories (vermell)",
       x = paste0("Dim1 (", round(eig.val$variance.percent[1], 1), "%)"),
       y = paste0("Dim2 (", round(eig.val$variance.percent[2], 1), "%)"),
       color = "room_type") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")


# Biplot acolorit per superhost
ggplot() +
  geom_point(data = df_ind,
             aes(x = Dim1, y = Dim2, color = superhost),
             alpha = 0.25, size = 0.7) +
  geom_segment(data = df_quanti_sc,
               aes(x = 0, y = 0, xend = Dim1, yend = Dim2),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
               color = "black", linewidth = 0.7) +
  geom_text_repel(data = df_quanti_sc,
                  aes(x = Dim1, y = Dim2, label = variable),
                  color = "black", size = 3, fontface = "bold",
                  max.overlaps = 20) +
  geom_point(data = df_quali_sc,
             aes(x = Dim1, y = Dim2),
             shape = 17, color = "darkred", size = 3.5) +
  geom_text_repel(data = df_quali_sc,
                  aes(x = Dim1, y = Dim2, label = categoria),
                  color = "darkred", size = 2.8, max.overlaps = 30) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  scale_color_manual(values = c("SH_no" = "#FC4E07", "SH_yes" = "#00AFBB")) +
  labs(title    = "Biplot FAMD - Dim1 vs Dim2",
       subtitle = "Individus (color=superhost) | Variables numèriques (fletxes) | Categories (vermell)",
       x = paste0("Dim1 (", round(eig.val$variance.percent[1], 1), "%)"),
       y = paste0("Dim2 (", round(eig.val$variance.percent[2], 1), "%)"),
       color = "Superhost") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")


# Biplot acolorit per amenities_tier
ggplot() +
  geom_point(data = df_ind,
             aes(x = Dim1, y = Dim2, color = amenities_tier),
             alpha = 0.25, size = 0.7) +
  geom_segment(data = df_quanti_sc,
               aes(x = 0, y = 0, xend = Dim1, yend = Dim2),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
               color = "black", linewidth = 0.7) +
  geom_text_repel(data = df_quanti_sc,
                  aes(x = Dim1, y = Dim2, label = variable),
                  color = "black", size = 3, fontface = "bold",
                  max.overlaps = 20) +
  geom_point(data = df_quali_sc,
             aes(x = Dim1, y = Dim2),
             shape = 17, color = "darkred", size = 3.5) +
  geom_text_repel(data = df_quali_sc,
                  aes(x = Dim1, y = Dim2, label = categoria),
                  color = "grey20", size = 2.8, max.overlaps = 30) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  scale_color_manual(values = c("#D55E00", "#E69F00", "#56B4E9", "#009E73")) +
  labs(title    = "Biplot FAMD - Dim1 vs Dim2",
       subtitle = "Individus (color=amenities_tier) | Variables numèriques (fletxes) | Categories (vermell)",
       x = paste0("Dim1 (", round(eig.val$variance.percent[1], 1), "%)"),
       y = paste0("Dim2 (", round(eig.val$variance.percent[2], 1), "%)"),
       color = "Amenities tier") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")


################################################################################
### 5) EXPORTACIÓ DE COORDENADES PER AL CLUSTERING                            ###
################################################################################

# Cada fila correspon a la mateixa fila del dataset original (correspondència
# fila a fila), de manera que el cluster es podrà enganxar després per al profiling.

coord_clustering <- as.data.frame(res.famd$ind$coord[, 1:n_dim_retenidas])
colnames(coord_clustering) <- paste0("Dim", 1:n_dim_retenidas)

cat("\n=== Coordenades per al clustering ===\n")
cat("Dimensions exportades:", n_dim_retenidas, "\n")
cat("Inèrcia acumulada    :",
    round(eig.val$cumulative.variance.percent[n_dim_retenidas], 2), "%\n")
cat("Individus totals     :", nrow(coord_clustering), "\n\n")
print(round(head(coord_clustering), 4))

# Filtrar outliers
if (length(outliers_idx) > 0) {
  coord_clustering_clean <- coord_clustering[-outliers_idx, ]
  cat("Coordenades netes (sense outliers):",
      nrow(coord_clustering_clean), "files\n")
} else {
  coord_clustering_clean <- coord_clustering
}

write.csv(coord_clustering_clean,
          "famd_coordenadas_clustering.csv", row.names = FALSE)
cat("-> Coordenades exportades a: famd_coordenadas_clustering.csv\n")

write.csv(data_famd_clean,
          "data_famd_clean.csv", row.names = FALSE)
cat("-> Dataset net exportat a: data_famd_clean.csv\n")


################################################################################
### 6) K-MEANS SOBRE L'ESPAI FACTORIAL FAMD                                   ###
################################################################################

# El FAMD converteix les dades mixtes en un espai numèric reduït.
# K-means s'aplica directament sobre aquestes coordenades.

# Criteri del colze (k = 2..10) sobre tots els registres.
# K-means en un espai reduït és ràpid, no cal fer mostreig.
cat("\n=== Criteri del Colze (k = 2..10) ===\n")

fviz_nbclust(coord_clustering_clean,
             kmeans,
             method   = "wss",
             k.max    = 10,
             nstart   = 25,
             iter.max = 200) +
  labs(title    = "Criteri del Colze - K-means sobre coordenades FAMD",
       subtitle = paste0(nrow(coord_clustering_clean), " individus | ",
                         n_dim_retenidas, " dims (",
                         round(eig.val$cumulative.variance.percent[n_dim_retenidas], 1),
                         "% inèrcia)"),
       x = "Numero de clusters (k)", y = "Inèrcia intra-cluster (WSS)") +
  theme_minimal()


# Criteri de silhouette (k = 2..10) sobre tots els registres
cat("\n=== Criteri de Silhouette (k = 2..10) ===\n")

fviz_nbclust(coord_clustering_clean,
             kmeans,
             method   = "silhouette",
             k.max    = 10,
             nstart   = 25,
             iter.max = 200) +
  labs(title    = "Criteri de Silhouette - K-means sobre coordenades FAMD",
       subtitle = paste0(nrow(coord_clustering_clean), " individus | ",
                         n_dim_retenidas, " dims"),
       x = "Numero de clusters (k)", y = "Silhouette mitjana") +
  theme_minimal()


# k = 3 escollit al D3, on el colze i la silhouette ja apuntaven a
# aquesta solució. Aquí es confirma sobre l'espai factorial FAMD.
k_optimo <- 3

cat("\n================================================================\n")
cat("  K-MEANS FINAL: k =", k_optimo, "\n")
cat("  Espai factorial  :", n_dim_retenidas, "dimensions\n")
cat("  Inèrcia coberta  :",
    round(eig.val$cumulative.variance.percent[n_dim_retenidas], 1), "%\n")
cat("  Individus        :", nrow(coord_clustering_clean), "\n")
cat("================================================================\n\n")

set.seed(123)
km_res <- kmeans(coord_clustering_clean,
                 centers  = k_optimo,
                 nstart   = 50,
                 iter.max = 300)

cat("Mida de cada cluster:\n")
print(km_res$size)
cat("\nInèrcia intra-cluster total (tot.withinss):", round(km_res$tot.withinss, 2), "\n")
cat("Inèrcia inter-cluster (betweenss)         :", round(km_res$betweenss, 2), "\n")
cat("Ràtio betweenss / totss (variància explic.):",
    round(km_res$betweenss / km_res$tot.ss, 4), "\n")

# Silhouette del clustering final
sil <- silhouette(km_res$cluster, dist(coord_clustering_clean))
cat("\nSilhouette mitjana del clustering final:",
    round(mean(sil[, 3]), 4), "\n")

fviz_silhouette(sil, ggtheme = theme_minimal()) +
  labs(title    = paste0("Silhouette - K-means (k=", k_optimo, ") sobre FAMD"),
       subtitle = paste0("Silhouette mitjana: ", round(mean(sil[, 3]), 3),
                         " | ", n_dim_retenidas, " dimensions FAMD"))


# Afegir el cluster al dataset original (correspondència fila a fila)
data_famd_clean$cluster <- factor(km_res$cluster,
                                  labels = paste0("C", 1:k_optimo))

cat("\nDistribució del cluster:\n")
print(table(data_famd_clean$cluster))


# Visualització del clustering. La vista Dim1-Dim2 és només una projecció.
df_cluster_plot <- as.data.frame(coord_clustering_clean[, 1:2])
colnames(df_cluster_plot) <- c("Dim1", "Dim2")
df_cluster_plot$cluster   <- data_famd_clean$cluster

ggplot(df_cluster_plot, aes(x = Dim1, y = Dim2, color = cluster)) +
  geom_point(alpha = 0.35, size = 0.8) +
  stat_ellipse(aes(group = cluster), level = 0.95,
               linetype = "dashed", linewidth = 0.9) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  scale_color_manual(values = c("#00AFBB", "#E7B800", "#FC4E07",
                                "#8B008B", "#009E73")[1:k_optimo]) +
  labs(title    = paste0("K-means (k=", k_optimo, ") projectat sobre Dim1-Dim2 del FAMD"),
       subtitle = paste0("Clustering realitzat sobre ", n_dim_retenidas, " dimensions (",
                         round(eig.val$cumulative.variance.percent[n_dim_retenidas], 1),
                         "% d'inèrcia)"),
       x = paste0("Dim1 (", round(eig.val$variance.percent[1], 1), "%)"),
       y = paste0("Dim2 (", round(eig.val$variance.percent[2], 1), "%)"),
       color = "Cluster") +
  theme_minimal() +
  theme(legend.position = "bottom")

fviz_cluster(km_res,
             data         = coord_clustering_clean[, 1:2],
             ellipse.type = "convex",
             geom         = "point",
             alpha        = 0.3,
             palette      = c("#00AFBB", "#E7B800", "#FC4E07",
                              "#8B008B", "#009E73")[1:k_optimo],
             ggtheme      = theme_minimal()) +
  labs(title    = paste0("fviz_cluster: K-means (k=", k_optimo, ") - FAMD"),
       subtitle = paste0("Projecció Dim1-Dim2 | Clustering en ", n_dim_retenidas, " dims"))


# Profiling: s'interpreta sobre les variables originals, no sobre les dims FAMD
cat("\n=== PROFILING: Mitjanes de variables numèriques per cluster ===\n")
profiling_num <- data_famd_clean %>%
  group_by(cluster) %>%
  summarise(across(where(is.numeric), \(x) round(mean(x, na.rm = TRUE), 3)),
            .groups = "drop")
print(as.data.frame(profiling_num))

cat("\n=== PROFILING: Distribució de variables categòriques per cluster (%) ===\n")
vars_cat_profiling <- names(data_famd_clean)[
  sapply(data_famd_clean, is.factor) & names(data_famd_clean) != "cluster"
]
for (v in vars_cat_profiling) {
  cat("\n ->", v, ":\n")
  print(round(prop.table(table(data_famd_clean$cluster,
                               data_famd_clean[[v]]),
                         margin = 1) * 100, 1))
}

# Exportar dataset final amb el cluster assignat
write.csv(data_famd_clean, "data_famd_clustered.csv", row.names = FALSE)
cat("\n-> Dataset amb clusters exportat a: data_famd_clustered.csv\n")

# --- FI DE L'SCRIPT -----------------------------------------------------------

