################################################################################
###                                                                          ###
###   PART II - ANÀLISI DE CORRESPONDÈNCIES MÚLTIPLE (ACM / MCA)            ###
###   Dataset: listings_imputed_final.csv (Airbnb Viena)                    ###
###                                                                          ###
###   ⚠ NOMÉS variables CATEGÒRIQUES (no es discretitzen numèriques)        ###
###   ⚠ Variables ordinals (amenities_tier, host_response_time)             ###
###                                                                          ###
###   Estructura:                                                            ###
###     0) Detecció automàtica de categòriques + anàlisi variable per       ###
###        variable amb justificació d'inclusió/exclusió                    ###
###     1) Descomposició factorial i criteris de retenció                   ###
###     2) Anàlisi de variables i individus + Biplot                        ###
###     3) Diagnòstic de l'efecte Guttman                                   ###
###     4) Conclusions de l'ACM                                             ###
###                                                                          ###
################################################################################

# ---- Llibreries ---------------------------------------------------------------
library(FactoMineR)
library(factoextra)
library(corrplot)
library(ggplot2)

# ---- Càrrega de dades ---------------------------------------------------------
df <- read.csv("listings_imputed_final.csv",
               sep = ";",
               header = TRUE,
               stringsAsFactors = FALSE,
               fileEncoding = "latin1")

cat("Dimensions del dataset original:", dim(df), "\n\n")


################################################################################
### 0) DETECCIÓ AUTOMÀTICA DE CATEGÒRIQUES + ANÀLISI VARIABLE PER VARIABLE  ###
################################################################################
# Regla de detecció automàtica:
#   - CANDIDATA A CATEGÒRICA = variable de tipus character/factor amb pocs
#     nivells (<= 15) O variable numèrica amb <= 10 valors únics (binàries/
#     ordinals codificades com 0/1 o 1-4).
#   - S'exclouen manualment les que, tot i ser "pocs nivells", no són
#     categòriques reals (comptatges numèrics) o estan quasi constants.

detectar_categoricas <- function(df, max_niveles_char = 15, max_niveles_num = 10) {
  res <- data.frame(variable = character(), tipo = character(),
                    n_niveles = integer(), candidata = logical(),
                    motivo = character(), stringsAsFactors = FALSE)
  for (v in names(df)) {
    x <- df[[v]]
    n <- length(unique(x[!is.na(x)]))
    if (is.character(x) || is.factor(x)) {
      cand   <- n <= max_niveles_char
      motivo <- if (cand) "character amb pocs nivells"
      else      "character amb massa nivells (text lliure / id)"
      tipo   <- "character"
    } else if (is.numeric(x)) {
      cand   <- n <= max_niveles_num
      motivo <- if (cand) "numèrica amb pocs nivells (binària/ordinal)"
      else      "numèrica contínua / molts nivells"
      tipo   <- "numeric"
    } else {
      cand   <- FALSE
      motivo <- "altre tipus"
      tipo   <- class(x)[1]
    }
    res <- rbind(res, data.frame(variable = v, tipo = tipo,
                                 n_niveles = n, candidata = cand,
                                 motivo = motivo, stringsAsFactors = FALSE))
  }
  res
}

diag <- detectar_categoricas(df)
cat("=== Candidates a categòriques detectades automàticament ===\n")
print(diag[diag$candidata, ], row.names = FALSE)
cat("\n=== No candidates (text lliure, IDs o numèriques contínues) ===\n")
print(diag[!diag$candidata, c("variable","tipo","n_niveles","motivo")], row.names = FALSE)


################################################################################
### ANÀLISI VARIABLE PER VARIABLE – DECISIONS D'INCLUSIÓ                    ###
################################################################################
# Revisem una a una les candidates i justifiquem inclusió/exclusió:
#
#   host_response_time          -> ✅ INCLOURE com a ORDINAL .
#   host_response_rate          -> ✅ INCLOURE. Binària 0/1.
#   host_is_superhost           -> ✅ INCLOURE. Binària clau (24% yes / 76% no).
#   host_has_profile_pic        -> ❌ EXCLOURE. 97% = 1. Quasi constant; el propi
#                                    script del professor avisa que categories de
#                                    freqüència molt baixa distorsionen el MCA.
#   host_identity_verified      -> ✅ INCLOURE. Binària 90/10, encara informativa.
#   room_type                   -> ✅ INCLOURE. Factor de 4 nivells perfecte.
#   has_availability            -> ❌ EXCLOURE. Constant (1 sol nivell). Inútil.
#   instant_bookable            -> ✅ INCLOURE. Binària ben balancejada (52/48).
#   host_verif_email            -> ✅ INCLOURE. Binària 91/9.
#   host_verif_phone            -> ❌ EXCLOURE. 99.7% = 1. Quasi constant.
#   host_verif_work_email       -> ✅ INCLOURE. Binària 87/13.
#   bathrooms_is_shared         -> ✅ INCLOURE. Binària 89/11.
#   amenities_tier              -> ✅ INCLOURE com a ORDINAL .
#   genero                      -> ✅ INCLOURE. 4 nivells amb sentit.
#
#   -- Excloses per decisió explícita de l'usuari --
#   neighbourhood               -> ❌ EXCLOURE. 23 nivells, satura el MCA.
#   calculated_host_listings_count_shared_rooms -> ❌ EXCLOURE. És un comptatge
#                                    numèric, no una categoria real.
#
#   -----------------------------------------------------------------------
#
################################################################################

vars_mca <- c(
  # Variables nominals actives
  "host_response_rate",
  "host_is_superhost",
  "host_identity_verified",
  "room_type",
  "instant_bookable",
  "host_verif_email",
  "host_verif_work_email",
  "bathrooms_is_shared",
  "genero"
  # Ordinals -> quanti.sup (no actives, no produeixen efecte Guttman)
)

cat("\nVariables finals per al MCA (ordinals com a quanti.sup):\n")
print(vars_mca)


# ---- Construcció del data.frame actiu ----------------------------------------
# Variables NOMINALS com a factor estàndard.
# Variables ORDINALS com a numèriques suplementàries (quanti.sup).
data <- data.frame(row.names = seq_len(nrow(df)))

## --- Variables nominals actives -------------------------------------------
data$host_response_rate   <- factor(df$host_response_rate,    labels = c("rate_no","rate_yes"))
data$superhost            <- factor(df$host_is_superhost,     labels = c("SH_no","SH_yes"))
data$identity_verified    <- factor(df$host_identity_verified,labels = c("idV_no","idV_yes"))
data$room_type            <- factor(df$room_type)
data$instant_bookable     <- factor(df$instant_bookable,      labels = c("inst_no","inst_yes"))
data$verif_email          <- factor(df$host_verif_email,      labels = c("mail_no","mail_yes"))
data$verif_work_email     <- factor(df$host_verif_work_email, labels = c("work_no","work_yes"))
data$shared_bathroom      <- factor(df$bathrooms_is_shared,   labels = c("bath_priv","bath_shared"))
data$genero               <- factor(df$genero)

## --- Variables ordinals com a numèriques suplementàries (quanti.sup) -------
# host_response_time: 1=within an hour, 2=few hours, 3=day, 4=days+
data$host_response_time_num <- as.numeric(factor(df$host_response_time,
                                                 levels = c("within an hour","within a few hours","within a day","a few days or more")))

# amenities_tier: 0=T1, 1=T2, 2=T3, 3=T4
data$amenities_tier_num <- as.numeric(df$amenities_tier)

# Índex de les columnes suplementàries
idx_quanti_sup <- which(names(data) %in% c("host_response_time_num","amenities_tier_num"))

cat("\nResum del dataset actiu per al MCA:\n")
summary(data)
cat("\nDimensions:", dim(data), "\n")
cat("Variables actives:", paste(names(data)[-idx_quanti_sup], collapse = ", "), "\n")
cat("Variables suplementàries (quanti.sup):", paste(names(data)[idx_quanti_sup], collapse = ", "), "\n")


# ---- Diagnòstic gràfic de freqüències (només variables actives) ---------------
data_activa <- data[, -idx_quanti_sup]
nv <- ncol(data_activa)
nr <- ceiling(nv / 4)
op <- par(mfrow = c(nr, 4), mar = c(6, 4, 3, 1))
for (i in seq_len(nv)) {
  plot(data_activa[, i],
       main = colnames(data_activa)[i],
       ylab = "Count",
       col  = "steelblue",
       las  = 2,
       cex.names = 0.8)
}
par(op)


################################################################################
### 1) DESCOMPOSICIÓ FACTORIAL I CRITERIS DE RETENCIÓ                       ###
################################################################################

res.mca <- MCA(data, quanti.sup = idx_quanti_sup, method = "Indicator", graph = FALSE)
print(res.mca)

## --- Valors propis i inèrcia ---
eig.val <- get_eigenvalue(res.mca)
print(eig.val)

# Scree plot
fviz_screeplot(res.mca, addlabels = TRUE, ylim = c(0, 25)) +
  labs(title = "Scree plot - Inèrcia explicada per dimensió",
       x = "Dimensions", y = "% inèrcia")

## --- Criteri de retenció ---
# Per a method="Indicator" el criteri estàndard és: retenir dimensions amb
# valor propi > 1/p, on p = nº variables actives.
p <- ncol(data)
umbral <- 1 / p
cat("\nNº variables actives p =", p, "\n")
cat("Llindar 1/p =", round(umbral, 4), "\n")
cat("Dimensions amb valor propi > 1/p:",
    sum(eig.val[, "eigenvalue"] > umbral), "\n")

# Alternativa: colze del scree plot + inèrcia acumulada. Per a method="Indicator"
# els % d'inèrcia són pessimistes (artefacte conegut), per això el criteri
# 1/p és més fiable que exigir 75-80% acumulat.


################################################################################
### 2) ANÀLISI DE VARIABLES, INDIVIDUS I BIPLOT                             ###
###    Es repeteixen els gràfics per als plans:                             ###
###      - Dim1 vs Dim2  (principal)                                        ###
###      - Dim1 vs Dim3                                                     ###
###      - Dim1 vs Dim4                                                     ###
################################################################################

var <- get_mca_var(res.mca)
var

ind <- get_mca_ind(res.mca)
ind

# -----------------------------------------------------------------------------
# Funció auxiliar: genera els gràfics d'individus acolorits per
# shared_bathroom i room_type per a un parell d'eixos donat.
# -----------------------------------------------------------------------------
plots_plano <- function(res.mca, axes = c(1, 2)) {
  
  tag <- paste0("Dim", axes[1], " - Dim", axes[2])
  
  ## --- Individus per shared_bathroom -----------------------------------------
  print(
    fviz_mca_ind(res.mca, axes = axes,
                 label = "none", habillage = "shared_bathroom",
                 addEllipses = TRUE, ellipse.type = "confidence",
                 ggtheme = theme_minimal()) +
      labs(title = paste0("Allotjaments per shared_bathroom - ", tag))
  )
  
  ## --- Individus per room_type -----------------------------------------------
  print(
    fviz_mca_ind(res.mca, axes = axes,
                 label = "none", habillage = "room_type",
                 addEllipses = TRUE, ellipse.type = "confidence",
                 ggtheme = theme_minimal()) +
      labs(title = paste0("Allotjaments per room_type - ", tag))
  )
}


## --- Scree plot i pseudo-correlació variable <-> dimensió (única vegada) ----
# Pseudo-correlació (només té sentit en el pla 1-2 per defecte;
# igualment ho repliquem per als altres plans canviant axes).
fviz_mca_var(res.mca, choice = "mca.cor", axes = c(1,2),
             repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Variables - Correlació amb Dim1 i Dim2")
fviz_mca_var(res.mca, choice = "mca.cor", axes = c(1,3),
             repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Variables - Correlació amb Dim1 i Dim3")
fviz_mca_var(res.mca, choice = "mca.cor", axes = c(1,4),
             repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Variables - Correlació amb Dim1 i Dim4")

# Correlograma global de contribucions (no depèn del parell d'eixos)
corrplot(t(var$contrib), is.corr = FALSE, tl.srt = 45)

## --- Gràfic de variables quantitatives suplementàries (quanti.sup) -----------
# Això dibuixarà les fletxes (cercle de correlació) al mateix espai de l'ACM
fviz_mca_var(res.mca, choice = "quanti.sup", axes = c(1,2),
             col.var = "black", repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Variables Suplementàries - Dim1 vs Dim2",
       x = "Dimensió 1", y = "Dimensió 2")

fviz_mca_var(res.mca, choice = "quanti.sup", axes = c(1,3),
             col.var = "black", repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Variables Suplementàries - Dim1 vs Dim3",
       x = "Dimensió 1", y = "Dimensió 3")

# Definim una paleta potent: Blau Marí Profund -> Taronja Elèctric -> Vermell Viu
paleta_contrast <- c("#0B2545", "#FF6B00", "#CD1818")

## --- Gràfic de categories (var1_catA, var1_catB) ----------------------------
fviz_mca_var(res.mca, choice = "var.cat", axes = c(1,2),
             col.var = "contrib",
             gradient.cols = paleta_contrast,
             pointsize = 3,         # Punts més grans i visibles
             labelsize = 4.5,       # Text més gran
             repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Categories de variables - Dim1 vs Dim2")

fviz_mca_var(res.mca, choice = "var.cat", axes = c(1,3),
             col.var = "contrib",
             gradient.cols = paleta_contrast,
             pointsize = 3,
             labelsize = 4.5,
             repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Categories de variables - Dim1 vs Dim3")

fviz_mca_var(res.mca, choice = "var.cat", axes = c(1,4),
             col.var = "contrib",
             gradient.cols = paleta_contrast,
             pointsize = 3,
             labelsize = 4.5,
             repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Categories de variables - Dim1 vs Dim4")

## --- Biplot (individus + categories en el mateix pla) ----------------------
fviz_mca_biplot(res.mca, axes = c(1,2),
                label = "var",          
                col.ind = "grey70",     # Un gris una mica més clar perquè els individus no molestin
                col.var = "contrib",
                gradient.cols = paleta_contrast,
                pointsize.var = 3.5,    # Destaquem els punts de les categories al biplot
                labelsize = 4.5,
                repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Biplot MCA - Dim1 vs Dim2")

fviz_mca_biplot(res.mca, axes = c(1,3),
                label = "var",          
                col.ind = "grey70",
                col.var = "contrib",
                gradient.cols = paleta_contrast,
                pointsize.var = 3.5,
                labelsize = 4.5,
                repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Biplot MCA - Dim1 vs Dim3")

fviz_mca_biplot(res.mca, axes = c(1,4),
                label = "var",          
                col.ind = "grey70",
                col.var = "contrib",
                gradient.cols = paleta_contrast,
                pointsize.var = 3.5,
                labelsize = 4.5,
                repel = TRUE, ggtheme = theme_minimal()) +
  labs(title = "Biplot MCA - Dim1 vs Dim4")

################################################################################
### 3) VERIFICACIÓ ABSÈNCIA D'EFECTE GUTTMAN                                ###
################################################################################
# Amb les ordinals com a quanti.sup l'efecte Guttman ja no hauria de dominar
# el pla Dim1-Dim2. Ho verifiquem amb el test R² i amb la correlació de
# les variables suplementàries amb les dimensions.

cat("\n========== VERIFICACIÓ ABSÈNCIA EFECTE GUTTMAN ==========\n")

## Test numèric: si R² < 0.30, l'efecte Guttman ha desaparegut
ind_coord <- data.frame(res.mca$ind$coord[, 1:2])
colnames(ind_coord) <- c("Dim1", "Dim2")
fit_guttman <- lm(Dim2 ~ poly(Dim1, 2), data = ind_coord)
r2 <- summary(fit_guttman)$r.squared
cat("\nR² de l'ajust Dim2 ~ Dim1² (efecte Guttman):", round(r2, 4), "\n")
if (r2 > 0.3) {
  cat("  → Efecte Guttman ENCARA PRESENT (R² > 0.30).\n")
} else {
  cat("  → Efecte Guttman ELIMINAT (R² <= 0.30). Les variables ordinals\n")
  cat("    com a quanti.sup no distorsionen els eixos factorials.\n")
}

## Gràfic de dispersió Dim1 vs Dim2 amb paràbola ajustada
ggplot(ind_coord, aes(x = Dim1, y = Dim2)) +
  geom_point(alpha = 0.15, size = 0.5, color = "grey40") +
  geom_smooth(method = "lm", formula = y ~ poly(x, 2),
              color = "red", linewidth = 1.2) +
  labs(title = paste0("Verificació Guttman: Dim2 ~ Dim1² (R² = ", round(r2, 3), ")"),
       x = "Dim 1", y = "Dim 2") +
  theme_minimal()

## Correlació de les variables suplementàries amb les dimensions
cat("\nCorrelació de les variables ordinals suplementàries amb les dimensions:\n")
print(res.mca$quanti.sup$coord)

# Contribucions a cada dimensió individual
fviz_contrib(res.mca, choice = "var", axes = 1, top = 15) +
  labs(title = "Contribució a la Dimensió 1")
fviz_contrib(res.mca, choice = "var", axes = 2, top = 15) +
  labs(title = "Contribució a la Dimensió 2")
fviz_contrib(res.mca, choice = "var", axes = 3, top = 15) +
  labs(title = "Contribució a la Dimensió 3")
fviz_contrib(res.mca, choice = "var", axes = 4, top = 15) +
  labs(title = "Contribució a la Dimensió 4")


## --- Crida a la funció per a cada pla --------------------------------------
plots_plano(res.mca, axes = c(1, 2))   # pla principal
plots_plano(res.mca, axes = c(1, 3))   # Dim1 vs Dim3
plots_plano(res.mca, axes = c(1, 4))   # Dim1 vs Dim4


## ----- 2.4  Descripció automàtica de dimensions ----------------------------
# Descripció fins a la Dim4 ja que ara analitzem 4 dimensions.
res.desc <- dimdesc(res.mca, axes = 1:4)

cat("\n===== Descripció Dim 1 =====\n")
print(res.desc[[1]])

cat("\n===== Descripció Dim 2 =====\n")
print(res.desc[[2]])

cat("\n===== Descripció Dim 3 =====\n")
print(res.desc[[3]])

cat("\n===== Descripció Dim 4 =====\n")
print(res.desc[[4]])

# --- FI DE L'SCRIPT -----------------------------------------------------------

