# Cargamos las librerias necesarias 
library(dplyr)
library(cluster)
library(ggplot2)
library(purrr)
library(dendextend)
library(ggpubr)
library(tidyr)
library(shiny)
library(DT)

# Cargamos la base de datos ====================================================
getwd()
path <- "/Users/urielgilpalma/Desktop/Uni/4cuatri/PMAAD/PMAAD_projecte/Profiling/"
datos <- read.csv(
  "df_clustering_limpio.csv",
  sep      = ",",
  fileEncoding = "latin1",   # maneja ä ö ü ß ñ etc.
  stringsAsFactors = FALSE
)
str(datos)
# Preprocessing la base de datos ===============================================
cols_a_numeric <- c("latitude", "longitude")  # SI NO LAS CONVIERTE A FACTOR POSTERIORMENTE

for (col in cols_a_numeric) {
  datos[[col]] <- as.numeric(as.character(datos[[col]]))
}
tipos <- sapply(datos, class)
varNum <- names(tipos)[which(tipos %in% c("integer", "numeric"))]
varCat <- names(tipos)[which(tipos %in% c("factor", "character"))]

# Excluir cluster de varNum / varCat
varNum <- setdiff(varNum, "cluster")
varCat <- setdiff(varCat, "cluster")

for(vC in varCat){datos[, vC] <- as.factor(datos[, vC])}

# CPG ==========================================================================
source(paste0(path, "funcionesTLP.R"))
vars_a_mostrar <- c(
  "host_response_time", "host_is_superhost", "property_type", "room_type",
  "instant_bookable", "neighbourhood", "accommodates", "bedrooms", "beds",
  "bathrooms_qty", "price", "number_of_reviews", "review_scores_rating",
  "estimated_revenue_l365d", "host_listings_count", "reviews_per_month"
)
plots <- lapply(vars_a_mostrar, ClassPanelGraph, data = datos, cluster_hier = "cluster")
CPG <- ggarrange(plotlist = plots, ncol = 4, nrow = 4)  # Ajusta filas y columnas según quieras
plot(CPG)

# TERMOMETRO ===================================================================
str(datos)
resultado <- gestionar_colores_clusters(
  datos = datos,
  varNum = varNum,
  varCat = varCat,
)

dfColor <- resultado$dfColor
write.csv(dfColor, "dfColor.csv", row.names = FALSE)

## TLP =========================================================================
### Pintamos el TLP Completo 
ggplot(dfColor, aes(x = variable, y = factor(cluster), fill = color)) +
  geom_tile(color = "black", size = 0.5) +
  scale_fill_manual(values = c("red" = "red", "yellow" = "yellow", "green" = "green")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  labs(title = "Traffic Light Panel (TLP)", x = "Variables", y = "Clusters", 
       legend = "none")

ggsave(filename = paste0(path, "TLPCompleto_Vienna.png"), width = 6, height = 4, bg = "white")

### Ahora realizamos el TLP eliminando aquellas columnas del df que no sean discri
### minatorias
dfColorRed <- eliminar_variables_no_discriminatorias(dfColor)

ggplot(dfColorRed, aes(x = variable, y = factor(cluster), fill = color)) +
  geom_tile(color = "black", size = 0.5) +
  scale_fill_manual(values = c("red" = "red", "yellow" = "yellow", "green" = "green")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  labs(title = "Traffic Light Panel (TLP)", x = "Variables", y = "Clusters")

ggsave(filename = paste0(path, "TLP_VariablesDiscriminantes.png"), width = 6, height = 4, bg = "white")

# aTLP =========================================================================
# Para hacer el aTLP, es necesario modificar el color respecto las variables numéricas
# y calcular para cada una de ellas el CV y modificarlo 

### STEP1: Calculamos el CV para las variables numéricas 
dfCV <- datos %>%
  group_by(cluster) %>%
  summarise(across(where(is.numeric), cv, na.rm = TRUE)) %>%
  pivot_longer(!cluster, names_to = "variable", values_to = "cv") %>% 
  data.frame()
  
### STEP2: Añadimos el CV a las variables numéricas 
m <- match(paste0(dfColor$cluster, dfColor$variable), paste0(dfCV$cluster, dfCV$variable))
dfColor[, "cv"] <- dfCV[m, "cv"]

### STEP3: Asignamos RGB a los datos 
dfColor <- dfColor %>%
  mutate(R = NA, G = NA, B = NA) %>%
  mutate( 
    R = ifelse(color == "red", 255, R),
    G = ifelse(color == "red", 0, G),
    B = ifelse(color == "red", 0, B)
  ) %>%
  mutate( 
    R = ifelse(color == "green", 0, R),
    G = ifelse(color == "green", 255, G),
    B = ifelse(color == "green", 0, B)
  ) %>% mutate( 
    R = ifelse(color == "yellow", 255, R),
    G = ifelse(color == "yellow", 255, G),
    B = ifelse(color == "yellow", 0, B)
  )

# Ahora vamos a aplicar la modificación del coeficiente de variación según el color
# correspondiente 
sx <- 80 + 125*(1-dfColor$cv) + 50*(1-dfColor$cv)^2
sxa <- 180 + 180*(1-dfColor$cv) - 143*((1-dfColor$cv)^2) + 38*((1-dfColor$cv)^3)

dfColor[dfColor$color == "red", "R"] <- sx[dfColor$color == "red"]
dfColor[dfColor$color == "green", "G"] <- sx[dfColor$color == "green"]
dfColor[dfColor$color == "yellow", "G"] <- sx[dfColor$color == "yellow"]
dfColor[dfColor$color == "yellow", "R"] <- sxa[dfColor$color == "yellow"]

# Donde haya NA, rellenar con 255
dfColor$R[is.na(dfColor$R)] <- 255
dfColor$G[is.na(dfColor$G)] <- 255
dfColor$B[is.na(dfColor$B)] <- 0  # Asegúrate que B tenga valor

# Limitar al rango 0-255
dfColor$R <- pmin(pmax(dfColor$R, 0), 255)
dfColor$G <- pmin(pmax(dfColor$G, 0), 255)
dfColor$B <- pmin(pmax(dfColor$B, 0), 255)

# Convertir a HEX
dfColor$color <- rgb(dfColor$R, dfColor$G, dfColor$B, maxColorValue = 255)

# Limpiar columnas auxiliares
dfColor[, c("R","G","B","cv")] <- NULL

### Graficamos el aTLP
ggplot(dfColor, aes(x = variable, y = factor(cluster), fill = color)) +
  geom_tile(color = "black", size = 0.5) +
  scale_fill_identity() +  # Usa los colores tal como están en el dataframe
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Annotated Traffic Light Panel (aTLP)", x = "Variables", y = "Clusters")

ggsave(filename = paste0(path, "aTLPCompleto.png"), width = 6, height = 4, bg = "white")

### Graficamos el aTLP sólo de las variables importantes 
dfColorRed <- dfColor
for (var in unique(dfColorRed$variable)) {
  # Nos quedamos con el subset de esas variables
  subset <- dfColorRed[which(dfColorRed$variable == var), ]
  
  # Revisamos si todos los colores son el mismo, en caso de serlo eliminamos esa variable
  # de la base de datos
  if (length(unique(subset$color)) == 1) {
    dfColorRed <- dfColorRed %>% 
      filter(variable != var)
  }
}

ggplot(dfColorRed, aes(x = variable, y = factor(cluster), fill = color)) +
  geom_tile(color = "black", size = 0.5) +
  scale_fill_identity() +  # Usa los colores tal como están en el dataframe
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Annotated Traffic Light Panel (aTLP)", x = "Variables", y = "Clusters")

ggsave(filename = paste0(path, "aTLP_VariablesDiscriminantes.png"), width = 6, height = 4, bg = "white")


# GUARDAR LOS RESULTADOS EN CSV ADICIONALMENTE, NO EN PNG
# TLP completo
write.csv(dfColor, paste0(path, "TLP_Completo.csv"), row.names = FALSE)

# TLP variables discriminativas
dfColorRedTLP <- eliminar_variables_no_discriminatorias(dfColor) # solo para TLP
write.csv(dfColorRedTLP, paste0(path, "TLP_VariablesDiscriminantes.csv"), row.names = FALSE)

# aTLP completo
write.csv(dfColor, paste0(path, "aTLP_Completo.csv"), row.names = FALSE)

# aTLP variables discriminativas
dfColorRedATLP <- dfColor
for (var in unique(dfColorRedATLP$variable)) {
  subset <- dfColorRedATLP[dfColorRedATLP$variable == var, ]
  if(length(unique(subset$color)) == 1) {
    dfColorRedATLP <- dfColorRedATLP %>% filter(variable != var)
  }
}
write.csv(dfColorRedATLP, paste0(path, "aTLP_VariablesDiscriminantes.csv"), row.names = FALSE)

