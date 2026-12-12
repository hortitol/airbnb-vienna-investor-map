#### GEOESTADISTICA ######
#### PMAAD ###############

#####********** Cargar Librerias
library(sp)
library(geoR)
library(sm)
library(gstat)
library(npsp)
library(geohashTools) 
library(ggmap)
library(ggplot2)
library(dplyr)
library(gridExtra)
library(tidyverse)
library(tmap)
library(car)
library(sf)
library(automap)
library(scales)

##### 1. CARGA Y PREPARACIÓN DE DATOS (VIENA)
dades <- read.csv2('listings_imputed_final.csv', sep = ";")
dades$latitude <- as.numeric(dades$latitude) / 100000
dades$longitude <- as.numeric(dades$longitude) / 100000
dades <- dades[dades$latitude >= 48.1290 & dades$latitude <= 48.3174, ]
dades <- dades[dades$longitude >= 16.1853 & dades$longitude <= 16.5694, ]
str(dades)

# Convertir a objeto sf (WGS84) y Proyectar a metros (UTM 33N para Austria)
sf_viena <- st_as_sf(dades, coords = c("longitude", "latitude"), crs = 4326)
sf_viena_proyectado <- st_transform(sf_viena, crs = 32633) 

# Extraer coordenadas en metros
coords_metros <- st_coordinates(sf_viena_proyectado)

# Creación del dataframe principal
df_viena <- data.frame(
  x = coords_metros[, "X"],
  y = coords_metros[, "Y"],
  price = as.numeric(dades$price), # Asegurar numérico
  accommodates = as.numeric(dades$accommodates),
  bedrooms = as.numeric(dades$bedrooms),
  amenities_tier = as.numeric(dades$amenities_tier),
  host_is_superhost = as.numeric(dades$host_is_superhost),
  availability_365 = as.numeric(dades$availability_365),
  reviews_per_month = as.numeric(dades$reviews_per_month)
)

#### AED, para verificar tendencias y dependencia espacial 
ggplot(data = sf_viena_proyectado) +
  geom_sf(aes(color = price), size = 3) +
  scale_color_viridis_c() + 
  theme_minimal() +
  labs(title = "Mapa de Puntos de Precios en Viena", color = "Precio (€)")

# NECESITA UNA TRANSFORMACION LOGARITMICA EL PRICE
df_viena$logPrice <- log10(df_viena$price) 
sf_viena_proyectado$logPrice <- log10(sf_viena_proyectado$price)

## Opción Resumida y Potente con geoR (CON EL LOG)
indice_logPrice <- which(names(df_viena) == "logPrice")
viena.geoR <- geoR::as.geodata(df_viena, coords.col = 1:2, data.col = indice_logPrice)
plot(viena.geoR, lowess=TRUE, scatter3d=FALSE, cex=0.8)
hist(df_viena$logPrice, breaks = 16, main="Histograma del Precio (Log10)") 
# Puede haber dependencia espacial global, pero como se ha explicado no hay dependencia
# local (NO SE CUMPLE LA LEY DE TOBLER), 2 apartamentos muy cercanos pueden tener
# precios totalmente DISTINTOS, por tanto seguramente no tenga sentido continuar pero
# lo intentamos para ver si mejora y visualizar el semivariograma

# Convertir a Spatial Data Frame para gstat
coordinates(df_viena) <- ~x+y

####*************Explorar dependencia espacial
# Visualizar datos. 
plot(df_viena, asp = 1, pch = 1) 

# Otra visualización con símbolos proporcionales al precio
plot(df_viena, asp = 1, cex = 4 * df_viena$price/max(df_viena$price, na.rm=TRUE), pch = 1) 

# Calcule cuantos pares de puntos hay
n <- length(df_viena$logPrice)
n * (n - 1)/2

#### Estudiar la estructura de la dependencia espacial --> SEMIVARIOGRAMA EMPIRICO y TEORICO
ve <- variogram(logPrice~1, df_viena, cutoff = 4000, width = 300)
ve
plot(ve, plot.numbers=FALSE, asp=1, main="Variograma Empírico (logPrice)")

# REGRESIÓN PARA KRIGING UNIVERSAL
# Uso de la variable transformada logPrice en lugar de price
uk_formula <- logPrice ~ accommodates + bedrooms + amenities_tier + 
  host_is_superhost + availability_365 + reviews_per_month

lm_uk <- lm(uk_formula, data = df_viena)
summary(lm_uk) # R^2 BAJO!

# Obtención de residuos del modelo
df_viena$resid_uk <- residuals(lm_uk)

# Convertir a objeto Spatial y asignar CRS correctamente con sf (evita warnings)
df_sp <- df_viena
proj4string(df_sp) <- st_crs(32633)$proj4string

# Variograma empírico de los residuos
ve_resid <- variogram(
  resid_uk ~ 1, 
  df_sp)

plot(
  ve_resid, 
  main = "Variograma empírico: Resolución 500m (Residuos)",
  xlab = "Distancia (m)",
  ylab = "Semivarianza",
  pch = 19,            
  col = "darkblue"
)
# CONCLUSIÓN: El variograma TIENE UN NUGGET ALTO (CASI PLANO), JUNTO A TODO LO ANTERIOR NO TIENE
# SENTIDO AJUSTAR UN VARIOGRAMA TEORICO
#    Se ajustó ademas un semivariograma teorico y las metricas del modelo de Kriging Universal
#    era bajisimo, de un error de prediccion MUY ALTO