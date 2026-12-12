#### Script PROCESOS DE PUNTOS (GEOESTADISTICA TIPO II)
library("raster")
library("spatstat")
library("dplyr")
library("data.table")
library("spatstat")
library("leaflet")
library("osmdata")
library("sf")
library("ggplot2")
library("lubridate")

# Lectura del Dataset
dades <- read.csv2('listings_imputed_final.csv', sep = ";")
str(dades)

# Limpieza basica
head(dades$latitude, n=10L)

dades <- dades %>% select(latitude, longitude, price, number_of_reviews, availability_365, genero, room_type, review_scores_rating, accommodates, first_review)
dades$genero <- as.factor(dades$genero)
dades$room_type <- as.factor(dades$room_type)
dades$accommodates <- cut(dades$accommodates,
                        breaks = c(0, 2, 5, 10, 15),
                        labels = c("petit", "mitja", "gran", "gegant"),
                        include.lowest = TRUE)

str(dades)

# Hay outliers en la longitud! (min(long))
min(dades$latitude)
max(dades$latitude)
min(dades$longitude)
max(dades$longitude)

# Hay que dividir por 100000 para que esten en el formato correcto y limitar los valores que se salen de la ciudad de Vienna
# Ignoro els valors que no es troben a Vienna (manualment en google maps la 48.1290<=latitude<=48.3174 ; 16.1853<=longitud<=16.5694)
dades$latitude <- as.numeric(dades$latitude) / 100000
dades$longitude <- as.numeric(dades$longitude) / 100000

outlier_latitude <- dades[dades$latitude < 48.1290 | dades$latitude > 48.3174, ]
count(outlier_latitude, "latitude")

outlier_longitude <- dades[dades$longitude < 16.1853 | dades$longitude > 16.5694, ]
count(outlier_longitude, "longitude")

# Filtre
dades <- dades[dades$latitude >= 48.1290 & dades$latitude <= 48.3174, ]
dades <- dades[dades$longitude >= 16.1853 & dades$longitude <= 16.5694, ]
str(dades)

# Rango correcto de long / lat:
min(dades$latitude)
max(dades$latitude)
min(dades$longitude)
max(dades$longitude)

# ------------------------------
# OBJETOS ESPACIALES
# ------------------------------
y_puro <- unique(ppp(dades$longitude, dades$latitude, xrange=c(min(dades$longitude), max(dades$longitude)), yrange=c(min(dades$latitude), max(dades$latitude))))

# Objetos con marcas numéricas (como el 'y2' del script)
y_price   <- unique(ppp(dades$longitude, dades$latitude, xrange=c(min(dades$longitude), max(dades$longitude)), yrange=c(min(dades$latitude), max(dades$latitude)), marks = dades$price))
y_reviews <- unique(ppp(dades$longitude, dades$latitude, xrange=c(min(dades$longitude), max(dades$longitude)), yrange=c(min(dades$latitude), max(dades$latitude)), marks = dades$number_of_reviews))
y_avail   <- unique(ppp(dades$longitude, dades$latitude, xrange=c(min(dades$longitude), max(dades$longitude)), yrange=c(min(dades$latitude), max(dades$latitude)), marks = dades$availability_365))
y_rating  <- unique(ppp(dades$longitude, dades$latitude, xrange=c(min(dades$longitude), max(dades$longitude)), yrange=c(min(dades$latitude), max(dades$latitude)), marks = dades$review_scores_rating))
y_acc     <- unique(ppp(dades$longitude, dades$latitude, xrange=c(min(dades$longitude), max(dades$longitude)), yrange=c(min(dades$latitude), max(dades$latitude)), marks = dades$accommodates))
y_room    <- unique(ppp(dades$longitude, dades$latitude, xrange=c(min(dades$longitude), max(dades$longitude)), yrange=c(min(dades$latitude), max(dades$latitude)), marks = dades$room_type))
y_gender  <- unique(ppp(dades$longitude, dades$latitude, xrange=c(min(dades$longitude), max(dades$longitude)), yrange=c(min(dades$latitude), max(dades$latitude)), marks = dades$genero))


# ------------------------------
# GRAFICO DE DISTRIBUCION
# ------------------------------
plot(dades$longitude, dades$latitude, main="Distribució dels Airbnb") # Bàsic de les coordenades
plot(y_gender, cols = c("company" = "brown", "female" = "purple", "male" = "blue", "unknown" = "grey"), cex = 0.5, main = "Distribució en funció del gènere de l'amfitrió")
plot(y_price, markscale = 0.000005, main = "Mapa de bombolles per preu")
plot(y_room, cols = c("Entire home/apt" = "red", "Private room" = "blue", "Shared room" = "green", "Hotel room" = "orange"), cex = 0.5, main = "Distribució segons el tipus d'habitació")
plot(y_acc, cols = c("petit" = "red", "mitja" = "blue", "gran" = "green", "gegant" = "orange"), cex = 0.5, main = "Distribució segons la capacitat d'allotjament")

# ------------------------------
# GRAFICO DE DENSIDAD
# ------------------------------
#  Aglomeracion
plot(density(y_puro),main="Densitat d'aglomeració (sigma per defecte)")
plot(density(y_puro, sigma=0.005),main="Densitat d'aglomeració (sigma=0.005)")
plot(density(y_puro, sigma=0.005),main="Densitat + Topogràfic")
contour(density(y_puro, sigma=0.005),add=TRUE)

#  Aglomeracion (ponderado por el precio)
plot(density(y_price,weights = marks(y_price),sigma=0.005),main="Densitat influenciada pel preu")
contour(density(y_price,weights = marks(y_price),sigma=0.005),add=TRUE)

plot(density(y_rating,weights = marks(y_rating),sigma=0.005),main="Densitat influenciada pel rating")
plot(density(y_rating,weights = marks(y_rating),sigma=0.005),main="Densitat + Topogràfic (Rating)")
contour(density(y_rating,weights = marks(y_rating),sigma=0.005),add=TRUE)


#  Tipo de habitación
div_room <- split(y_room)
dens_room <- density(div_room, sigma = 0.005)
plot(dens_room, equal.ribbon = TRUE, main="Densitat del tipus de Airbnb")

#  Genero
div_gender <- split(y_gender)
dens_gender <- density(div_gender, sigma = 0.005)
plot(dens_gender, equal.ribbon = TRUE, main="Densitat del Genero (hosts)")

table(dades$genero)

# --------------------------
# MAPA DE SUPERPOSICION
# --------------------------
# Bounding Box exactamente igual al q defini anteriormente
mi_bbox <- c(min(dades$longitude), min(dades$latitude), 
             max(dades$longitude), max(dades$latitude))

# Calles de Vienna para superponerlas luego en el grafico
calles <- opq(bbox = mi_bbox) |>
  add_osm_feature(key = "highway", 
                  value = c("primary", "secondary", "tertiary", "residential")) |>
  osmdata_sf()

# Barrios de vienna
barrios <- opq(bbox = mi_bbox) |>
  add_osm_feature(key = "admin_level", value = "9") |>  
  osmdata_sf()

# Centroides de los barrios para luego mostrar el nombre de los barrios
centroides <- barrios$osm_multipolygons %>%
  st_centroid() %>%
  mutate(
    lon = st_coordinates(.)[,1],
    lat = st_coordinates(.)[,2])

# Densidad del objeto espacial definido anteriormente, para pasarlo a un dataset
df_dens <- as.data.frame(density(y_puro, sigma = 0.005))
pal <- spatstat.geom::default.image.colours()

# GRAFICO SUPERPUESTO
ggplot() +
  # Capas de Densidad y Contorno
  geom_raster(data = df_dens, aes(x = x, y = y, fill = value), alpha = 0.9) +
  scale_fill_gradientn(colours = pal, name = "Densitat") +
  geom_contour(data = df_dens, aes(x = x, y = y, z = value), color = "white", linewidth = 0.5, alpha = 0.3) +
  
  # Capas Geográficas (Calles, Barrios y Textos)
  geom_sf(data = calles$osm_lines, color = "white", linewidth = 0.12, alpha = 0.4) +
  geom_sf(data = barrios$osm_multipolygons, fill = NA, color = "grey75", linewidth = 0.25) +
  geom_text(data = centroides, aes(x = lon, y = lat, label = name), size = 2.5, color = "white", fontface = "bold", check_overlap = TRUE) +
  
  # Ajustes de Lienzo, Textos y Estilo
  coord_sf(xlim = range(dades$longitude), ylim = range(dades$latitude), expand = FALSE) +
  labs(title = "Densitat d'aglomeració Airbnb - Viena", x = "Longitud", y = "Latitud") +
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = pal[1], color = NA),
    panel.grid.major = element_line(color = "white", linewidth = 0.05, linetype = "dashed"),
    panel.grid.minor = element_blank()
  )


# ----------------------------------
# ANÁLISIS GEOTEMPORAL ACUMULATIVO
# ----------------------------------
dades_temp <- dades
dades_temp$año <- year(as.Date(dades_temp$first_review))
dades_temp <- dades_temp[!is.na(dades_temp$año), ]

lim_x <- range(dades$longitude)
lim_y <- range(dades$latitude)

cortes <- c(2015, 2017, 2019, 2021, 2023, 2025) # Para definir los graficos

df_rejilla <- data.frame()

# queremos un dataset (rejilla) q tenga los 6 subdatasets (para cada periodo), donde cada uno
# tenga latitud - longitud - valor_densidad

for(i in 1:length(cortes)) {
  dat_sub <- dades_temp[dades_temp$año <= cortes[i], ] #OBSERVACIONES cuyo año<=Corte
  # definimos el objeto espacial y guardamos el valor de la densidad en el dataset
  y_sub <- unique(ppp(dat_sub$longitude, dat_sub$latitude, xrange = lim_x, yrange = lim_y))
  df_sub <- as.data.frame(density(y_sub, sigma = 0.005))
  df_sub$Periodo <- paste("2010 -", cortes[i])
  df_rejilla <- rbind(df_rejilla, df_sub)}

df_rejilla$Periodo <- factor(df_rejilla$Periodo, levels = paste("2010 -", cortes))

# grafico q tenga todas las capas [calles; barrios; densidad; años etc]
ggplot() +
  geom_raster(data = df_rejilla, aes(x = x, y = y, fill = value), alpha = 0.9) +
  geom_contour(data = df_rejilla, aes(x = x, y = y, z = value), color = "white", linewidth = 0.2, alpha = 0.25) +
  geom_sf(data = calles$osm_lines, color = "white", linewidth = 0.07, alpha = 0.35) +
  geom_sf(data = barrios$osm_multipolygons, fill = NA, color = "grey75", linewidth = 0.18 ) +
  geom_text(data = centroides, aes(x = lon, y = lat, label = name), size = 1.6, color = "white", fontface = "bold", check_overlap = TRUE) +
  facet_wrap(~Periodo, ncol = 3) +
  coord_sf(xlim = lim_x, ylim = lim_y, expand = FALSE) +
  scale_fill_gradientn(colours = pal, limits = range(df_rejilla$value), name = "Densitat") +
  labs(title = "Evolució de Airbnb a Viena", x = "Longitud", y = "Latitud") +
  theme_minimal() +
  theme(panel.background = element_rect(fill = pal[1], color = NA), panel.grid.minor = element_blank(), 
        plot.title = element_text(face = "bold", hjust = 0.5), strip.background = element_rect(fill = "grey90"), strip.text = element_text(face = "bold"))

# ----------------------------------
# ANÁLISIS GEOTEMPORAL POR PERIODOS
# ----------------------------------
cortes <- list(c(2010,2015), c(2016,2017), c(2018,2019), c(2020,2021), c(2022,2023), c(2024,2025))
# defino vector para cada periodo ya q luego sera acceder a pares de indices para filtrar las observaciones

nombres <- c("2010 - 2015","2016 - 2017","2018 - 2019","2020 - 2021","2022 - 2023","2024 - 2025")
df_rejilla <- data.frame()

for(i in 1:length(cortes)) {
  # cogemos los aribnb q estan EN ESE PERIODO
  dat_sub <- dades_temp[dades_temp$año >= cortes[[i]][1] & dades_temp$año <= cortes[[i]][2], ]
  # creamos el subdataset con los valores de la densidad
  y_sub <- unique(ppp(dat_sub$longitude, dat_sub$latitude, xrange = lim_x, yrange = lim_y))
  df_sub <- as.data.frame(density(y_sub, sigma = 0.005))
  df_sub$Periodo <- nombres[i]
  df_rejilla <- rbind(df_rejilla, df_sub)
}

df_rejilla$Periodo <- factor(df_rejilla$Periodo, levels = nombres)

ggplot() +
  geom_raster(data = df_rejilla, aes(x = x, y = y, fill = value), alpha = 0.9) +
  geom_contour(data = df_rejilla, aes(x = x, y = y, z = value), color = "white", linewidth = 0.2, alpha = 0.25) +
  geom_sf(data = calles$osm_lines, color = "white", linewidth = 0.07, alpha = 0.35) +
  geom_sf(data = barrios$osm_multipolygons, fill = NA, color = "grey75", linewidth = 0.18) +
  geom_text(data = centroides, aes(x = lon, y = lat, label = name), size = 1.6, color = "white", fontface = "bold", check_overlap = TRUE) +
  facet_wrap(~Periodo, ncol = 3) +
  coord_sf(xlim = lim_x, ylim = lim_y, expand = FALSE) +
  scale_fill_gradientn(colours = pal, limits = range(df_rejilla$value), name = "Densitat") +
  labs(title = "Evolució de Airbnb a Viena", x = "Longitud", y = "Latitud") +
  theme_minimal() +
  theme(panel.background = element_rect(fill = pal[1], color = NA), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", hjust = 0.5), strip.background = element_rect(fill = "grey90"),
        strip.text = element_text(face = "bold"))

# ------------------------------
# GRAFICO DE CUADRICULA
# ------------------------------
Q_puro0 <- quadratcount(y_puro, nx = 5, ny = 5)

# Gráfico de los puntos superpuestos por las cuadrículas y sus números
plot(intensity(Q_puro0, image = TRUE),main = "Mapa de Calor per quadrants (5 x 5)")
plot(Q_puro0, add = TRUE)

Q_puro <- quadratcount(y_puro, nx = 10, ny = 10)
# Gráfico de los puntos superpuestos por las cuadrículas y sus números
plot(intensity(Q_puro, image = TRUE),main = "Mapa de Calor per quadrants (10 x 10)")
plot(Q_puro, add = TRUE)

Q_puro2 <- quadratcount(y_puro, nx = 15, ny = 15)

# Gráfico de los puntos superpuestos por las cuadrículas y sus números
plot(intensity(Q_puro2, image = TRUE),main = "Mapa de Calor per quadrants (15 x 15)")
plot(Q_puro2, add = TRUE)

# Q_entire <- quadratcount(div_room$"Entire home/apt", nx = 15, ny = 15)
# plot(intensity(Q_entire, image = TRUE), main = "Intensidad: Solo Apartamentos Enteros")
# plot(Q_entire, add = TRUE)

# ------------------------------
# GRAFICO DE 3D
# ------------------------------
densidad_viena <- density(y_puro, sigma = 0.005)

title_general <- "Aglomeració de Airbnb en 3D"

par(mfrow = c(1,4), oma = c(0,0,4,0))

# Gràfics
persp(densidad_viena, theta = 60, phi = 30, col = "lightblue")
persp(densidad_viena, theta = 30, phi = 30, col = "lightblue")
persp(densidad_viena, theta = 10, phi = 30, col = "lightblue")
persp(densidad_viena, theta = 0,  phi = 50, col = "lightblue")

mtext(title_general,outer = TRUE,cex = 1.5,line = 1)
par(mfrow = c(1,1))


# Los dos objetos: Z = aglomeración, Color = precio
dens_aglom <- density(y_puro,  sigma = 0.005)
dens_price <- density(y_price, weights = marks(y_price), sigma = 0.005)

# Convertir a matrices
mat_z     <- as.matrix(dens_aglom)
mat_price <- as.matrix(dens_price)

# Normalizar precio entre 0 y 1
mat_price_norm <- (mat_price - min(mat_price)) / (max(mat_price) - min(mat_price))

# Paleta azul→rosa→naranja→amarillo (igual que los otros gráficos)
pal     <- colorRampPalette(c("#00008B", "#4B0082", "#C71585", "#FF6500", "#FFD700"))
n_col   <- 100
cols_vec <- pal(n_col)

# persp necesita una matriz de tamaño (nx-1) x (ny-1)
# tomamos el promedio de las 4 esquinas de cada celda
nx <- nrow(mat_z)
ny <- ncol(mat_z)
col_matrix <- matrix(NA, nrow = nx-1, ncol = ny-1)

for(i in 1:(nx-1)) {
  for(j in 1:(ny-1)) {
    avg_val         <- mean(mat_price_norm[i:(i+1), j:(j+1)])
    col_matrix[i,j] <- cols_vec[max(1, ceiling(avg_val * n_col))]
  }
}

# Gráfico 3D: altura = aglomeración, color = precio
par(mfrow=c(1,1))
persp(dens_aglom,
      theta = 30, phi = 30,
      col   = col_matrix,
      main  = "3D Aglomeració + Preu\n(theta=30)",
      zlab  = "Densitat",
      shade = 0.3)


