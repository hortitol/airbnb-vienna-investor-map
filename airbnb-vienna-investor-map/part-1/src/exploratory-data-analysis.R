# ==============================================================================
#                      PREPROCESSING: Descriptiva Automàtica
# Author(s):     Sergi Ramírez i Dante Conti
#                        IDEAI (c)
# Date:               08 Febrer 2025
# Description:   Aquest script permet la descripció de la base de dades
#
#
# ******    https://ramia-lab.github.io/AdvancedModelling/ *************
# ==============================================================================


####### Guidelines AED ##############
####    Link AED (EDA --> Exploratory Data Analysis)
## *** https://ramia-lab.github.io/MLforEducation/material/Preprocessing/Preprocessing.html 


##### Código ########################


# Carreguem les llibreries =====================================================
library(visdat)
library(inspectdf)
library(skimr)
library(tidyverse)
library(naniar)
library(corrplot)
library(dplyr)
library(tidyr)
library(ggplot2)
# Carreguem les bases de dades =================================================
dades <- read.csv("listings.csv")
str(dades)

# Paquete Skim  ================================================================
## Podem visualitzar un descriptiu de les dades 
skim(dades)

# Visualitzem exclusivament les variables numériques
options(tibble.print_max = Inf)
skim(dades) %>% yank("numeric")

skim(dades) %>% yank("character")
# Paquete Vis_  ================================================================
vis_miss(dades, warn_large_data = FALSE)

## MATRIU CORRELACIONS
mat <- dades %>% 
  select(where(is.numeric)) %>% 
  cor(use = "pairwise.complete.obs")

corrplot(
  mat,
  method = "color",
  type = "full",        # matriz cuadrada
  order = "hclust",
  tl.cex = 0.6,         # tamaño texto
  tl.srt = 45,          # rotación
  tl.col = "black"      # texto en negro
)

library(tidyverse)

cor_pairs <- as.data.frame(as.table(mat)) %>%
  filter(Var1 != Var2) %>%
  mutate(abs_corr = abs(Freq)) %>%
  filter(abs_corr > 0.8) %>%
  # Crear un par ordenado alfabéticamente
  mutate(pair = pmap_chr(list(Var1, Var2), ~ paste(sort(c(..1, ..2)), collapse = " <-> "))) %>%
  distinct(pair, .keep_all = TRUE) %>%  # eliminar duplicados
  arrange(desc(abs_corr))

# Mostrar los pares únicos
cor_pairs %>% select(pair, abs_corr)


# Inspectdf ====================================================================
## Tipus de dades
inspect_types(dades) %>% show_plot()

## Utilització de la memoria
inspect_mem(dades) %>% show_plot()


## Comprovem la distribució de les variables 
dades %>% 
  select(where(is.numeric)) %>% 
  select(1:12) %>% 
  inspect_num() %>% 
  show_plot()

## check categorical variable distribution
inspect_imb(dades) %>% show_plot()


## similiar to inspect_imb, but for all levels
inspect_cat(dades) %>% show_plot()

inspect_cor(dades) %>% show_plot()

# dataReporter (antiguo dataMaid) ==============================================
library("dataReporter")
dataReporter::makeDataReport(dades, output = "html", file = "C:/Users/DanteConti/Desktop/Lab1/report.Rmd")
dataReporter::makeCodebook(data = dades, file = "C:/Users/DanteConti/Desktop/Lab1/codebook.Rmd")

# DataExplorer =================================================================
library(DataExplorer)
introduce(dades)
plot_intro(dades)
plot_missing(dades)
plot_bar(dades)
plot_bar(dades, by = "Gender")
plot_histogram(dades)
plot_correlation(na.omit(dades), maxcat = 5L)

# SmartEDA =================================================================
library("SmartEDA")
## Overview of the data
ExpData(data = dades,type = 1)

## structure of the data    
ExpData(data = dades,type = 2)

# Summary of numerical variables................................................
## Summary statistics by – overall
ExpNumStat(dades,by="A",gp=NULL,Qnt=seq(0,1,0.1),MesofShape=2,Outlier=TRUE,round=2)

## Summary statistics by – overall with correlation 
ExpNumStat(
  dades,
  by = "A",
  gp = "room_type",
  Qnt = seq(0,1,0.1),
  MesofShape = 1,
  Outlier = TRUE,
  round = 2
)

## Summary statistics by – category
ExpNumStat(
  dades,
  by = "GA",
  gp = "host_is_superhost",
  Qnt = seq(0,1,0.1),
  MesofShape = 2,
  Outlier = TRUE,
  round = 2
)

# Graphical representation of all numeric features .............................
## Generate Boxplot by category
ExpNumViz(
  dades,
  target = "room_type",  # grupo para el boxplot
  type = 2,
  nlim = 25
)
## Generate Density plot
ExpNumViz(
  dades,
  target = NULL,        # todas las variables numéricas
  type = 3,
  nlim = 25
)
## Generate Scatter plot
dades$price_num <- as.numeric(gsub("[$,]", "", dades$price))

ExpNumViz(
  dades,
  target = "price_num",
  type = 3,
  nlim = 25
)

# Summary of Categorical variables .............................................
## Frequency or custom tables for categorical variables
ExpCTable(dades,Target=NULL,margin=1,clim=10,nlim=5,round=2,bin=NULL,per=T)
## Summary statistics of categorical variables
ExpCatStat(
  dades,
  Target = "room_type",
  result = "Stat",
  clim = 10,
  nlim = 5,
  Pclass = "Yes"
)
## Inforamtion value and Odds value

# Graphical representation of all categorical variables ........................
## column chart
ExpCatViz(
  dades,
  target = "room_type",
  fname = NULL,
  clim = 10,
  col = NULL,
  margin = 2,
  Page = c(2,1),
  sample = 2
)

## Stacked bar graph
ExpCatViz(
  dades,
  target = "room_type",
  fname = NULL,
  clim = 10,
  col = NULL,
  margin = 2,
  Page = c(2,1),
  sample = 2
)

# Variable importance based on Information value ...............................
ExpCatStat(
  dades,
  Target = "room_type",
  result = "Stat",
  clim = 10,
  nlim = 5,
  bins = 10,
  Pclass = "Yes",
  plot = TRUE,
  top = 10,
  Round = 2
)

# Bibliografia =================================================================
### https://www.analyticsvidhya.com/blog/2022/10/three-r-libraries-for-automated-eda/
### https://cran.r-project.org/web/packages/dlookr/vignettes/EDA.html
### https://cran.r-project.org/web/packages/DataExplorer/vignettes/dataexplorer-intro.html
### https://daya6489.github.io/SmartEDA/


# GRAFICS ADDICIONALS
# BOXPLOTS
vars_boxplot <- dades %>%
  select(price, accommodates, bedrooms, bathrooms, minimum_nights) %>%
  mutate(
    price = as.numeric(gsub("[$,]", "", price)),  # quitar $ y , y convertir a num
    minimum_nights = as.numeric(minimum_nights)
  )


vars_long <- vars_boxplot %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  )


labels_map <- c(
  price = "Price",
  accommodates = "Accommodates",
  bedrooms = "Bedrooms",
  bathrooms = "Bathrooms",
  minimum_nights = "Minimum nights"
)


ggplot(vars_long, aes(x = "", y = value)) +
  geom_boxplot(outlier.color = "red", fill = "skyblue") +
  facet_wrap(~variable, scales = "free_y", nrow = 1, labeller = labeller(variable = labels_map)) +
  labs(
    title = "Distribució de les principals variables numèriques",
    x = "",
    y = "Valor"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

vars_num <- c(
  "accommodates",
  "bathrooms",
  "bedrooms",
  "beds",
  "minimum_nights",
  "maximum_nights",
  "availability_365",
  "number_of_reviews",
  "reviews_per_month",
  "review_scores_rating",
  "estimated_revenue_l365d"
)

vars_cat <- c(
  "room_type",
  "property_type",
  "neighbourhood_cleansed",
  "host_response_time",
  "host_is_superhost",
  "host_identity_verified",
  "instant_bookable",
  "has_availability",
  "host_has_profile_pic",
  "source",
  "bathrooms_text",
  "host_location"
)


dades_long <- dades %>%
  select(all_of(vars_num)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "valor")

# Graficamos todos juntos
ggplot(dades_long, aes(x = valor)) +
  geom_histogram(bins = 30) +
  facet_wrap(~variable, scales = "free") +
  theme_minimal()

dades_long_cat <- dades %>%
  select(all_of(vars_cat)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "valor") %>%
  mutate(valor = droplevels(as.factor(valor)))

dades_long_cat <- dades_long_cat %>%
  mutate(valor = recode(valor, "f" = "False", "t" = "True"))

ggplot(dades_long_cat, aes(x = valor)) +
  geom_bar(fill = "#404080") +
  facet_wrap(~variable, scales = "free") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Distribució de les variables categòriques", x = "", y = "Comptes")

# BIVARIANT
scatter_pairs <- data.frame(
  x = c("accommodates", "bathrooms", "bedrooms", "beds", "minimum_nights", "maximum_nights",
        "availability_365", "number_of_reviews", "reviews_per_month", "review_scores_rating",
        "estimated_revenue_l365d", "price_num"),
  y = c("price_num", "price_num", "price_num", "price_num", "price_num", "price_num",
        "number_of_reviews", "reviews_per_month", "review_scores_rating", "estimated_revenue_l365d",
        "availability_365", "accommodates")
)

# Creamos un dataframe largo con todos los pares, pero guardando nombres de ejes
scatter_data <- lapply(1:nrow(scatter_pairs), function(i) {
  dades %>% 
    select(all_of(c(scatter_pairs$x[i], scatter_pairs$y[i]))) %>%
    rename(x_val = scatter_pairs$x[i], y_val = scatter_pairs$y[i]) %>%
    mutate(x_label = scatter_pairs$x[i],
           y_label = scatter_pairs$y[i],
           pair_id = i)  # identificador de panel
}) %>%
  bind_rows()

# Scatterplots en un único gráfico con nombres de ejes correctos
ggplot(scatter_data, aes(x = x_val, y = y_val)) +
  geom_point(alpha = 0.5, color = "#404080") +
  facet_wrap(~pair_id, scales = "free",
             labeller = labeller(pair_id = function(id) {
               idx <- as.numeric(id)
               paste0(scatter_pairs$x[idx], " vs ", scatter_pairs$y[idx])
             })) +
  theme_minimal() +
  labs(title = "Scatterplots d'algunes variables numèriques",
       x = "Valor de la variable X",
       y = "Valor de la variable Y") +
  theme(strip.text = element_text(size = 10))

# Limpiamos vacíos en las variables usadas
dades_clean <- dades %>%
  filter(host_is_superhost != "" & !is.na(host_is_superhost),
         instant_bookable != "" & !is.na(instant_bookable))

# BIPLOTS CATEGORICA vs CATEGORICA
plot_data <- bind_rows(
  
  dades_clean %>%
    mutate(variable = "Superhost") %>%
    select(room_type, fill = host_is_superhost, variable),
  
  dades_clean %>%
    mutate(variable = "Instant Bookable") %>%
    select(room_type, fill = instant_bookable, variable)
)

# Gráfico combinado
ggplot(plot_data, aes(x = room_type, fill = fill)) +
  geom_bar(position = "fill") +
  facet_wrap(~variable) +
  labs(
    y = "Proporció",
    x = "Tipus d'allotjament",
    fill = "Categoria",
    title = "Barplots d'algunes variables categòriques"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# BIPLOTS CATEGORICA vs NUMERICA
dades_box <- dades %>%
  mutate(
    price = as.numeric(gsub("[$,]", "", price))
  ) %>%
  filter(
    !is.na(price),
    host_is_superhost != "" & !is.na(host_is_superhost),
    room_type != "" & !is.na(room_type)
  )

# Dataset en format llarg per facetes
box_data <- bind_rows(
  
  dades_box %>%
    mutate(variable = "Price vs Room Type") %>%
    select(group = room_type, value = price, variable),
  
  dades_box %>%
    mutate(variable = "Price vs Superhost") %>%
    select(group = host_is_superhost, value = price, variable)
)

# Boxplots combinados
ggplot(box_data, aes(x = group, y = value)) +
  geom_boxplot(fill = "skyblue", outlier.color = "red") +
  facet_wrap(~variable, scales = "free_x") +
  labs(
    x = "",
    y = "Price (€)",
    title = "Boxplots de variables mixtes"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



# ----------------------------------------------------
# analisis despues de preprocesar la BD
# ----------------------------------------------------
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
  "amenities_tier",
  "calculated_host_listings_count_entire_homes",
  "availability_30"
)

# Solo convertimos las que existen en el df
vars_cat <- intersect(vars_cat, colnames(df))

df[vars_cat] <- lapply(df[vars_cat], as.factor)

# Variables numéricas: el resto (que no sean factor ni carácter)
vars_num <- colnames(df)[sapply(df, is.numeric)]
ncol(df)

mat_df <- df %>% 
  select(where(is.numeric)) %>% 
  cor()   # ja no cal use = "pairwise.complete.obs"

corrplot(
  mat_df,
  method = "color",
  type = "full",
  order = "hclust",
  tl.cex = 0.6,
  tl.srt = 45,
  tl.col = "black"
)

cor_max <- as.data.frame(as.table(mat_df)) %>%
  filter(Var1 != Var2) %>%
  mutate(abs_corr = abs(Freq)) %>%
  arrange(desc(abs_corr)) %>%
  slice(1)

# Mostramos resultado
cor_max

# MISSINGS (HAURIA DE SORTIR 0 PQ S'HAN IMPUTAT)
vis_miss(df, warn_large_data = FALSE)

# BOXPLOTS
vars_boxplot <- df %>%
  select(price, accommodates, bedrooms, bathrooms_qty, minimum_nights) %>%
  mutate(
    price = as.numeric(gsub("[$,]", "", price)),  # quitar $ y , y convertir a num
    minimum_nights = as.numeric(minimum_nights)
  )

# Formato largo para ggplot
vars_long <- vars_boxplot %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  )

# Etiquetas claras
labels_map <- c(
  price = "Price",
  accommodates = "Accommodates",
  bedrooms = "Bedrooms",
  bathrooms = "Bathrooms",
  minimum_nights = "Minimum nights"
)

# Boxplots separados en un mismo gráfico
ggplot(vars_long, aes(x = "", y = value)) +
  geom_boxplot(outlier.color = "red", fill = "skyblue") +
  facet_wrap(~variable, scales = "free_y", nrow = 1, labeller = labeller(variable = labels_map)) +
  labs(
    title = "Distribució de les principals variables numèriques",
    x = "",
    y = "Valor"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

vars_num <- c(
  "accommodates",
  "bathrooms_qty",
  "bedrooms",
  "beds",
  "minimum_nights",
  "maximum_nights",
  "availability_365",
  "number_of_reviews",
  "reviews_per_month",
  "review_scores_rating",
  "estimated_revenue_l365d"
)

vars_cat <- c(
  "room_type",
  "property_type",
  "host_response_time",
  "host_is_superhost",
  "instant_bookable",
  "host_location"
)

dades_long <- df %>%
  select(all_of(vars_num)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "valor")

# Graficamos todos juntos
ggplot(dades_long, aes(x = valor)) +
  geom_histogram(bins = 30) +
  facet_wrap(~variable, scales = "free") +
  theme_minimal()

dades_long_cat <- df %>%
  select(all_of(vars_cat)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "valor") %>%
  mutate(valor = droplevels(as.factor(valor)))

dades_long_cat <- dades_long_cat %>%
  mutate(valor = recode(valor, "f" = "False", "t" = "True"))

ggplot(dades_long_cat, aes(x = valor)) +
  geom_bar(fill = "#404080") +
  facet_wrap(~variable, scales = "free") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Distribució de les variables categòriques", x = "", y = "Comptes")

