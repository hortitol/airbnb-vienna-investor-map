# ==============================================================================
# Carreguem les llibreries
list.of.packages = c("dtw","tidyverse", "dendextend", "dtwclust")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages) > 0) {
  install.packages(new.packages)
}
lapply(list.of.packages, require, character.only = T)
rm(list.of.packages, new.packages)

library(dtw)
library(tidyverse)
library(dendextend)
library(dtwclust)

# ==============================================================================
# Carreguem la base de dades
dades <- read.csv('neighborhood_availability_daily.csv', header = TRUE)
str(dades)

# ==============================================================================
# Traiem la variable categòrica i la posem com a noms de files
rownames(dades) <- dades[, "neighbourhood_cleansed"]
dades[, "neighbourhood_cleansed"] <- NULL

# No hi hauria d'haver cap columna amb 0, però comprovem 
colSums(dades) == 0

# Tallem les dades fins el 28 de febrer de 2026. A partir d'aquesta data sabem 
# de forma segura que les dades són artificials.
dades <- dades[, 1:168]

# Revisió final
dim(dades)
summary(dades)

# ==============================================================================
# Calculem la distància DTW i visualizem la matriu de distàncies
summary(pr_DB)

distMatrix <- proxy::dist(dades, method = "DTW")
view(distMatrix)

# Generem i visualitzem el primer clústering JERÀRQUIC provant amb tots els mètodes
hcw <- hclust(distMatrix, method = "ward.D2")
hcc <- hclust(distMatrix, method = "complete")
hcs <- hclust(distMatrix, method = "single")
hca <- hclust(distMatrix, method = "average")
par(mfrow=c(2,2))
plot(hcw, hang = -1, cex = 0.6) 
plot(hcc, hang = -1, cex = 0.6) 
plot(hcs, hang = -1, cex = 0.6) 
plot(hca, hang = -1, cex = 0.6) 
par(mfrow=c(1,1))

# Mirem els coeficients cophenètics per veure com de "bons" són els dendrogrames
cor(distMatrix, cophenetic(hcw))
cor(distMatrix, cophenetic(hcc))
cor(distMatrix, cophenetic(hcs))
cor(distMatrix, cophenetic(hca))

# Mirant els dendrogrames i els seus coeficients, decidim treballar amb el del 
# mètode "Complete", ja que tot i que és semblant al "Ward.D", el seu coeficient
# cofenètic és lleugerament més gran. A més, veiem que sembla haver-hi 6 clústers
# diferenciats, pel que provem a tallar-lo en aquest nombre.

k <- 6
clusters <- cutree(hcc, k = k)

# ..............................................................................
# Visualitzem els 6 grups al dendrograma
dades %>% 
  proxy::dist(method = "DTW") %>% 
  hclust(method = "complete") %>% 
  as.dendrogram() -> dend

dend %>% set("branches_k_color", k = k) %>% plot()

# ------------------------------------------------------------------------------
# Calculem la distància del cosinus
similMatrix <- 1 - proxy::simil(dades, method = "cosine")

# Generem i visualitzem el segon clústering JERÀRQUIC provant amb tots els mètodes
hcw_cos <- hclust(similMatrix, method = "ward.D2")
hcc_cos <- hclust(similMatrix, method = "complete")
hcs_cos <- hclust(similMatrix, method = "single")
hca_cos <- hclust(similMatrix, method = "average")
par(mfrow=c(2,2))
plot(hcw_cos, hang = -1, cex = 0.6) 
plot(hcc_cos, hang = -1, cex = 0.6) 
plot(hcs_cos, hang = -1, cex = 0.6) 
plot(hca_cos, hang = -1, cex = 0.6) 
par(mfrow=c(1,1))

# Mirem els coeficients cophenètics per veure com de "bons" són els dendrogrames
cor(similMatrix, cophenetic(hcw_cos))
cor(similMatrix, cophenetic(hcc_cos))
cor(similMatrix, cophenetic(hcs_cos))
cor(similMatrix, cophenetic(hca_cos))

# S'observa que l'eix vertical té una escala extremadament petita en tots els dendrogrames, 
# el que indica que tots els barris són gairebé idèntics (hi ha molt poca diferència entre ells). Per tant
# la distància del cosinus (amb clústering jeràrquic) sembla NO ser útil per agrupar les nostres dades.

# ==============================================================================
# Generem el primer clústering PARTICIONAL provant amb la distància DTW i k-means (dba), i tallant
# en 6 grups com hem vist al jeràrquic, i en 4, 5 i 7 per veure quin és millor.
pc_DTW_km <- tsclust(dades, type = "partitional", k = 6, 
              distance = "dtw_basic", centroid = "dba", 
              seed = 3247, trace = TRUE,
              args = tsclust_args(dist = list(window.size = 20L)))
plot(pc_DTW_km)
pc_DTW_km@clusinfo
# Els clústers semblen NO agrupar correctament les sèries, per cap k=[4,5,6,7], ja que sempre hi ha clústers
# amb només una sèrie o dues i d'altres amb massa soroll.

# ------------------------------------------------------------------------------
# Generem el segon clústering PARTICIONAL provant amb la distància del cosinus i k-means (dba), i tallant
# en 6 grups com hem vist al jeràrquic, i en 4, 5 i 7 per veure quin és millor.
pc_cos_km <- tsclust(dades, type = "partitional", k = 4, 
                  distance = "cosine", centroid = "dba", 
                  seed = 3247, trace = TRUE,
                  args = tsclust_args(dist = list(window.size = 20L)))
# No convergeix amb les iteracions permeses, però com aquesta distància ja hem vist que no era molt
# representativa simplement no seguim provant.

# ------------------------------------------------------------------------------
# Generem el tercer clústering PARTICIONAL provant amb la distància DTW i pam, i tallant
# en 6 grups com hem vist al jeràrquic, i en 4, 5 i 7 per veure quin és millor.
pc_DTW_pam <- tsclust(dades, type = "partitional", k = 6, 
              distance = "dtw_basic", centroid = "pam", 
              seed = 3247, trace = TRUE,
              args = tsclust_args(dist = list(window.size = 20L)))
plot(pc_DTW_pam)
pc_DTW_pam@clusinfo
# Amb k=6 sembla que els resultats són correctes. Els compararem amb els del jeràrquic.

# ------------------------------------------------------------------------------
# Generem el quart clústering PARTICIONAL provant amb la distància del cosinus i pam, i tallant
# en 6 grups com hem vist al jeràrquic, i en 4, 5 i 7 per veure quin és millor.
pc_cos_pam <- tsclust(dades, type = "partitional", k = 7, 
                  distance = "cosine", centroid = "pam", 
                  seed = 3247, trace = TRUE,
                  args = tsclust_args(dist = list(window.size = 20L)))
plot(pc_cos_pam)
pc_cos_pam@clusinfo
# Tot i que en aquest cas sí convergeix, els clústers semblen NO agrupar correctament les sèries, 
# per cap k=[4,5,6,7], ja que hi ha clústers amb només una sèrie i els altres tenen massa soroll.

# ==============================================================================
# Per tant, clústerings que han donat els millors resultats han estat el jeràrquic amb distància DTW i 
# mètode "complete" i el particional amb la mateixa distància, pam i k=6.
# Pel jeràrquic, primer provem amb k menors [4,5] per veure quina crea clústers amb menys soroll i 
# classifica millor les sèries.

hc_k4 <- tsclust(dades, type = "hierarchical", k = 4L, 
              distance = "dtw", trace = TRUE,
              control = hierarchical_control(method = "complete"))
plot(hc_k4, type = "sc")
# Els clústers 1 i 2 semblen molt bons grups (tot i que massa grans), però el 3 i 4 tenen massa soroll 
# que potser es pot traduir en una altra partició. Provem amb k = 5.

hc_k5 <- tsclust(dades, type = "hierarchical", k = 5L, 
              distance = "dtw", trace = TRUE,
              control = hierarchical_control(method = "complete"))
plot(hc_k5, type = "sc")
# Veiem que els clústers 1 i 2 continuen sent bons (però massa grans). A més, el 5 ara només passa a tenir una sèrie, 
# tot i que mirant els altres mètodes, aquesta sempre la deixaven sola, pel que ho donem com a bona classificació. Però 
# el clúster 3 encara continua tenint massa soroll, ja que no ha canviat respecte k = 4. Tornem al k = 6.

hc_k6 <- tsclust(dades, type = "hierarchical", k = 6L, 
              distance = "dtw", trace = TRUE,
              control = hierarchical_control(method = "complete"))
plot(hc_k6, type = "sc")

# Finalment, en el cas del clustering jeràrquic, optem per k=6. Tot i que el clúster
# 4 continua mostrant un nivell elevat de soroll, interpretem que agrupa aquelles
# sèries que no presenten similitud clara amb la resta i que, per tant, l’algorisme no
# pot assignar de manera més específica. Pel que fa als altres clústers, encara que
# alguns tenen pocs elements, la distribució és més equilibrada i s’eviten
# agrupacions excessivament grans com passava anteriorment. A més, en provar
# k=7 no s’observa cap millora significativa, especialment perquè el problema del clúster
# 4 persisteix, de manera que, seguint el criteri de parsimònia, ens quedem amb k=6



# ==============================================================================
# Finalment, per escollir entre el clustering particional i jeràrquic anteriors amb k=6,
# comparem les distàncies intra-clúster mitjanes, que reflecteixen la compacitat de cada clúster.
# Per visualitzar aquesta comparació, representem les distribucions mitjançant boxplots.
# D’aquesta manera, podem identificar quin mètode genera clústers més compactes,és a dir, amb 
# observacions més similars, i, per tant, una millor classificació.
pc_DTW_km_k6 <- tsclust(dades, type = "partitional", k = 6, 
                    distance = "dtw_basic", centroid = "pam", 
                    seed = 3247, trace = TRUE,
                    args = tsclust_args(dist = list(window.size = 20L)))

plot(hc_k6, type = "sc")
plot(pc_DTW_km_k6, type = "sc")
hc_k6@clusinfo
pc_DTW_km_k6@clusinfo

# Guardem distàncies
dist_cluster_jer <- hc_k6@clusinfo[, "av_dist"]
dist_cluster_part <- pc_DTW_km_k6@clusinfo[, "av_dist"]

# Creem dataframe
df_distancias <- data.frame(
  Distancia = c(dist_cluster_jer, dist_cluster_part),
  Modelo = factor(rep(c("Jeràrquic", "Particional"), each = 6)) 
)

# Fem boxplots
par(mfrow=c(1,1))
boxplot(Distancia ~ Modelo, data = df_distancias,
        main = "Comparació de Distàncies Mitjanes per Clúster",
        ylab = "Distància Mitjana (avg_dist)",
        xlab = "Model de Clústering",
        col = c("lightblue", "lightcoral"))


# Ens quedem amb el mètode jeràrquic, ja que presenta, en general, distàncies intra-clúster més baixes 
# (mediana inferior al boxplot), cosa que indica clústers més compactes i, per tant, una millor cohesió 
# entre les sèries.

clust_def <- hc_k6
plot(clust_def)
clust_def@clusinfo 
plot(clust_def, type = "sc")

# ==============================================================================
# CREACIÓ DELS CENTROIDES DELS CLÚSTERS

  # Afegim una nova columna a cada sèrie per assignar el seu valor de clúster
  dades$cluster <- clust_def@cluster

  # Calculem els centroides de cada clúster de manera manual, fent la mitjana:
      # Creem una matriu buida per guardar els 6 centroides
      # Ha de tenir 6 files (una per centroide per cada clúster) i el mateix nombre de columnes(dates) que la BD original
      num_clusters <- 6
      centroides_mat <- matrix(NA, nrow = num_clusters, ncol = ncol(dades))
      colnames(centroides_mat) <- colnames(dades)
      rownames(centroides_mat) <- paste0("Centroide_Cluster_", 1:num_clusters)

      # Omplim la matriu calculant la mitjana de cada columna per a cada clúster
      for(i in 1:num_clusters) {
        # Filtrem les files que pertanyen al clúster i
        files_cluster <- dades[dades$cluster == i, ]
        
        # Si el clúster té files, calculem la mitjana
        if(nrow(files_cluster) > 0) {
          # colMeans amb na.rm = TRUE per ignorar els buits
          # apliquem as.matrix per assegurar que colMeans no s'emboliqui amb formats
          centroides_mat[i, ] <- colMeans(as.matrix(files_cluster), na.rm = TRUE)
        }
      }

  # Unim els centroides a la base de dades original, convertint a data.frame per mantenir l'estructura
  dades_ampliada <- rbind(dades, as.data.frame(centroides_mat))

# ==============================================================================
  # REPRESENTEM AQUESTS CENTROIDES VISUALMENT EN DOS GRÀFICS
  # Creem el format llarg per a les sèries individuals
  dades_long <- dades %>% 
    mutate(id = rownames(.), cluster = as.factor(cluster)) %>%
    pivot_longer(cols = -c(id, cluster), names_to = "Data", values_to = "Valor") %>%
    mutate(Data = as.Date(gsub("\\.", "-", sub("^X", "", Data)))) # Eliminem X inicial i convertim punts a guions
  
  # Creem el format llarg per als 6 centroides (mitjanes)
  centroides_plot_df <- as.data.frame(centroides_mat) %>%
    mutate(cluster = as.factor(1:num_clusters)) %>%
    pivot_longer(cols = -cluster, names_to = "Data", values_to = "Mitjana") %>%
    filter(Data != "cluster") %>%
    mutate(Data = as.Date(gsub("\\.", "-", sub("^X", "", Data)))) # Eliminem X inicial i convertim punts a guions
  
  # ------------------------------------------------------------------------------
  # Gràfic comparatiu de mitjanes; totes en un sol gràfic
  grafic_comparativa <- ggplot(centroides_plot_df, aes(x = Data, y = Mitjana, color = cluster, group = cluster)) +
    geom_line(linewidth = 1.2) +
    theme_minimal() +
    labs(title = "Comparativa dels 6 Centroides (Mitjanes)",
         subtitle = "Evolució de la mitjana de disponibilitat per cada grup",
         x = "Temps (t)", y = "Disponibilitat Mitjana per Clúster",
         color = "Clúster") +
    scale_x_date(date_breaks = "1 month", date_labels = "%b %Y") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    scale_color_brewer(palette = "Set2")
  
  print(grafic_comparativa)
  
  # ------------------------------------------------------------------------------
  # Gràfic amb les sèries individuals de colors i la mitjana (centroides) negra.
  grafic_detallat <- ggplot() +
    # Sèries individuals de cada barri amb colors
    geom_line(data = dades_long, aes(x = Data, y = Valor, group = id, color = id), 
              alpha = 0.6, linewidth = 0.5) +
    
    # La mitjana calculada manualment en negre gruixut
    geom_line(data = centroides_plot_df, aes(x = Data, y = Mitjana, group = cluster), 
              color = "black", linewidth = 1) +
    
    # Un quadre per cada clúster
    facet_wrap(~cluster, scales = "free_y") +
    theme_bw() +
    labs(title = "Clústers Finals: Barris (colors) vs Mitjana (negre)",
         x = "Temps (t)", y = "Valor de Disponibilitat") +
    theme(axis.text.x = element_blank(),
          legend.position = "none", # Treiem la llegenda perquè hi ha massa barris
          strip.background = element_rect(fill = "grey95"),
          strip.text = element_text(face = "bold"))
  
  print(grafic_detallat)