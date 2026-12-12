################################################################################
## FASE 1: PREPARACIÓN DE DATOS 
################################################################################
library(tm)
library(topicmodels)
library(tidytext)
library(dplyr)
library(tidyr)
library(ggplot2)
library(RColorBrewer)
library(wordcloud)
library(ldatuning)

# 1. Cargar datos limpios
reviews_clean <- read.csv("reviews_cleaned_def_5.csv", stringsAsFactors = FALSE)

# 2. Crear Corpus
reviews_corpus <- VCorpus(
  VectorSource(reviews_clean$combined_review),
  readerControl = list(reader = readPlain, language = "en")
)

# Eliminar "Stopwords de Airbnb" que afectan al análisis
airbnb_stops <- c("very","christina")
reviews_corpus <- tm_map(reviews_corpus, removeWords, airbnb_stops)
reviews_corpus <- tm_map(reviews_corpus, stripWhitespace)

# 3. Crear Matriz Documento-Término (DTM) descartando palabras raras (< 5 docs)
dtm_raw <- DocumentTermMatrix(
  reviews_corpus,
  control = list(bounds = list(global = c(5, Inf)))
)

# 4. Limpiar documentos que hayan quedado vacíos tras el filtrado del DTM
sel_idx <- slam::row_sums(dtm_raw) > 0
dtm_raw <- dtm_raw[sel_idx, ]
reviews_clean <- reviews_clean[sel_idx, ]

# 5. Asignar nombres de filas (listing_id) para trazar los resultados luego
rownames(dtm_raw) <- reviews_clean$listing_id

################################################################################
## FASE 2: MODELADO LDA
################################################################################

# OPTIMIZACIÓN DEL NÚMERO DE TÓPICOS (K)
# Nota: Esto tiene un coste computacional alto. Descomentarlo para ejecutar.
result <- ldatuning::FindTopicsNumber(
  dtm_raw,
  topics = seq(from = 2, to = 20, by = 2),
  metrics = c("CaoJuan2009", "Deveaud2014"),
  method = "Gibbs",
  control = list(seed = 77),
  verbose = TRUE)
FindTopicsNumber_plot(result)

# Definimos el número de tópicos según los resultados de ldatuning
K <- 4 

# ENTRENAMIENTO DEL MODELO LDA
set.seed(9161)
topicModel <- LDA(dtm_raw, k = K, method = "Gibbs", control = list(iter = 4000, verbose = 25, alpha = 0.2))
tmResult <- posterior(topicModel)

# EXTRACCIÓN DE RESULTADOS 
# Beta: Probabilidad de que una palabra pertenezca a un tópico
reviews_topics_beta <- tidy(topicModel, matrix = "beta")
beta <- tmResult$terms   # Probabilidades palabra-tópico

# Gamma (Theta): Probabilidad de que un documento (listing) trate sobre un tópico
reviews_documents_gamma <- tidy(topicModel, matrix = "gamma")
theta <- tmResult$topics # Probabilidades documento-tópico (Gamma)

################################################################################
## FASE 3: ANÁLISIS AVANZADO 
################################################################################

# 1. LOG-RATIO: ¿Qué palabras diferencian radicalmente el Tópico 3 del Tópico 1?
ap_topics <- tidy(topicModel, matrix = "beta")
beta_wide <- ap_topics %>%
  mutate(topic = paste0("topic", topic)) %>%
  pivot_wider(names_from = topic, values_from = beta) %>% 
  filter(topic3 > .001 | topic1 > .001) %>%
  mutate(log_ratio = log2(topic1 / topic3)) %>%
  arrange(desc(abs(log_ratio)))

print(head(beta_wide, 20)) # Palabras que más definen la diferencia entre T1 y T3
  # Si el valor es muy negativo significa que la palabra es muchísimo más frecuente 
  # en el Tópico 1 que en el 3.

# 2. INSPECCIÓN DE DOCUMENTOS ESPECÍFICOS
# Ver qué palabras reales tiene el documento con ID 'id_a_buscar'
id_a_buscar <- "1142488131049286784" # Sustituir por el ID a inspeccionar
tidy(dtm_raw) %>%
  filter(document == id_a_buscar) %>%
  arrange(desc(count))

# 3. FILTRADO POR UMBRAL Y GENERACIÓN DE TOP 5 POR TÓPICO
topicThreshold <- 0.65

# Función para contar, imprimir y extraer el Top 5
get_top_listings <- function(topic_num, threshold, theta_matrix) {
  # Cálculo de quiénes cumplen el umbral
  probabilidades <- theta_matrix[, topic_num]
  cumplen <- probabilidades >= threshold
  total_cumplen <- sum(cumplen)
  # Conteo total para contexto
  cat(paste0("Tópico ", topic_num, ": ", total_cumplen, " alojamientos superan el umbral del ", threshold*100, "%\n"))
  # Si hay resultados, se extrae el Top 5
  if(total_cumplen > 0) {
    df <- data.frame(
      listing_id = rownames(theta_matrix)[cumplen], 
      topic = paste("Tópico", topic_num),
      probability = probabilidades[cumplen],
      stringsAsFactors = FALSE)
    # Se ordena por pureza y se recorta al Top 5
    df <- df %>% 
      arrange(desc(probability)) %>% 
      slice_head(n = 5)
    return(df)
  } else {
    return(NULL)
  }
}
# Ejecución de la función para cada tópico
cat("--- RESUMEN DE DOMINANCIA POR TÓPICO ---\n")
lista_docs_relevantes <- bind_rows(
  lapply(1:K, function(i) get_top_listings(i, topicThreshold, theta))
)
# Limipieza de nombres de filas y print del ranking final
rownames(lista_docs_relevantes) <- NULL
cat("\n--- RANKING: TOP 5 MEJORES REPRESENTANTES POR TÓPICO ---\n")
print(lista_docs_relevantes)

# 4. VISUALIZACIÓN DE TOP PALABRAS (Beta)
top_terms <- ap_topics %>%
  group_by(topic) %>%
  slice_max(beta, n = 15) %>% 
  ungroup() %>%
  arrange(topic, -beta)
plot_top_terms <- top_terms %>%
  mutate(term = reorder_within(term, beta, topic)) %>%
  ggplot(aes(beta, term, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free") +
  scale_y_reordered() +
  labs(title = "Top 15 paraules per tòpic", x = "Probabilitat (Beta)", y = "Paraula")
print(plot_top_terms)

# 5. HEATMAP DE TÉRMINOS DE LOS TÓPICOS
# Se eligen las top 5 palabras de cada tópico para tener una lista representativa
top_terms_list <- ap_topics %>%
  group_by(topic) %>%
  slice_max(beta, n = 5) %>%
  pull(term) %>%
  unique()
# Creación de un heatmap
heatmap_data <- ap_topics %>%
  filter(term %in% top_terms_list)
ggplot(heatmap_data, aes(x = factor(topic), y = term, fill = beta)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "steelblue") +
  labs(title = "Comparación General: Distribución de palabras clave en los 4 tópicos",
       x = "Tópico", y = "Palabra")

# 6. RESUMEN DE TÓPICOS (Basado en las 5 palabras top)
top5termsPerTopic <- terms(topicModel, 5)
topicNames <- apply(top5termsPerTopic, 2, paste, collapse = " ")
print(topicNames)

# 7. COMPOSICIÓN DE TÓPICOS EN DOCUMENTOS 
mis_ids <- c("52413034","1142488131049286784","37439540")   # IDs reales a comparar
  # Se extraen las proporciones de tópicos usando los nombres de las filas (IDs)
  # Se usa 'drop = FALSE' para que R no cambie el formato si solo se elige uno
topicProportionExamples <- theta[mis_ids, , drop = FALSE]
# Preparación de los datos para el gráfico. Conversión a data.frame y se añade una columna con el ID
vizData <- data.frame(topicProportionExamples)
vizData$document <- rownames(topicProportionExamples)
vizDataFrame <- reshape2::melt(vizData, id.vars = "document") # Dataframe de formato ancho a largo
# Se plotea el gráfico
N <- length(mis_ids)

ggplot(vizDataFrame, aes(variable, value, fill = document)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  facet_wrap(~document, ncol = N) +
  labs(
    title = "Distribució de tòpics per ID d'allotjament (document)",
    x = "Tòpic", 
    y = "Proporció (0 a 1)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_blank(),       # Quita el nombre de la leyenda y la pone arriba
    strip.text = element_blank()          # Elimina los IDs redundantes de encima de cada gráfico
  ) +
  guides(fill = guide_legend(nrow = 1))  # Fuerza la leyenda a una sola fila


# 8. WORDCLOUDS DE LOS TÓPICOS
topicToViz <- 1 
top50terms <- sort(beta[topicToViz, ], decreasing = TRUE)[1:50]
wordcloud(names(top50terms), top50terms, random.order = FALSE, 
          colors = brewer.pal(8, "Dark2"))

topicToViz <- 2 
top50terms <- sort(beta[topicToViz, ], decreasing = TRUE)[1:50]
wordcloud(names(top50terms), top50terms, random.order = FALSE, 
          colors = brewer.pal(8, "Dark2"))

topicToViz <- 3 
top50terms <- sort(beta[topicToViz, ], decreasing = TRUE)[1:50]
wordcloud(names(top50terms), top50terms, random.order = FALSE, 
          colors = brewer.pal(8, "Dark2"))

topicToViz <- 4 
top50terms <- sort(beta[topicToViz, ], decreasing = TRUE)[1:50]
wordcloud(names(top50terms), top50terms, random.order = FALSE, 
          colors = brewer.pal(8, "Dark2"))
