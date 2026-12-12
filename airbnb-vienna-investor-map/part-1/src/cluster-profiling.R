###############################################################################
# Profiling
#
#--------------------------------------
# Concepts as studied in ME course
#--------------------------------------
#
# 
################################################################################

rm(list=ls()) # remove objects in memory

################################################################################
# Load packages
################################################################################
library(DataExplorer)
library(dendextend)    
library(NbClust)      # number of clusters
library(fpc)          # cluster.stats
library(cluster)
library(ggpubr)       # ggarrange
library(FactoMineR)   # catdes
library(modeest)
library(psych)        # describeBy
library(dplyr)

################################################################################
# Read data
################################################################################
d <- read.csv(
  "df_clustering_limpio.csv",
  sep      = ",",
  fileEncoding = "latin1",   # maneja ä ö ü ß ñ etc.
  stringsAsFactors = FALSE
)

# Variable type
tipos <- sapply(d, class)
var_Num <- names(tipos)[which(tipos %in% c("integer", "numeric"))]
var_Cat <- names(tipos)[which(tipos %in% c("factor", "character"))]
str(d)
for(vC in var_Cat){d[, vC] <- as.factor(d[, vC])}
d$cluster <- as.factor(d$cluster)

#################################################################################
# Clustering with mixed data
#################################################################################

# ==============================================================================
# Profiling
# ==============================================================================

################################################################################
# STAGE 1: VARIABLE SIGNIFICANCE
################################################################################

##-- Create folder for profiling results
pathProfiling <- "Profiling/"
if (!dir.exists(pathProfiling)) dir.create(pathProfiling)

##-- Variables to validate: remove the output and cluster
columns_validate <- colnames(d)[!colnames(d) %in% c("cluster")]

significant_vars <- c()
sink(file = paste0(pathProfiling, "Test_stage1.txt"))
for (cV in columns_validate) {
  
  current_var <- d[, cV]
  
  # Numeric Variable -----------------------------------------------------------
  if (class(current_var) %in% c("integer", "numeric")) {
    
    # Normal test
    var_clean <- na.omit(current_var)
    sample_size <- min(5000, length(var_clean))
    testSH <- shapiro.test(sample(var_clean, sample_size))
    
    if (testSH$p.value > 0.05) {
      
      # If Normal --> ANOVA test
      anova <- aov(current_var ~ d$cluster)
      cat("============ ", cV, " ================\n")
      print(anova); cat("\n")
      p_valor <- summary(anova)[[1]][["Pr(>F)"]][1]
      if (p_valor <= 0.05) {significant_vars <- c(significant_vars, cV)}
    
    }else{
      # If Not Normal --> Kruskal-Wallis test
      test <- kruskal.test(current_var ~ d[, "cluster"])
      cat("============ ", cV, " ================\n")
      print(test); cat("\n")
      if (test$p.value <= 0.05) {significant_vars <- c(significant_vars, cV)}
    }
    
    # Graphical representation
    gr_Boxplot <- ggboxplot(d, "cluster", cV, fill = "cluster")
    gr_Hist    <- gghistogram(d, x  = cV,
                              add   = "mean",    rug  = TRUE,
                              color = "cluster", fill = "cluster")
    gr         <- ggarrange(gr_Boxplot, gr_Hist, 
                            heights = c(2, 0.7), ncol = 2, nrow = 1, align = "v")
    ggsave(filename = paste0(pathProfiling, "clustering_var_", cV, ".png"),
           plot     = gr, 
           bg       = "white", width = 6, height = 3)
  }
  
  
  # Categorical Variables  -----------------------------------------------------
  if (class(current_var) %in% c("factor", "character")) {
    
    # Chi2 test
    test <- chisq.test(current_var, d[, "cluster"])
    cat("============ ", cV, " ================\n")
    print(test); cat("\n")
    tabla <- data.frame(table(Var1=current_var, d$cluster))
    colnames(tabla)[which(colnames(tabla) == "Var2")] <- "cluster"
    if (test$p.value <= 0.05) {significant_vars <- c(significant_vars, cV)}
    
    # Graphical representation
    gr <- ggplot(tabla, aes(x = Var1, y = Freq, fill = cluster)) +
            geom_bar(stat = "identity", position = "dodge") +
            labs(title = "", x = "", y = "") +
            theme_minimal()
    
    ggsave(filename = paste0(pathProfiling, "clustering_var_", cV, ".png"),
           plot = gr, bg = "white", width = 6, height = 3)
  }
}
sink()

##-- Centroids 
sink(file = paste0(pathProfiling, "/Centroides.txt"))

##-- Significant Numeric variables --> Centroids
#' WARNING: The "describeBy" instruction may give an error if no numerical 
#' variable has been significant in phase 1 of the clustering
sel_num <- significant_vars[which(significant_vars %in% var_Num)]
describeBy(d[,sel_num], d$cluster)

##-- Significant Categorical variables --> Mode
sel_cat <- significant_vars[which(significant_vars %in% var_Cat)]
listaModa <- list()
for (vC in sel_cat){
  tabla   <- data.frame(table(d[,vC], d$cluster))
  calModa <- tabla %>%
              group_by(Var2) %>%
              filter(Freq == max(Freq)) %>%
              select(Var1, Var2)  %>% as.data.frame()
  colnames(calModa) <- c(vC, "cluster")
  cat("\n============ ", vC, " ================\n")
  print(calModa); cat("\n")
  listaModa[[vC]][["moda"]] <- calModa
}
sink()

# ------------------------------------------------------------------------------
### STAGE 2: SIGNIFICANCE OF MODALITIES
### Identify more significant modalities

res_catdes <- catdes(d, num.var = ncol(d))
res_catdes

##-- Barplot
plot(res_catdes, show = "quanti", 
     col.upper = "red", col.lower = "blue", 
     barplot = TRUE, cex.names = 1)

##-- Proportion
par(mfrow = c(1, 1))
plot(res_catdes, show = "quali", 
     col.upper = "red", col.lower = "blue", 
     barplot = FALSE, cex.names = 2)

plot(res_catdes, show = "all", 
     col.upper = "red", col.lower = "blue", barplot = FALSE, cex.names = 2)


