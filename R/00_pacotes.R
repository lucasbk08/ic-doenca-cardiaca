# ------------------------------------------------------------
# 00_pacotes.R
# Instala (se precisar) e carrega os pacotes usados na IC
# ------------------------------------------------------------

pacotes <- c(
  "caret",        # treino, validacao cruzada e grid search
  "rpart",        # arvore de decisao (CART)
  "rpart.plot",   # desenho da arvore
  "randomForest", # random forest
  "gbm",          # gradient boosting
  "pROC",         # curvas ROC e AUC
  "ggplot2",      # graficos da analise exploratoria
  "e1071"         # dependencia do caret pra algumas metricas
)

faltando <- pacotes[!pacotes %in% rownames(installed.packages())]
if (length(faltando) > 0) {
  install.packages(faltando, repos = "https://cloud.r-project.org")
}

for (p in pacotes) {
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

# semente fixa pra tudo ser reprodutivel (secao 3.3 da proposta)
SEMENTE <- 42

# pastas de saida
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/tabelas", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/modelos", recursive = TRUE, showWarnings = FALSE)
