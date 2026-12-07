# ------------------------------------------------------------
# funcoes.R
# Coisas usadas por todos os scripts de modelo
# ------------------------------------------------------------

source("R/00_pacotes.R")

# Metricas calculadas em cada fold de validacao.
# O twoClassSummary do caret ja da ROC (AUC), Sens e Spec,
# aqui so acrescento acuracia e F1.
resumo_metricas <- function(data, lev = NULL, model = NULL) {
  base <- twoClassSummary(data, lev, model)
  acuracia <- mean(data$obs == data$pred)
  precisao <- posPredValue(data$pred, data$obs, positive = lev[1])
  sens <- unname(base["Sens"])
  f1 <- 2 * precisao * sens / (precisao + sens)
  # se o modelo prever tudo numa classe so (acontece na arvore com cp alto),
  # a precisao fica indefinida e o F1 vira NA. O caret avisa
  # "missing values in resampled performance measures", mas e esperado.
  c(base, Accuracy = acuracia, F1 = f1)
}

dados <- readRDS("dados/cleveland_processado.rds")
folds <- readRDS("dados/folds.rds")

x <- dados[, names(dados) != "doenca"]
y <- dados$doenca

# validacao cruzada 10-fold com os folds fixos do script 03
controle <- trainControl(
  method = "cv",
  number = 10,
  index = folds,
  classProbs = TRUE,
  summaryFunction = resumo_metricas,
  savePredictions = "final"   # guarda as predicoes de validacao do melhor modelo
)
