# ------------------------------------------------------------
# 04_regressao_logistica.R
# Regressao logistica (glm, familia binomial)
# Nao tem hiperparametro pra ajustar
# ------------------------------------------------------------

source("R/funcoes.R")

set.seed(SEMENTE)
modelo_rl <- train(
  x = x, y = y,
  method = "glm",
  family = binomial,
  metric = "ROC",
  preProcess = c("center", "scale"),
  trControl = controle
)

print(modelo_rl)
print(summary(modelo_rl$finalModel))

saveRDS(modelo_rl, "resultados/modelos/regressao_logistica.rds")
