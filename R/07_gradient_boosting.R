# ------------------------------------------------------------
# 07_gradient_boosting.R
# Gradient boosting (gbm) com grid search em
# n.trees, interaction.depth e shrinkage
# ------------------------------------------------------------

source("R/funcoes.R")

grade_gbm <- expand.grid(
  n.trees = c(100, 200, 300),
  interaction.depth = c(1, 2, 3),
  shrinkage = c(0.01, 0.10),
  n.minobsinnode = 10   # padrao do gbm, deixei fixo
)

set.seed(SEMENTE)
modelo_gbm <- train(
  x = x, y = y,
  method = "gbm",
  metric = "ROC",
  preProcess = c("center", "scale"),
  tuneGrid = grade_gbm,
  trControl = controle,
  verbose = FALSE
)

print(modelo_gbm)
print(modelo_gbm$bestTune)

png("resultados/figuras/gbm_grid.png", width = 900, height = 500)
print(plot(modelo_gbm, main = "AUC no grid do gradient boosting (CV 10-fold)"))
dev.off()

saveRDS(modelo_gbm, "resultados/modelos/gradient_boosting.rds")
