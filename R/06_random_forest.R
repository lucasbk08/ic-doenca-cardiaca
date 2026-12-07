# ------------------------------------------------------------
# 06_random_forest.R
# Random forest com grid search no mtry e ntree = 500
# ------------------------------------------------------------

source("R/funcoes.R")

grade_mtry <- data.frame(mtry = 2:7)

set.seed(SEMENTE)
modelo_rf <- train(
  x = x, y = y,
  method = "rf",
  metric = "ROC",
  preProcess = c("center", "scale"),
  tuneGrid = grade_mtry,
  ntree = 500,
  importance = TRUE,   # pra ter Mean Decrease Accuracy depois
  trControl = controle
)

print(modelo_rf)
cat("Melhor mtry:", modelo_rf$bestTune$mtry, "\n")

png("resultados/figuras/rf_grid_mtry.png", width = 700, height = 500)
print(plot(modelo_rf, main = "AUC por valor de mtry (CV 10-fold)"))
dev.off()

saveRDS(modelo_rf, "resultados/modelos/random_forest.rds")
