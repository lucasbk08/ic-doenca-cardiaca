# ------------------------------------------------------------
# 05_arvore_decisao.R
# Arvore de decisao CART (rpart) com grid search no cp
# ------------------------------------------------------------

source("R/funcoes.R")

# cp em {0,001; 0,005; 0,010; ...; 0,100}
grade_cp <- data.frame(cp = c(0.001, seq(0.005, 0.100, by = 0.005)))

set.seed(SEMENTE)
modelo_arvore <- train(
  x = x, y = y,
  method = "rpart",
  metric = "ROC",
  preProcess = c("center", "scale"),
  tuneGrid = grade_cp,
  trControl = controle
)

print(modelo_arvore)
cat("Melhor cp:", modelo_arvore$bestTune$cp, "\n")

png("resultados/figuras/arvore_grid_cp.png", width = 700, height = 500)
print(plot(modelo_arvore, main = "AUC por valor de cp (CV 10-fold)"))
dev.off()

saveRDS(modelo_arvore, "resultados/modelos/arvore_decisao.rds")
