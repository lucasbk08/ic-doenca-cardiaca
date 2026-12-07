# ------------------------------------------------------------
# 07_gradient_boosting.R
# Gradient boosting (gbm), grid search em n.trees, interaction.depth
# e shrinkage, dentro da validacao aninhada
# ------------------------------------------------------------

source("R/funcoes.R")

grade_gbm <- expand.grid(
  n.trees = c(100, 200, 300),
  interaction.depth = c(1, 2, 3),
  shrinkage = c(0.01, 0.10),
  n.minobsinnode = 10   # padrao do gbm, deixei fixo
)

resultado_gbm <- lapply(names(cenarios), function(cen) {
  cat("Gradient boosting - cenario", cen, "\n")
  validacao_aninhada(cenarios[[cen]], "gbm", grade = grade_gbm, verbose = FALSE)
})
names(resultado_gbm) <- names(cenarios)

print(resultado_gbm$completo$params)

saveRDS(resultado_gbm, "resultados/modelos/gradient_boosting.rds")
