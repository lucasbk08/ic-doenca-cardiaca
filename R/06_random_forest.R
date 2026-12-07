# ------------------------------------------------------------
# 06_random_forest.R
# Random forest, grid search no mtry (ntree = 500)
# dentro da validacao aninhada
# ------------------------------------------------------------

source("R/funcoes.R")

grade_mtry <- data.frame(mtry = 2:7)

resultado_rf <- lapply(names(cenarios), function(cen) {
  cat("Random forest - cenario", cen, "\n")
  # no cenario sem_exames sao 11 preditoras, entao mtry ate 7 ainda vale
  validacao_aninhada(cenarios[[cen]], "rf", grade = grade_mtry,
                     ntree = 500, importance = TRUE)
})
names(resultado_rf) <- names(cenarios)

print(resultado_rf$completo$params)

saveRDS(resultado_rf, "resultados/modelos/random_forest.rds")
