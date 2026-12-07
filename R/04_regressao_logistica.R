# ------------------------------------------------------------
# 04_regressao_logistica.R
# Regressao logistica (glm, familia binomial), validacao aninhada
# Nao tem hiperparametro pra ajustar
# ------------------------------------------------------------

source("R/funcoes.R")

resultado_rl <- lapply(names(cenarios), function(cen) {
  cat("Regressao logistica - cenario", cen, "\n")
  validacao_aninhada(cenarios[[cen]], "glm", family = binomial)
})
names(resultado_rl) <- names(cenarios)

print(summary(resultado_rl$completo$final$finalModel))

saveRDS(resultado_rl, "resultados/modelos/regressao_logistica.rds")
