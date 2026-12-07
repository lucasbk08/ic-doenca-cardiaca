# ------------------------------------------------------------
# 04b_regressao_penalizada.R
# Regressao logistica penalizada (glmnet), validacao aninhada
#
# Motivo: a regressao logistica comum teve inclinacao de calibracao
# de 0,69 (probabilidades extremas demais = sobreajuste). Sao 20
# coeficientes pra 137 eventos. A penalizacao encolhe os coeficientes
# em direcao a zero e deve corrigir isso.
#
# Grid:
#   alpha = 0 (ridge), 0,5 (elastic net), 1 (LASSO)
#   lambda = forca da penalizacao, 20 valores de 0,0001 a 1
# ------------------------------------------------------------

source("R/funcoes.R")

grade_glmnet <- expand.grid(
  alpha = c(0, 0.5, 1),
  lambda = 10^seq(-4, 0, length.out = 20)
)

# o glmnet precisa de matriz numerica, entao as categoricas viram
# dummies antes (dummificar() esta no funcoes.R)
resultado_pen <- lapply(names(cenarios), function(cen) {
  cat("Regressao logistica penalizada - cenario", cen, "\n")
  validacao_aninhada(dummificar(cenarios[[cen]]), "glmnet",
                     grade = grade_glmnet, family = "binomial")
})
names(resultado_pen) <- names(cenarios)

print(resultado_pen$completo$params)
saveRDS(resultado_pen, "resultados/modelos/regressao_penalizada.rds")

# ============================================================
# Coeficientes do modelo final (cenario completo)
# ============================================================
# O caret normalizou TODAS as colunas (inclusive dummies) antes do
# glmnet. Pra voltar pra unidade original: beta_original = beta / desvio.
# Assim o OR fica "por ano", "por mmHg", "categoria vs referencia"...
final <- resultado_pen$completo$final
b <- as.matrix(coef(final$finalModel, s = final$bestTune$lambda))[, 1]
b <- b[names(b) != "(Intercept)"]
# ATENCAO: com y sendo fator, o glmnet modela a probabilidade do SEGUNDO
# nivel ("saudavel"). Troca o sinal pra ficar em termos de "doenca",
# igual a regressao logistica do script 04.
b <- -b
desvio <- final$preProcess$std[names(b)]

coefs <- data.frame(
  termo = names(b),
  coef_padronizado = round(b, 3),
  odds_ratio_original = round(exp(b / desvio), 3),
  zerado = b == 0
)
rownames(coefs) <- NULL
cat("\nMelhor alpha:", final$bestTune$alpha, "| melhor lambda:",
    signif(final$bestTune$lambda, 3), "\n")
cat("Coeficientes zerados:", sum(coefs$zerado), "de", nrow(coefs), "\n")
print(coefs)
write.csv(coefs, "resultados/tabelas/rl_penalizada_coeficientes.csv", row.names = FALSE)
