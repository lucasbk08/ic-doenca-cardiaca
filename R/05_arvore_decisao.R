# ------------------------------------------------------------
# 05_arvore_decisao.R
# Arvore de decisao CART (rpart), grid search no cp
# dentro da validacao aninhada
# ------------------------------------------------------------

source("R/funcoes.R")

# cp em {0,001; 0,005; 0,010; ...; 0,100}
grade_cp <- data.frame(cp = c(0.001, seq(0.005, 0.100, by = 0.005)))

resultado_arvore <- lapply(names(cenarios), function(cen) {
  cat("Arvore de decisao - cenario", cen, "\n")
  validacao_aninhada(cenarios[[cen]], "rpart", grade = grade_cp)
})
names(resultado_arvore) <- names(cenarios)

# cp escolhido em cada fold externo (se varia muito, o ajuste e instavel)
print(resultado_arvore$completo$params)

saveRDS(resultado_arvore, "resultados/modelos/arvore_decisao.rds")
