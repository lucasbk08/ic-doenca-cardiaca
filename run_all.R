# ------------------------------------------------------------
# run_all.R
# Roda o pipeline inteiro, na ordem.
# Abrir o projeto na pasta raiz (ou setwd() nela) antes de rodar.
# ------------------------------------------------------------

scripts <- c(
  "R/01_obter_dados.R",
  "R/02_analise_exploratoria.R",
  "R/03_preprocessamento.R",
  "R/04_regressao_logistica.R",
  "R/04b_regressao_penalizada.R",
  "R/05_arvore_decisao.R",
  "R/06_random_forest.R",
  "R/07_gradient_boosting.R",
  "R/08_avaliacao.R",
  "R/09_interpretabilidade.R",
  "R/10_shap.R",
  "R/11_validacao_externa.R"
)

inicio <- Sys.time()
for (s in scripts) {
  cat("\n>>> Rodando", s, "\n")
  source(s, echo = FALSE)
}
cat("\nTudo pronto em", round(difftime(Sys.time(), inicio, units = "mins"), 1),
    "minutos. Resultados em resultados/\n")

# salva as versoes dos pacotes usados (reprodutibilidade)
writeLines(capture.output(sessionInfo()), "resultados/sessionInfo.txt")
