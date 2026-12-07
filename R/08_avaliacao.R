# ------------------------------------------------------------
# 08_avaliacao.R
# Compara os 4 modelos: metricas, curvas ROC, matrizes de confusao
# e testes de diferenca entre modelos
# ------------------------------------------------------------

source("R/00_pacotes.R")

modelos <- list(
  "Regressao logistica" = readRDS("resultados/modelos/regressao_logistica.rds"),
  "Arvore de decisao"   = readRDS("resultados/modelos/arvore_decisao.rds"),
  "Random forest"       = readRDS("resultados/modelos/random_forest.rds"),
  "Gradient boosting"   = readRDS("resultados/modelos/gradient_boosting.rds")
)

metricas <- c("ROC", "Sens", "Spec", "Accuracy", "F1")

# ---- 1. metricas medias nos 10 folds (melhor configuracao de cada modelo) ----
tabela <- do.call(rbind, lapply(names(modelos), function(nome) {
  r <- modelos[[nome]]$resample
  medias <- colMeans(r[metricas], na.rm = TRUE)
  desvios <- apply(r[metricas], 2, sd, na.rm = TRUE)
  data.frame(
    modelo = nome,
    metrica = metricas,
    media = round(medias, 3),
    dp = round(desvios, 3)
  )
}))

# formato largo: uma linha por modelo, "media (dp)" em cada metrica
tabela$texto <- paste0(format(tabela$media, nsmall = 3), " (",
                       format(tabela$dp, nsmall = 3), ")")
tabela_larga <- reshape(tabela[, c("modelo", "metrica", "texto")],
                        idvar = "modelo", timevar = "metrica",
                        direction = "wide")
names(tabela_larga) <- c("modelo", "AUC", "Sensibilidade", "Especificidade",
                         "Acuracia", "F1")
rownames(tabela_larga) <- NULL

print(tabela_larga)
write.csv(tabela, "resultados/tabelas/metricas_cv.csv", row.names = FALSE)
write.csv(tabela_larga, "resultados/tabelas/metricas_cv_resumo.csv",
          row.names = FALSE)

# melhores hiperparametros
sink("resultados/tabelas/melhores_hiperparametros.txt")
for (nome in names(modelos)) {
  cat(nome, ":\n")
  print(modelos[[nome]]$bestTune)
  cat("\n")
}
sink()

# ---- 2. curvas ROC com as predicoes de validacao (out-of-fold) ----
# cada paciente aparece uma vez como validacao, entao da pra montar
# uma curva ROC com as 297 predicoes de cada modelo
rocs <- lapply(modelos, function(m) {
  p <- m$pred
  roc(response = p$obs, predictor = p$doenca,
      levels = c("saudavel", "doenca"), direction = "<", quiet = TRUE)
})

cores <- c("black", "darkorange", "forestgreen", "royalblue")
png("resultados/figuras/curvas_roc.png", width = 700, height = 700)
plot(rocs[[1]], col = cores[1], lwd = 2, legacy.axes = TRUE,
     xlab = "1 - Especificidade", ylab = "Sensibilidade",
     main = "Curvas ROC (predicoes de validacao, CV 10-fold)")
for (i in 2:length(rocs)) {
  plot(rocs[[i]], col = cores[i], lwd = 2, add = TRUE)
}
legenda <- paste0(names(rocs), " (AUC = ",
                  sapply(rocs, function(r) format(round(auc(r), 3), nsmall = 3)),
                  ")")
legend("bottomright", legend = legenda, col = cores, lwd = 2, bty = "n")
dev.off()

auc_ic <- do.call(rbind, lapply(names(rocs), function(nome) {
  ic <- ci.auc(rocs[[nome]])   # IC 95% pelo metodo de DeLong
  data.frame(modelo = nome, auc = round(ic[2], 3),
             ic_inf = round(ic[1], 3), ic_sup = round(ic[3], 3))
}))
print(auc_ic)
write.csv(auc_ic, "resultados/tabelas/auc_oof_ic95.csv", row.names = FALSE)

# ---- 3. matrizes de confusao (limiar 0,5) ----
# Usei as predicoes de validacao em vez de prever no proprio treino,
# porque prever nos dados de treino da um resultado otimista demais
sink("resultados/tabelas/matrizes_confusao.txt")
for (nome in names(modelos)) {
  p <- modelos[[nome]]$pred
  classe <- factor(ifelse(p$doenca >= 0.5, "doenca", "saudavel"),
                   levels = c("doenca", "saudavel"))
  cat("==========", nome, "==========\n")
  print(confusionMatrix(classe, p$obs, positive = "doenca", mode = "everything"))
  cat("\n")
}
sink()

# ---- 4. os modelos sao diferentes mesmo? ----
# (a) comparacao fold a fold (mesmos folds nos 4 modelos)
comparacao <- resamples(modelos)
diferencas <- diff(comparacao)

sink("resultados/tabelas/comparacao_modelos.txt")
cat("=== Metricas por fold ===\n")
print(summary(comparacao))
cat("\n=== Diferencas entre modelos (teste t pareado, correcao de Bonferroni) ===\n")
print(summary(diferencas))
sink()

png("resultados/figuras/boxplot_metricas_folds.png", width = 900, height = 600)
print(bwplot(comparacao, metric = c("ROC", "Sens", "Spec"),
             main = "Metricas nos 10 folds"))
dev.off()

# (b) teste de DeLong entre as curvas ROC, todos os pares
pares <- combn(names(rocs), 2)
delong <- do.call(rbind, lapply(seq_len(ncol(pares)), function(j) {
  a <- pares[1, j]; b <- pares[2, j]
  t <- roc.test(rocs[[a]], rocs[[b]], method = "delong")
  data.frame(modelo_a = a, modelo_b = b,
             auc_a = round(auc(rocs[[a]]), 3), auc_b = round(auc(rocs[[b]]), 3),
             p_valor = signif(t$p.value, 3))
}))
print(delong)
write.csv(delong, "resultados/tabelas/teste_delong.csv", row.names = FALSE)

cat("Avaliacao salva em resultados/\n")
