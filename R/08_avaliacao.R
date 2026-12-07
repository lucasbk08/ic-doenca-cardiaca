# ------------------------------------------------------------
# 08_avaliacao.R
# Avaliacao com as predicoes da validacao aninhada (fora dos folds de
# treino): metricas por fold, curvas ROC, matrizes de confusao,
# calibracao e testes de diferenca entre modelos.
# Tudo e feito pros dois cenarios (completo e sem_exames).
# ------------------------------------------------------------

source("R/funcoes.R")

res <- list(
  "Regressao logistica" = readRDS("resultados/modelos/regressao_logistica.rds"),
  "Reg. logistica penalizada" = readRDS("resultados/modelos/regressao_penalizada.rds"),
  "Arvore de decisao"   = readRDS("resultados/modelos/arvore_decisao.rds"),
  "Random forest"       = readRDS("resultados/modelos/random_forest.rds"),
  "Gradient boosting"   = readRDS("resultados/modelos/gradient_boosting.rds")
)
cores <- c("black", "purple", "darkorange", "forestgreen", "royalblue")
nomes_metricas <- c("AUC", "Sensibilidade", "Especificidade", "Acuracia", "F1", "Brier")

for (cen in names(cenarios)) {
  cat("\n################ Cenario:", cen, "################\n")
  oof <- lapply(res, function(r) r[[cen]]$oof)
  arq <- function(nome, ext) paste0("resultados/", ext, "/", nome, "_", cen,
                                    ifelse(ext == "figuras", ".png", ".csv"))

  # ---- 1. metricas em cada fold externo -> media (dp) ----
  por_fold <- do.call(rbind, lapply(names(oof), function(m) {
    o <- oof[[m]]
    do.call(rbind, lapply(split(o, o$fold), function(f) {
      data.frame(modelo = m, fold = f$fold[1], t(metricas(f$obs, f$prob)))
    }))
  }))
  write.csv(por_fold, arq("metricas_por_fold", "tabelas"), row.names = FALSE)

  resumo <- do.call(rbind, lapply(split(por_fold, por_fold$modelo), function(d) {
    medias <- colMeans(d[nomes_metricas], na.rm = TRUE)
    dps <- apply(d[nomes_metricas], 2, sd, na.rm = TRUE)
    data.frame(modelo = d$modelo[1],
               t(paste0(format(round(medias, 3), nsmall = 3), " (",
                        format(round(dps, 3), nsmall = 3), ")")))
  }))
  names(resumo) <- c("modelo", nomes_metricas)
  resumo <- resumo[match(names(res), resumo$modelo), ]
  print(resumo, row.names = FALSE)
  write.csv(resumo, arq("metricas_resumo", "tabelas"), row.names = FALSE)

  # hiperparametros escolhidos em cada fold externo
  sink(paste0("resultados/tabelas/hiperparametros_por_fold_", cen, ".txt"))
  for (m in names(res)) {
    cat(m, "\n")
    print(res[[m]][[cen]]$params, row.names = FALSE)
    cat("\n")
  }
  sink()

  # ---- 2. curvas ROC com as 297 predicoes fora do fold ----
  rocs <- lapply(oof, function(o) roc_obj(o$obs, o$prob))
  png(arq("curvas_roc", "figuras"), width = 700, height = 700)
  plot(rocs[[1]], col = cores[1], lwd = 2, legacy.axes = TRUE,
       xlab = "1 - Especificidade", ylab = "Sensibilidade",
       main = paste("Curvas ROC - validacao aninhada -", cen))
  for (i in 2:length(rocs)) plot(rocs[[i]], col = cores[i], lwd = 2, add = TRUE)
  legend("bottomright", bty = "n", lwd = 2, col = cores,
         legend = paste0(names(rocs), " (AUC = ",
                         sapply(rocs, function(r) format(round(auc(r), 3), nsmall = 3)), ")"))
  dev.off()

  auc_ic <- do.call(rbind, lapply(names(rocs), function(m) {
    ic <- ci.auc(rocs[[m]])   # IC 95% de DeLong
    data.frame(modelo = m, auc = round(ic[2], 3),
               ic_inf = round(ic[1], 3), ic_sup = round(ic[3], 3))
  }))
  write.csv(auc_ic, arq("auc_ic95", "tabelas"), row.names = FALSE)

  # ---- 3. matrizes de confusao (limiar 0,5, predicoes fora do fold) ----
  sink(paste0("resultados/tabelas/matrizes_confusao_", cen, ".txt"))
  for (m in names(oof)) {
    o <- oof[[m]]
    classe <- factor(ifelse(o$prob >= 0.5, "doenca", "saudavel"),
                     levels = c("doenca", "saudavel"))
    cat("==========", m, "==========\n")
    print(confusionMatrix(classe, o$obs, positive = "doenca"))
    cat("\n")
  }
  sink()

  # ---- 4. calibracao ----
  calib <- do.call(rbind, lapply(names(oof), function(m) {
    o <- oof[[m]]
    data.frame(modelo = m, brier = round(mean((o$prob - (o$obs == "doenca"))^2), 3),
               t(round(calibracao(o$obs, o$prob), 3)))
  }))
  print(calib, row.names = FALSE)
  write.csv(calib, arq("calibracao", "tabelas"), row.names = FALSE)

  # curva de calibracao: pacientes agrupados em 10 faixas de probabilidade
  # prevista; em cada faixa compara a media prevista com a proporcao real
  pontos <- do.call(rbind, lapply(names(oof), function(m) {
    o <- oof[[m]]
    faixa <- cut(o$prob, breaks = unique(quantile(o$prob, 0:10 / 10)),
                 include.lowest = TRUE)
    data.frame(modelo = m,
               previsto = tapply(o$prob, faixa, mean),
               observado = tapply(o$obs == "doenca", faixa, mean))
  }))
  pontos$modelo <- factor(pontos$modelo, levels = names(res))
  g <- ggplot(pontos, aes(previsto, observado, color = modelo)) +
    geom_abline(linetype = "dashed", color = "grey50") +
    geom_line() + geom_point() +
    scale_color_manual(values = cores) +
    coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    labs(x = "Probabilidade prevista", y = "Proporcao observada de doenca",
         color = NULL, title = paste("Curvas de calibracao -", cen)) +
    theme_minimal()
  ggsave(arq("calibracao", "figuras"), g, width = 7, height = 6, bg = "white")

  # ---- 5. os modelos sao diferentes mesmo? ----
  # (a) AUC por fold externo, teste t pareado contra a regressao logistica
  #     (correcao de Holm pras 3 comparacoes)
  auc_fold <- reshape(por_fold[, c("modelo", "fold", "AUC")], idvar = "fold",
                      timevar = "modelo", direction = "wide")
  ref <- auc_fold[["AUC.Regressao logistica"]]
  pareado <- do.call(rbind, lapply(names(res)[-1], function(m) {
    t <- t.test(auc_fold[[paste0("AUC.", m)]], ref, paired = TRUE)
    data.frame(modelo = m, dif_media_auc = round(unname(t$estimate), 3),
               ic_inf = round(t$conf.int[1], 3), ic_sup = round(t$conf.int[2], 3),
               p_valor = t$p.value)
  }))
  pareado$p_holm <- signif(p.adjust(pareado$p_valor, "holm"), 3)
  pareado$p_valor <- signif(pareado$p_valor, 3)
  print(pareado, row.names = FALSE)
  write.csv(pareado, arq("teste_pareado_vs_rl", "tabelas"), row.names = FALSE)

  # (b) DeLong entre as curvas ROC, todos os pares
  pares <- combn(names(rocs), 2)
  delong <- do.call(rbind, lapply(seq_len(ncol(pares)), function(j) {
    a <- pares[1, j]; b <- pares[2, j]
    t <- roc.test(rocs[[a]], rocs[[b]], method = "delong")
    data.frame(modelo_a = a, modelo_b = b, p_valor = signif(t$p.value, 3))
  }))
  write.csv(delong, arq("teste_delong", "tabelas"), row.names = FALSE)

  g <- ggplot(por_fold, aes(x = factor(modelo, levels = names(res)), y = AUC)) +
    geom_boxplot(outlier.shape = NA) +
    geom_line(aes(group = fold), color = "grey70") +
    geom_point() +
    labs(x = NULL, y = "AUC no fold externo",
         title = paste("AUC nos 10 folds externos -", cen)) +
    theme_minimal()
  ggsave(arq("auc_por_fold", "figuras"), g, width = 8, height = 5, bg = "white")
}

cat("\nAvaliacao salva em resultados/\n")
