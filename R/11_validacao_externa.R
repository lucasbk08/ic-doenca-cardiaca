# ------------------------------------------------------------
# 11_validacao_externa.R
# Os modelos finais do cenario sem_exames (treinados so no Cleveland)
# sao aplicados nas bases de Hungria, Suica e VA Long Beach.
# Nada dessas bases foi usado no treino nem no ajuste.
# ------------------------------------------------------------

source("R/funcoes.R")

finais <- list(
  "Regressao logistica" = readRDS("resultados/modelos/regressao_logistica.rds")$sem_exames$final,
  "Reg. logistica penalizada" = readRDS("resultados/modelos/regressao_penalizada.rds")$sem_exames$final,
  "Arvore de decisao"   = readRDS("resultados/modelos/arvore_decisao.rds")$sem_exames$final,
  "Random forest"       = readRDS("resultados/modelos/random_forest.rds")$sem_exames$final,
  "Gradient boosting"   = readRDS("resultados/modelos/gradient_boosting.rds")$sem_exames$final
)
externas <- readRDS("dados/externas_processadas.rds")

# referencia: desempenho no proprio Cleveland pela validacao aninhada
oof_cleveland <- list(
  "Regressao logistica" = readRDS("resultados/modelos/regressao_logistica.rds")$sem_exames$oof,
  "Reg. logistica penalizada" = readRDS("resultados/modelos/regressao_penalizada.rds")$sem_exames$oof,
  "Arvore de decisao"   = readRDS("resultados/modelos/arvore_decisao.rds")$sem_exames$oof,
  "Random forest"       = readRDS("resultados/modelos/random_forest.rds")$sem_exames$oof,
  "Gradient boosting"   = readRDS("resultados/modelos/gradient_boosting.rds")$sem_exames$oof
)

linhas <- list()
for (m in names(finais)) {
  o <- oof_cleveland[[m]]
  ic <- ci.auc(roc_obj(o$obs, o$prob))
  linhas[[length(linhas) + 1]] <- data.frame(
    modelo = m, base = "cleveland (CV aninhada)", n = nrow(o),
    prevalencia = round(mean(o$obs == "doenca"), 3),
    t(round(metricas(o$obs, o$prob), 3)),
    auc_ic_inf = round(ic[1], 3), auc_ic_sup = round(ic[3], 3),
    t(round(calibracao(o$obs, o$prob), 3))
  )
  for (b in names(externas)) {
    e <- externas[[b]]
    # a penalizada foi treinada com dummies, entao a base externa tambem
    xe <- if (m == "Reg. logistica penalizada") dummificar(e) else e
    prob <- predict(finais[[m]], xe[, names(xe) != "doenca"], type = "prob")$doenca
    ic <- ci.auc(roc_obj(e$doenca, prob))
    linhas[[length(linhas) + 1]] <- data.frame(
      modelo = m, base = b, n = nrow(e),
      prevalencia = round(mean(e$doenca == "doenca"), 3),
      t(round(metricas(e$doenca, prob), 3)),
      auc_ic_inf = round(ic[1], 3), auc_ic_sup = round(ic[3], 3),
      t(round(calibracao(e$doenca, prob), 3))
    )
  }
}
externa <- do.call(rbind, linhas)
rownames(externa) <- NULL
print(externa)
write.csv(externa, "resultados/tabelas/validacao_externa.csv", row.names = FALSE)

# AUC com IC 95% por base e modelo
externa$base <- factor(externa$base, levels = c("cleveland (CV aninhada)", names(externas)))
externa$modelo <- factor(externa$modelo, levels = names(finais))
g <- ggplot(externa, aes(x = base, y = AUC, color = modelo)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "grey60") +
  geom_pointrange(aes(ymin = auc_ic_inf, ymax = auc_ic_sup),
                  position = position_dodge(width = 0.5)) +
  scale_color_manual(values = c("black", "purple", "darkorange", "forestgreen", "royalblue")) +
  labs(x = NULL, y = "AUC (IC 95%)", color = NULL,
       title = "Validacao externa - modelos treinados no Cleveland (sem ca e thal)") +
  theme_minimal()
ggsave("resultados/figuras/validacao_externa_auc.png", g, width = 9, height = 5, bg = "white")

cat("Validacao externa salva em resultados/\n")
