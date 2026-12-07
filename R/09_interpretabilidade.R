# ------------------------------------------------------------
# 09_interpretabilidade.R
# Interpretabilidade GLOBAL: odds ratios (regressao logistica), arvore
# podada e importancia de variaveis (random forest e gradient boosting).
# As explicacoes individuais (SHAP) ficam no script 10.
# ------------------------------------------------------------

source("R/00_pacotes.R")

dados <- readRDS("dados/cleveland_processado.rds")
# modelos finais (treinados com todos os dados) do cenario completo
arvore <- readRDS("resultados/modelos/arvore_decisao.rds")$completo$final
rf     <- readRDS("resultados/modelos/random_forest.rds")$completo$final
gbm_m  <- readRDS("resultados/modelos/gradient_boosting.rds")$completo$final

preditoras <- setdiff(names(dados), "doenca")

# ============================================================
# 1. Regressao logistica: odds ratios
# ============================================================
# Ajusto de novo nos dados completos SEM normalizar, pra o OR das
# continuas ficar na unidade original (por ano, por mmHg, por bpm...),
# que e o que faz sentido clinicamente. O modelo do caret (normalizado)
# daria o OR "por desvio-padrao".
dados_rl <- dados
dados_rl$y <- as.integer(dados_rl$doenca == "doenca")   # 1 = doenca
dados_rl$doenca <- NULL

rl <- glm(y ~ ., data = dados_rl, family = binomial)
print(summary(rl))

coefs <- summary(rl)$coefficients
ic <- confint.default(rl)   # IC 95% de Wald
tabela_or <- data.frame(
  termo = rownames(coefs),
  coeficiente = round(coefs[, "Estimate"], 3),
  odds_ratio = round(exp(coefs[, "Estimate"]), 3),
  ic95_inf = round(exp(ic[, 1]), 3),
  ic95_sup = round(exp(ic[, 2]), 3),
  p_valor = signif(coefs[, "Pr(>|z|)"], 3)
)
tabela_or <- tabela_or[tabela_or$termo != "(Intercept)", ]
rownames(tabela_or) <- NULL
print(tabela_or)
write.csv(tabela_or, "resultados/tabelas/rl_odds_ratios.csv", row.names = FALSE)

# grafico de floresta dos OR (escala log)
tabela_or$significativo <- tabela_or$p_valor < 0.05
g <- ggplot(tabela_or, aes(x = odds_ratio, y = reorder(termo, odds_ratio),
                           color = significativo)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_errorbarh(aes(xmin = ic95_inf, xmax = ic95_sup), height = 0.2) +
  geom_point(size = 2) +
  scale_x_log10() +
  scale_color_manual(values = c("grey50", "firebrick"),
                     labels = c("p >= 0,05", "p < 0,05")) +
  labs(x = "Odds ratio (IC 95%, escala log)", y = NULL, color = NULL,
       title = "Regressao logistica - odds ratios") +
  theme_minimal()
ggsave("resultados/figuras/rl_odds_ratios.png", g, width = 7, height = 7, bg = "white")

# ============================================================
# 2. Arvore de decisao podada
# ============================================================
# Mesma ideia: reajusto com o cp escolhido na CV, mas sem normalizar,
# pra os cortes aparecerem em unidades clinicas (ex.: thalach < 147).
# A arvore nao muda de formato com a normalizacao, so os numeros.
arvore_final <- rpart(doenca ~ ., data = dados, method = "class",
                      cp = arvore$bestTune$cp)

png("resultados/figuras/arvore_final.png", width = 1100, height = 750, res = 110)
rpart.plot(arvore_final, type = 2, extra = 104, box.palette = "RdGn",
           main = paste("Arvore de decisao podada (cp =",
                        arvore$bestTune$cp, ")"))
dev.off()

sink("resultados/tabelas/arvore_regras.txt")
print(arvore_final)
cat("\nImportancia das variaveis na arvore:\n")
print(round(arvore_final$variable.importance, 2))
sink()

# ============================================================
# 3. Random forest: Mean Decrease Gini e Mean Decrease Accuracy
# ============================================================
imp_rf <- importance(rf$finalModel)
imp_rf <- data.frame(
  variavel = rownames(imp_rf),
  mean_decrease_accuracy = round(imp_rf[, "MeanDecreaseAccuracy"], 3),
  mean_decrease_gini = round(imp_rf[, "MeanDecreaseGini"], 3)
)
imp_rf <- imp_rf[order(-imp_rf$mean_decrease_gini), ]
rownames(imp_rf) <- NULL
print(imp_rf)
write.csv(imp_rf, "resultados/tabelas/rf_importancia.csv", row.names = FALSE)

png("resultados/figuras/rf_importancia.png", width = 1000, height = 550)
varImpPlot(rf$finalModel, main = "Random forest - importancia das variaveis")
dev.off()

# ============================================================
# 4. Gradient boosting: influencia relativa
# ============================================================
imp_gbm <- summary(gbm_m$finalModel, plotit = FALSE)
names(imp_gbm) <- c("variavel", "influencia_relativa")
imp_gbm$influencia_relativa <- round(imp_gbm$influencia_relativa, 3)
rownames(imp_gbm) <- NULL
print(imp_gbm)
write.csv(imp_gbm, "resultados/tabelas/gbm_influencia_relativa.csv",
          row.names = FALSE)

g <- ggplot(imp_gbm, aes(x = influencia_relativa,
                         y = reorder(variavel, influencia_relativa))) +
  geom_col(fill = "royalblue") +
  labs(x = "Influencia relativa (%)", y = NULL,
       title = "Gradient boosting - influencia relativa") +
  theme_minimal()
ggsave("resultados/figuras/gbm_influencia.png", g, width = 6, height = 5, bg = "white")

# ============================================================
# 5. Os modelos concordam sobre quais variaveis importam?
# ============================================================
# Pra regressao logistica uso o maior |z| entre os coeficientes de
# cada variavel (as categoricas viram varios coeficientes/dummies)
mm <- model.matrix(rl)
termos <- attr(terms(rl), "term.labels")
variavel_do_coef <- setNames(c("(Intercept)", termos)[attr(mm, "assign") + 1],
                             colnames(mm))
z_abs <- abs(coefs[-1, "z value"])
z_por_variavel <- tapply(z_abs, variavel_do_coef[names(z_abs)], max)

# importancia normalizada da arvore (variaveis que nao aparecem ficam com 0)
imp_arvore <- setNames(rep(0, length(preditoras)), preditoras)
imp_arvore[names(arvore_final$variable.importance)] <- arvore_final$variable.importance

ranking <- data.frame(variavel = preditoras)
ranking$rl_z_abs   <- as.numeric(z_por_variavel[ranking$variavel])
ranking$arvore     <- as.numeric(imp_arvore[ranking$variavel])
ranking$rf_gini    <- imp_rf$mean_decrease_gini[match(ranking$variavel, imp_rf$variavel)]
ranking$gbm_rel    <- imp_gbm$influencia_relativa[match(ranking$variavel, imp_gbm$variavel)]
ranking$gbm_rel[is.na(ranking$gbm_rel)] <- 0

# posicao no ranking (1 = mais importante)
ranking$pos_rl     <- rank(-ranking$rl_z_abs, ties.method = "min")
ranking$pos_arvore <- rank(-ranking$arvore, ties.method = "min")
ranking$pos_rf     <- rank(-ranking$rf_gini, ties.method = "min")
ranking$pos_gbm    <- rank(-ranking$gbm_rel, ties.method = "min")
ranking <- ranking[order(ranking$pos_rf), ]
rownames(ranking) <- NULL
print(ranking)
write.csv(ranking, "resultados/tabelas/ranking_variaveis.csv", row.names = FALSE)

# correlacao de Spearman entre os rankings
posicoes <- ranking[, c("pos_rl", "pos_arvore", "pos_rf", "pos_gbm")]
names(posicoes) <- c("Reg. logistica", "Arvore", "Random forest", "Gradient boosting")
spearman <- round(cor(posicoes, method = "spearman"), 3)
print(spearman)
write.csv(spearman, "resultados/tabelas/spearman_rankings.csv")

cat("Interpretabilidade salva em resultados/\n")
