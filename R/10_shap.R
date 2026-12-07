# ------------------------------------------------------------
# 10_shap.R
# Interpretabilidade INDIVIDUAL com valores SHAP (escala log-odds)
#   1. confere o SHAP amostral contra o valor exato da regressao logistica
#   2. SHAP de cada paciente nos 4 modelos finais (cenario completo)
#   3. concordancia das explicacoes: ensembles vs regressao logistica
#   4. estabilidade: as explicacoes mudam muito entre os folds externos?
# ------------------------------------------------------------

source("R/funcoes.R")

res <- list(
  "Regressao logistica" = readRDS("resultados/modelos/regressao_logistica.rds")$completo,
  "Arvore de decisao"   = readRDS("resultados/modelos/arvore_decisao.rds")$completo,
  "Random forest"       = readRDS("resultados/modelos/random_forest.rds")$completo,
  "Gradient boosting"   = readRDS("resultados/modelos/gradient_boosting.rds")$completo
)

d <- cenarios$completo
x <- d[, names(d) != "doenca"]
vars <- names(x)
M <- 50   # permutacoes por paciente e variavel

# ============================================================
# 1. Teste do metodo: SHAP amostral vs exato na regressao logistica
# ============================================================
# a mesma regressao ajustada sem normalizar (as predicoes sao identicas)
d_rl <- d
d_rl$y <- as.integer(d_rl$doenca == "doenca")
d_rl$doenca <- NULL
rl_glm <- glm(y ~ ., data = d_rl, family = binomial)
shap_rl_exato <- shap_exato_logistica(rl_glm)[, vars]

cat("Calculando SHAP (pode levar alguns minutos)...\n")
shap <- lapply(names(res), function(m) {
  cat(" ", m, "\n")
  shap_amostral(res[[m]]$final, x, x, M = M)
})
names(shap) <- names(res)

teste_metodo <- data.frame(
  correlacao = cor(as.vector(shap[["Regressao logistica"]]), as.vector(shap_rl_exato)),
  erro_abs_medio = mean(abs(shap[["Regressao logistica"]] - shap_rl_exato)),
  contribuicao_abs_media = mean(abs(shap_rl_exato))
)
print(teste_metodo)
write.csv(round(teste_metodo, 4), "resultados/tabelas/shap_teste_metodo.csv",
          row.names = FALSE)

# daqui pra frente a regressao logistica usa o valor exato
shap[["Regressao logistica"]] <- shap_rl_exato
saveRDS(shap, "resultados/modelos/shap_completo.rds")

# ============================================================
# 2. Importancia global pelo SHAP: media de |SHAP| por variavel
# ============================================================
imp_shap <- sapply(shap, function(s) colMeans(abs(s)))
imp_shap <- imp_shap[order(-imp_shap[, "Gradient boosting"]), ]
print(round(imp_shap, 3))
write.csv(round(imp_shap, 4), "resultados/tabelas/shap_importancia_media.csv")

longo <- data.frame(
  variavel = rep(rownames(imp_shap), times = ncol(imp_shap)),
  modelo = rep(colnames(imp_shap), each = nrow(imp_shap)),
  valor = as.vector(imp_shap)
)
longo$variavel <- factor(longo$variavel, levels = rev(rownames(imp_shap)))
longo$modelo <- factor(longo$modelo, levels = names(res))
g <- ggplot(longo, aes(valor, variavel, fill = modelo)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("black", "darkorange", "forestgreen", "royalblue")) +
  labs(x = "Media de |SHAP| (log-odds)", y = NULL, fill = NULL,
       title = "Importancia global pelos valores SHAP") +
  theme_minimal()
ggsave("resultados/figuras/shap_importancia_modelos.png", g, width = 8, height = 7, bg = "white")

# grafico de resumo (beeswarm simplificado) pro gradient boosting:
# cada ponto e um paciente; cor = valor da variavel (alto/baixo)
resumo_shap <- function(s, nome) {
  valor_var <- sapply(x, function(v) {
    v <- as.numeric(v)  # fatores viram o codigo do nivel
    (v - min(v)) / max(1e-9, max(v) - min(v))
  })
  df <- data.frame(
    variavel = rep(colnames(s), each = nrow(s)),
    shap = as.vector(s),
    valor = as.vector(valor_var[, colnames(s)])
  )
  ordem <- names(sort(colMeans(abs(s))))
  df$variavel <- factor(df$variavel, levels = ordem)
  g <- ggplot(df, aes(shap, variavel, color = valor)) +
    geom_vline(xintercept = 0, color = "grey60") +
    geom_jitter(height = 0.2, size = 1, alpha = 0.7) +
    scale_color_gradient(low = "steelblue", high = "firebrick",
                         breaks = c(0, 1), labels = c("baixo", "alto")) +
    labs(x = "Valor SHAP (log-odds de doenca)", y = NULL,
         color = "Valor da\nvariavel", title = paste("SHAP por paciente -", nome)) +
    theme_minimal()
  ggsave(paste0("resultados/figuras/shap_resumo_",
                gsub(" ", "_", tolower(nome)), ".png"), g, width = 8, height = 6, bg = "white")
}
resumo_shap(shap[["Gradient boosting"]], "Gradient boosting")
resumo_shap(shap[["Regressao logistica"]], "Regressao logistica")

# ============================================================
# 3. Concordancia com a regressao logistica
# ============================================================
# (a) por variavel: correlacao entre os SHAP dos pacientes
# (b) por paciente: correlacao de Spearman entre os 13 SHAP do paciente
# (c) por paciente: quantas das 3 variaveis mais importantes coincidem
top3 <- function(v) names(sort(abs(v), decreasing = TRUE))[1:3]

concordancia <- do.call(rbind, lapply(names(res)[-1], function(m) {
  s <- shap[[m]]
  por_paciente <- sapply(seq_len(nrow(s)), function(i)
    cor(s[i, ], shap_rl_exato[i, ], method = "spearman"))
  top3_iguais <- sapply(seq_len(nrow(s)), function(i)
    length(intersect(top3(s[i, ]), top3(shap_rl_exato[i, ]))))
  data.frame(
    modelo = m,
    spearman_paciente_mediana = round(median(por_paciente, na.rm = TRUE), 3),
    spearman_paciente_q1 = round(quantile(por_paciente, 0.25, na.rm = TRUE), 3),
    spearman_paciente_q3 = round(quantile(por_paciente, 0.75, na.rm = TRUE), 3),
    top3_em_comum_media = round(mean(top3_iguais), 2)
  )
}))
print(concordancia, row.names = FALSE)
write.csv(concordancia, "resultados/tabelas/shap_concordancia_vs_rl.csv", row.names = FALSE)

por_variavel <- sapply(names(res)[-1], function(m)
  sapply(vars, function(v) cor(shap[[m]][, v], shap_rl_exato[, v])))
write.csv(round(por_variavel, 3), "resultados/tabelas/shap_correlacao_por_variavel.csv")

# exemplo: 2 pacientes, contribuicoes na regressao logistica vs gradient boosting
# (o de maior probabilidade prevista e o mais "em cima do muro")
prob_gbm <- predict(res[["Gradient boosting"]]$final, x, type = "prob")$doenca
exemplos <- c(alto_risco = which.max(prob_gbm),
              incerto = which.min(abs(prob_gbm - 0.5)))
for (nome in names(exemplos)) {
  i <- exemplos[[nome]]
  df <- data.frame(
    variavel = rep(vars, 2),
    modelo = rep(c("Regressao logistica", "Gradient boosting"), each = length(vars)),
    shap = c(shap_rl_exato[i, ], shap[["Gradient boosting"]][i, ])
  )
  df$variavel <- factor(df$variavel, levels = vars[order(abs(shap_rl_exato[i, ]))])
  g <- ggplot(df, aes(shap, variavel, fill = shap > 0)) +
    geom_col() +
    facet_wrap(~ modelo) +
    scale_fill_manual(values = c("steelblue", "firebrick"), guide = "none") +
    labs(x = "Contribuicao (log-odds de doenca)", y = NULL,
         title = paste0("Paciente ", i, " (", nome, "), real: ", d$doenca[i],
                        ", prob. GBM = ", round(prob_gbm[i], 2))) +
    theme_minimal()
  ggsave(paste0("resultados/figuras/shap_paciente_", nome, ".png"), g,
         width = 9, height = 5, bg = "white")
}

# ============================================================
# 4. Estabilidade entre folds externos
# ============================================================
# Cada modelo de fold explica os SEUS pacientes de teste. Em cada fold
# calcula a media de |SHAP| por variavel e compara o ranking entre os
# 10 folds (Spearman medio entre todos os pares). Perto de 1 = estavel.
cat("Calculando estabilidade (SHAP nos folds)...\n")
estabilidade <- do.call(rbind, lapply(names(res), function(m) {
  cat(" ", m, "\n")
  imp_folds <- sapply(seq_along(folds_externos), function(k) {
    treino <- folds_externos[[k]]
    teste <- setdiff(seq_len(nrow(x)), treino)
    s <- shap_amostral(res[[m]]$modelos_fold[[k]], x[teste, ], x[treino, ],
                       M = 30, semente = SEMENTE + k)
    colMeans(abs(s))
  })
  cors <- cor(imp_folds, method = "spearman")
  data.frame(modelo = m,
             spearman_medio_entre_folds = round(mean(cors[upper.tri(cors)], na.rm = TRUE), 3),
             spearman_minimo = round(min(cors[upper.tri(cors)], na.rm = TRUE), 3))
}))
print(estabilidade, row.names = FALSE)
write.csv(estabilidade, "resultados/tabelas/shap_estabilidade_folds.csv", row.names = FALSE)

cat("SHAP salvo em resultados/\n")
