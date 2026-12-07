# ------------------------------------------------------------
# 03_preprocessamento.R
# Cleveland: remove ausentes, binariza o alvo, categoricas viram fator,
# cria os folds externos da validacao aninhada.
# Bases externas: mesmo tratamento, com imputacao usando estatisticas
# do Cleveland (nada das bases externas entra no treino).
# ------------------------------------------------------------

source("R/00_pacotes.R")

cleveland <- readRDS("dados/cleveland_bruto.rds")
externas <- readRDS("dados/externas_bruto.rds")

categoricas <- c("sex", "cp", "fbs", "restecg", "exang", "slope", "ca", "thal")
continuas <- c("age", "trestbps", "chol", "thalach", "oldpeak")

# ---- criterio de exclusao: ausentes em ca e thal (6 casos) ----
n_antes <- nrow(cleveland)
dados <- cleveland[complete.cases(cleveland), ]
cat("Removidas", n_antes - nrow(dados), "observacoes com ausentes.",
    "Ficaram", nrow(dados), "\n")

# ---- variavel alvo binaria ----
# "doenca" vem primeiro de proposito: e a classe positiva nas metricas
binarizar <- function(num) {
  factor(ifelse(num > 0, "doenca", "saudavel"), levels = c("doenca", "saudavel"))
}
dados$doenca <- binarizar(dados$num)
dados$num <- NULL

# ---- categoricas como fator ----
for (v in categoricas) {
  dados[[v]] <- factor(dados[[v]])
}

str(dados)
cat("\nClasses no Cleveland (esperado: 137 doenca, 160 saudavel):\n")
print(table(dados$doenca))

# ---- normalizacao ----
# A normalizacao z-score das continuas NAO e feita aqui de proposito.
# Ela vai no preProcess = c("center", "scale") do caret, estimada so no
# treino de cada fold (evita data leakage). Os fatores nao sao mexidos.

# ---- folds externos da validacao aninhada (k = 10, estratificados) ----
# os mesmos folds sao usados nos 4 modelos e nos 2 cenarios
set.seed(SEMENTE)
folds_externos <- createFolds(dados$doenca, k = 10, returnTrain = TRUE)
print(sapply(folds_externos, function(i) round(mean(dados$doenca[-i] == "doenca"), 2)))

saveRDS(dados, "dados/cleveland_processado.rds")
saveRDS(folds_externos, "dados/folds_externos.rds")

# ============================================================
# Bases externas (Hungria, Suica, VA)
# ============================================================
# - so as variaveis do cenario sem_exames (ca e thal quase todos ausentes)
# - colesterol e pressao iguais a 0 sao erro de registro -> ausente
# - ausentes imputados com mediana (continuas) ou moda (categoricas)
#   calculadas NO CLEVELAND
moda <- function(f) names(which.max(table(f)))
vars_externas <- setdiff(names(dados), c("ca", "thal", "doenca"))

preparar_externa <- function(b) {
  b$chol[b$chol == 0] <- NA
  b$trestbps[b$trestbps == 0] <- NA
  saida <- data.frame(row.names = seq_len(nrow(b)))
  pct_imputado <- c()
  for (v in vars_externas) {
    if (v %in% categoricas) {
      # mesmos niveis do Cleveland; nivel desconhecido vira ausente
      col <- factor(b[[v]], levels = levels(dados[[v]]))
      pct_imputado[v] <- mean(is.na(col)) * 100
      col[is.na(col)] <- moda(dados[[v]])
    } else {
      col <- b[[v]]
      pct_imputado[v] <- mean(is.na(col)) * 100
      col[is.na(col)] <- median(dados[[v]])
    }
    saida[[v]] <- col
  }
  saida$doenca <- binarizar(b$num)
  list(dados = saida, pct_imputado = round(pct_imputado, 1))
}

externas_proc <- lapply(externas, preparar_externa)

imputacao <- sapply(externas_proc, function(e) e$pct_imputado)
cat("\nPercentual imputado por variavel nas bases externas:\n")
print(imputacao)
write.csv(imputacao, "resultados/tabelas/externas_pct_imputado.csv")

saveRDS(lapply(externas_proc, function(e) e$dados), "dados/externas_processadas.rds")
