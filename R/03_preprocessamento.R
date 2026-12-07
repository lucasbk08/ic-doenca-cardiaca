# ------------------------------------------------------------
# 03_preprocessamento.R
# Remove ausentes, binariza o alvo, transforma categoricas em fator
# e cria os folds da validacao cruzada
# ------------------------------------------------------------

source("R/00_pacotes.R")

cleveland <- readRDS("dados/cleveland_bruto.rds")

# ---- criterio de exclusao: ausentes em ca e thal (6 casos) ----
n_antes <- nrow(cleveland)
dados <- cleveland[complete.cases(cleveland), ]
cat("Removidas", n_antes - nrow(dados), "observacoes com ausentes.",
    "Ficaram", nrow(dados), "\n")

# ---- variavel alvo binaria ----
# OBS: o caret considera o PRIMEIRO nivel do fator como classe positiva
# na sensibilidade/especificidade, por isso "doenca" vem primeiro
dados$doenca <- factor(ifelse(dados$num > 0, "doenca", "saudavel"),
                       levels = c("doenca", "saudavel"))
dados$num <- NULL

# ---- categoricas como fator ----
categoricas <- c("sex", "cp", "fbs", "restecg", "exang", "slope", "ca", "thal")
for (v in categoricas) {
  dados[[v]] <- factor(dados[[v]])
}

str(dados)
print(table(dados$doenca))

# ---- normalizacao ----
# A normalizacao z-score das 5 continuas NAO e feita aqui de proposito.
# Ela vai no argumento preProcess = c("center", "scale") do caret::train,
# que estima media e desvio so no treino de cada fold e aplica na validacao
# (evita data leakage). O preProcess so mexe nas colunas numericas,
# entao os fatores ficam como estao.

# ---- folds da validacao cruzada (k = 10, estratificada) ----
# Os mesmos folds sao usados nos 4 modelos, assim da pra comparar
# fold a fold depois (resamples do caret)
set.seed(SEMENTE)
folds <- createFolds(dados$doenca, k = 10, returnTrain = TRUE)

# conferindo se a proporcao de classes ficou parecida em cada fold
print(sapply(folds, function(i) round(mean(dados$doenca[-i] == "doenca"), 2)))

saveRDS(dados, "dados/cleveland_processado.rds")
saveRDS(folds, "dados/folds.rds")
