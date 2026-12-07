# ------------------------------------------------------------
# funcoes.R
# Funcoes usadas por varios scripts:
#   - validacao cruzada aninhada
#   - metricas (discriminacao e calibracao)
#   - SHAP por amostragem de permutacoes
# ------------------------------------------------------------

source("R/00_pacotes.R")

dados <- readRDS("dados/cleveland_processado.rds")
folds_externos <- readRDS("dados/folds_externos.rds")

# Dois cenarios: com todas as variaveis e sem os exames de imagem
# (ca = fluoroscopia, thal = cintilografia), que so existem quando o
# paciente ja esta em investigacao de DAC
EXAMES <- c("ca", "thal")
cenarios <- list(
  completo   = dados,
  sem_exames = dados[, !names(dados) %in% EXAMES]
)

# Transforma as categoricas em dummies (0/1), uma coluna por nivel
# menos a referencia. Usado na regressao penalizada (glmnet so aceita
# matriz numerica) e na validacao externa dela.
dummificar <- function(d) {
  mm <- model.matrix(doenca ~ ., data = d)[, -1, drop = FALSE]
  data.frame(mm, doenca = d$doenca, check.names = FALSE)
}

# laco interno: 5 folds, escolhe hiperparametros pela AUC
controle_interno <- trainControl(
  method = "cv", number = 5,
  classProbs = TRUE, summaryFunction = twoClassSummary
)

# pro modelo final (treinado com todos os dados, usado na
# interpretabilidade e na validacao externa): CV 10-fold pra escolher
# os hiperparametros
controle_final <- trainControl(
  method = "cv", number = 10,
  classProbs = TRUE, summaryFunction = twoClassSummary
)

# ============================================================
# Validacao cruzada aninhada
# ============================================================
# Laco externo (10 folds, fixos no script 03): cada fold externo fica
# totalmente de fora do ajuste e so e usado pra medir desempenho.
# Laco interno (5 folds, dentro do treino externo): o caret faz o grid
# search e escolhe os hiperparametros.
# A normalizacao (preProcess) e estimada so com os dados de treino.
validacao_aninhada <- function(d, metodo, grade = NULL, ...) {
  x <- d[, names(d) != "doenca"]
  y <- d$doenca

  oof <- list()
  params <- list()
  modelos_fold <- list()

  for (i in seq_along(folds_externos)) {
    treino <- folds_externos[[i]]
    teste <- setdiff(seq_len(nrow(d)), treino)

    set.seed(SEMENTE + i)
    ajuste <- train(
      x = x[treino, , drop = FALSE], y = y[treino],
      method = metodo, metric = "ROC",
      preProcess = c("center", "scale"),
      tuneGrid = grade, trControl = controle_interno, ...
    )

    prob <- predict(ajuste, x[teste, , drop = FALSE], type = "prob")$doenca
    oof[[i]] <- data.frame(id = teste, fold = i, obs = y[teste], prob = prob)
    params[[i]] <- cbind(fold = i, ajuste$bestTune)
    modelos_fold[[i]] <- ajuste
    cat("  fold externo", i, "ok\n")
  }

  set.seed(SEMENTE)
  final <- train(
    x = x, y = y, method = metodo, metric = "ROC",
    preProcess = c("center", "scale"),
    tuneGrid = grade, trControl = controle_final, ...
  )

  list(
    oof = do.call(rbind, oof),          # predicoes fora do fold (1 por paciente)
    params = do.call(rbind, params),    # hiperparametro escolhido em cada fold
    modelos_fold = modelos_fold,        # usado na estabilidade do SHAP
    final = final                       # modelo final com todos os dados
  )
}

# ============================================================
# Metricas
# ============================================================
roc_obj <- function(obs, prob) {
  roc(response = obs, predictor = prob,
      levels = c("saudavel", "doenca"), direction = "<", quiet = TRUE)
}

metricas <- function(obs, prob, limiar = 0.5) {
  pred_doenca <- prob >= limiar
  real_doenca <- obs == "doenca"
  vp <- sum(pred_doenca & real_doenca)
  vn <- sum(!pred_doenca & !real_doenca)
  fp <- sum(pred_doenca & !real_doenca)
  fn <- sum(!pred_doenca & real_doenca)

  sens <- vp / (vp + fn)
  espec <- vn / (vn + fp)
  prec <- vp / (vp + fp)   # NaN se o modelo nao previu nenhum positivo

  c(
    AUC = as.numeric(auc(roc_obj(obs, prob))),
    Sensibilidade = sens,
    Especificidade = espec,
    Acuracia = (vp + vn) / length(obs),
    F1 = 2 * prec * sens / (prec + sens),
    Brier = mean((prob - real_doenca)^2)
  )
}

# Calibracao: regride o desfecho no logito da probabilidade prevista.
# Calibracao perfeita = intercepto 0 e inclinacao 1.
# Inclinacao < 1 = probabilidades extremas demais (sobreajuste).
calibracao <- function(obs, prob) {
  y <- as.integer(obs == "doenca")
  lp <- qlogis(pmin(pmax(prob, 0.001), 0.999))
  c(
    intercepto = unname(coef(glm(y ~ 1, offset = lp, family = binomial))[1]),
    inclinacao = unname(coef(glm(y ~ lp, family = binomial))[2])
  )
}

# ============================================================
# SHAP por amostragem de permutacoes
# ============================================================
# Algoritmo de Strumbelj e Kononenko (2014), o mesmo usado pelo
# pacote fastshap. Pra cada paciente x e variavel j:
#   1. sorteia uma ordem aleatoria das variaveis e um paciente z do fundo
#   2. monta dois pacientes "misturados": as variaveis que vem antes de j
#      na ordem vem de x, o resto vem de z. Um com x_j, outro com z_j
#   3. a diferenca entre as predicoes dos dois e uma amostra da
#      contribuicao de j; a media de M amostras estima o valor SHAP
# As contribuicoes sao na escala log-odds (logito), que e a escala em que
# a regressao logistica e aditiva. Assim da pra comparar com o valor
# exato da regressao logistica.
logito_doenca <- function(modelo, d) {
  p <- predict(modelo, d, type = "prob")$doenca
  qlogis(pmin(pmax(p, 0.001), 0.999))
}

shap_amostral <- function(modelo, x_explicar, x_fundo, M = 50, semente = SEMENTE) {
  set.seed(semente)
  vars <- names(x_explicar)
  p <- length(vars)
  resultado <- matrix(NA_real_, nrow(x_explicar), p,
                      dimnames = list(NULL, vars))

  for (i in seq_len(nrow(x_explicar))) {
    x <- x_explicar[i, , drop = FALSE]
    blocos <- list()

    for (j in seq_len(p)) {
      z <- x_fundo[sample(nrow(x_fundo), M, replace = TRUE), , drop = FALSE]
      # posicao de cada variavel numa permutacao aleatoria (uma por linha)
      posicao <- t(replicate(M, sample(p)))
      antes_de_j <- posicao < posicao[, j]

      com_j <- z
      sem_j <- z
      for (k in seq_len(p)) {
        usar_x_sem <- antes_de_j[, k]
        usar_x_com <- if (k == j) rep(TRUE, M) else usar_x_sem
        sem_j[[k]][usar_x_sem] <- x[[k]]
        com_j[[k]][usar_x_com] <- x[[k]]
      }
      blocos[[j]] <- rbind(com_j, sem_j)
    }

    todos <- do.call(rbind, blocos)
    f <- logito_doenca(modelo, todos)
    # cada bloco tem M linhas "com" seguidas de M linhas "sem"
    f <- matrix(f, nrow = 2 * M)
    resultado[i, ] <- colMeans(f[1:M, , drop = FALSE] - f[(M + 1):(2 * M), , drop = FALSE])
  }
  resultado
}

# Valor SHAP EXATO da regressao logistica (escala log-odds):
# contribuicao de j = beta_j * (x_j - media de x_j). Variaveis categoricas
# viram varias dummies, entao a contribuicao delas e a soma das dummies.
shap_exato_logistica <- function(glm_ajustado) {
  X <- model.matrix(glm_ajustado)
  b <- coef(glm_ajustado)
  b[is.na(b)] <- 0
  contrib <- sweep(X, 2, colMeans(X)) %*% diag(b)
  colnames(contrib) <- colnames(X)
  termos <- attr(terms(glm_ajustado), "term.labels")
  variavel_da_coluna <- c("(Intercept)", termos)[attr(X, "assign") + 1]
  res <- sapply(termos, function(t) rowSums(contrib[, variavel_da_coluna == t, drop = FALSE]))
  res
}
