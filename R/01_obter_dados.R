# ------------------------------------------------------------
# 01_obter_dados.R
# Baixa as 4 bases do estudo de Detrano et al. (1989) no UCI ML Repository
# Janosi et al. (1989), DOI 10.24432/C52P4X, licenca CC BY 4.0
#   - Cleveland: base principal (treino e validacao cruzada)
#   - Hungria, Suica e VA Long Beach: validacao externa
# IMPORTANTE: usar a versao do UCI, nao o heart.csv do Kaggle
# (o Kaggle recodificou o alvo e as classes ficam invertidas)
# ------------------------------------------------------------

source("R/00_pacotes.R")

base_url <- "https://archive.ics.uci.edu/ml/machine-learning-databases/heart-disease/"
arquivos <- c(
  cleveland = "processed.cleveland.data",
  hungria   = "processed.hungarian.data",
  suica     = "processed.switzerland.data",
  va        = "processed.va.data"
)

dir.create("dados/brutos", recursive = TRUE, showWarnings = FALSE)

# so baixa se ainda nao tiver o arquivo
# (se o download falhar, baixar na mao pelo site do UCI e colocar em dados/brutos/)
for (a in arquivos) {
  destino <- file.path("dados/brutos", a)
  if (!file.exists(destino)) {
    download.file(paste0(base_url, a), destino, mode = "wb")
  }
}

# os arquivos nao tem cabecalho, os nomes vem da documentacao do UCI
nomes <- c("age", "sex", "cp", "trestbps", "chol", "fbs", "restecg",
           "thalach", "exang", "oldpeak", "slope", "ca", "thal", "num")

ler_base <- function(a) {
  # valores ausentes estao marcados com "?"
  read.csv(file.path("dados/brutos", a), header = FALSE, col.names = nomes,
           na.strings = "?")
}

bases <- lapply(arquivos, ler_base)

for (nome in names(bases)) {
  b <- bases[[nome]]
  cat("\n=====", nome, "=====\n")
  cat("Dimensoes:", dim(b), "\n")
  cat("Sem doenca (num = 0):", sum(b$num == 0),
      "| Com doenca (num 1-4):", sum(b$num > 0), "\n")
  cat("Ausentes por variavel:\n")
  print(colSums(is.na(b)))
}

# conferencia que vai pro relatorio: no Cleveland original deve dar
# 164 sem doenca e 139 com doenca (303 pacientes)
saveRDS(bases$cleveland, "dados/cleveland_bruto.rds")
saveRDS(bases[c("hungria", "suica", "va")], "dados/externas_bruto.rds")
