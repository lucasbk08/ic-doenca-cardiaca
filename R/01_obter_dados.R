# ------------------------------------------------------------
# 01_obter_dados.R
# Baixa o Cleveland Heart Disease Dataset do UCI ML Repository
# Janosi et al. (1989), DOI 10.24432/C52P4X, licenca CC BY 4.0
# ------------------------------------------------------------

source("R/00_pacotes.R")

url <- "https://archive.ics.uci.edu/ml/machine-learning-databases/heart-disease/processed.cleveland.data"
arquivo <- "dados/brutos/processed.cleveland.data"

dir.create("dados/brutos", recursive = TRUE, showWarnings = FALSE)

# so baixa se ainda nao tiver o arquivo
# (se o download falhar, da pra baixar na mao pelo site do UCI e colocar em dados/brutos/)
if (!file.exists(arquivo)) {
  download.file(url, arquivo, mode = "wb")
}

# o arquivo nao tem cabecalho, os nomes vem da documentacao do UCI
nomes <- c("age", "sex", "cp", "trestbps", "chol", "fbs", "restecg",
           "thalach", "exang", "oldpeak", "slope", "ca", "thal", "num")

# valores ausentes estao marcados com "?"
cleveland <- read.csv(arquivo, header = FALSE, col.names = nomes,
                      na.strings = "?")

cat("Dimensoes do dataset bruto:", dim(cleveland), "\n")
cat("Valores ausentes por variavel:\n")
print(colSums(is.na(cleveland)))

saveRDS(cleveland, "dados/cleveland_bruto.rds")
