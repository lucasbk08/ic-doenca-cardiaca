# ------------------------------------------------------------
# 02_analise_exploratoria.R
# Analise exploratoria: distribuicoes, classes, ausentes e correlacoes
# ------------------------------------------------------------

source("R/00_pacotes.R")

cleveland <- readRDS("dados/cleveland_bruto.rds")

continuas <- c("age", "trestbps", "chol", "thalach", "oldpeak")
categoricas <- c("sex", "cp", "fbs", "restecg", "exang", "slope", "ca", "thal")

# ---- resumo geral ----
sink("resultados/tabelas/eda_resumo.txt")
cat("=== Estrutura ===\n")
str(cleveland)
cat("\n=== Resumo das variaveis ===\n")
print(summary(cleveland))
cat("\n=== Valores ausentes ===\n")
print(colSums(is.na(cleveland)))
cat("\nLinhas com algum ausente:", sum(!complete.cases(cleveland)), "\n")
cat("\n=== Variavel alvo original (num, 0 a 4) ===\n")
print(table(cleveland$num))
cat("\n=== Alvo binarizado (0 = sem doenca, 1 a 4 = com doenca) ===\n")
print(table(cleveland$num > 0))
print(round(prop.table(table(cleveland$num > 0)) * 100, 1))
sink()

# variavel auxiliar so pros graficos
eda <- cleveland
eda$doenca <- factor(ifelse(eda$num > 0, "com doenca", "sem doenca"),
                     levels = c("sem doenca", "com doenca"))

# ---- balanceamento das classes ----
g <- ggplot(eda, aes(x = doenca, fill = doenca)) +
  geom_bar() +
  labs(x = NULL, y = "Pacientes", title = "Distribuicao da variavel alvo") +
  theme_minimal() + theme(legend.position = "none")
ggsave("resultados/figuras/eda_classes.png", g, width = 5, height = 4, bg = "white")

# ---- variaveis continuas por classe ----
# junta as 5 continuas num formato longo pra fazer um grafico so
longo <- stack(eda[continuas])
longo$doenca <- rep(eda$doenca, times = length(continuas))

g <- ggplot(longo, aes(x = values, fill = doenca)) +
  geom_density(alpha = 0.5) +
  facet_wrap(~ ind, scales = "free") +
  labs(x = NULL, y = "Densidade", fill = NULL,
       title = "Variaveis continuas por classe") +
  theme_minimal()
ggsave("resultados/figuras/eda_continuas.png", g, width = 9, height = 6, bg = "white")

g <- ggplot(longo, aes(x = doenca, y = values, fill = doenca)) +
  geom_boxplot() +
  facet_wrap(~ ind, scales = "free") +
  labs(x = NULL, y = NULL, title = "Boxplots das variaveis continuas") +
  theme_minimal() + theme(legend.position = "none")
ggsave("resultados/figuras/eda_boxplots.png", g, width = 9, height = 6, bg = "white")

# ---- variaveis categoricas por classe ----
longo_cat <- stack(lapply(eda[categoricas], as.character))
longo_cat$doenca <- rep(eda$doenca, times = length(categoricas))
longo_cat <- longo_cat[!is.na(longo_cat$values), ]

g <- ggplot(longo_cat, aes(x = values, fill = doenca)) +
  geom_bar(position = "fill") +
  facet_wrap(~ ind, scales = "free_x") +
  labs(x = "Categoria", y = "Proporcao", fill = NULL,
       title = "Proporcao de doenca por categoria") +
  theme_minimal()
ggsave("resultados/figuras/eda_categoricas.png", g, width = 10, height = 7, bg = "white")

# ---- correlacao entre as continuas (e o alvo) ----
cor_mat <- cor(cbind(cleveland[continuas], doenca = as.numeric(cleveland$num > 0)),
               use = "complete.obs")
write.csv(round(cor_mat, 3), "resultados/tabelas/eda_correlacoes.csv")

cor_longo <- as.data.frame(as.table(cor_mat))
g <- ggplot(cor_longo, aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), size = 3) +
  scale_fill_gradient2(low = "steelblue", mid = "white", high = "firebrick",
                       limits = c(-1, 1)) +
  labs(x = NULL, y = NULL, fill = "r", title = "Correlacao de Pearson") +
  theme_minimal()
ggsave("resultados/figuras/eda_correlacao.png", g, width = 6, height = 5, bg = "white")

cat("Analise exploratoria salva em resultados/\n")
