# Predição de doença cardíaca com aprendizado de máquina supervisionado

Código da minha Iniciação Científica (PIBIC 2026): comparação de modelos de aprendizado de máquina para classificar presença de doença arterial coronariana, olhando ao mesmo tempo para **desempenho preditivo** e **interpretabilidade clínica**.

**Aluno:** Lucas Bacil Karam

## Pergunta de pesquisa

Qual modelo de aprendizado de máquina supervisionado tem o melhor equilíbrio entre desempenho preditivo e interpretabilidade na classificação de doença cardíaca coronariana a partir de variáveis clínicas?

## Dados

[Cleveland Heart Disease Dataset](https://archive.ics.uci.edu/dataset/45/heart+disease) (Detrano et al., 1989; Janosi et al., 1989, DOI [10.24432/C52P4X](https://doi.org/10.24432/C52P4X)), licença CC BY 4.0.

- 303 pacientes, 13 preditoras + alvo `num` (0 a 4)
- Alvo binarizado: 0 = sem doença, 1–4 = com doença
- 6 observações com ausentes em `ca` e `thal` são removidas → **297 observações** (137 sem doença, 160 com doença)

O arquivo não fica no repositório: o script `01_obter_dados.R` baixa direto do UCI. Se o download falhar, baixe `processed.cleveland.data` pelo site e coloque em `dados/brutos/`.

## Modelos

| Modelo | Pacote | Hiperparâmetros testados |
|---|---|---|
| Regressão logística | `glm` (via caret) | — |
| Árvore de decisão (CART) | `rpart` | `cp` ∈ {0,001; 0,005; …; 0,100} |
| Random forest | `randomForest` | `mtry` ∈ {2, …, 7}, `ntree` = 500 |
| Gradient boosting | `gbm` | `n.trees` ∈ {100, 200, 300}, `interaction.depth` ∈ {1, 2, 3}, `shrinkage` ∈ {0,01; 0,10} |

Todos treinados com `caret`, validação cruzada estratificada 10-fold (os **mesmos folds** para os quatro modelos), escolha de hiperparâmetros pela AUC e `set.seed(42)`.

A normalização z-score das variáveis contínuas é feita pelo `preProcess` do caret, que estima média e desvio só no treino de cada fold (evita *data leakage*). As categóricas entram como fator e não são normalizadas.

## Métricas

AUC-ROC (principal), sensibilidade, especificidade, acurácia e F1, calculadas em cada fold de validação. Também são geradas:

- curvas ROC sobrepostas com as predições de validação (out-of-fold) e IC 95% da AUC;
- matrizes de confusão com limiar 0,5, também nas predições de validação;
- comparação entre modelos fold a fold (`resamples` + teste t pareado) e teste de DeLong entre as curvas ROC.

## Interpretabilidade

- Regressão logística: odds ratios com IC 95% (modelo reajustado sem normalização, para o OR ficar na unidade clínica original);
- Árvore: árvore podada com o `cp` escolhido, desenhada com `rpart.plot`;
- Random forest: Mean Decrease Gini e Mean Decrease Accuracy;
- Gradient boosting: influência relativa;
- Comparação dos rankings de importância entre os modelos (correlação de Spearman).

## Estrutura

```
R/
  00_pacotes.R              instala/carrega pacotes, semente
  01_obter_dados.R          download do dataset
  02_analise_exploratoria.R
  03_preprocessamento.R     ausentes, alvo binário, fatores, folds
  funcoes.R                 métricas e trainControl usados nos modelos
  04_regressao_logistica.R
  05_arvore_decisao.R
  06_random_forest.R
  07_gradient_boosting.R
  08_avaliacao.R            métricas, ROC, matrizes, testes
  09_interpretabilidade.R   OR, árvore, importâncias
run_all.R                   roda tudo na ordem
resultados/
  figuras/                  gráficos (.png)
  tabelas/                  tabelas (.csv / .txt)
```

## Como rodar

Precisa do R (≥ 4.1). Na pasta raiz do projeto:

```r
source("run_all.R")
```

Os pacotes que faltarem são instalados automaticamente. Os scripts também podem ser rodados um por um, na ordem dos números.

## Referências principais

- BREIMAN, L. Random Forests. *Machine Learning*, v. 45, n. 1, p. 5–32, 2001.
- DETRANO, R. et al. International application of a new probability algorithm for the diagnosis of coronary artery disease. *American Journal of Cardiology*, v. 64, p. 304–310, 1989.
- FRIEDMAN, J. H. Greedy function approximation: a gradient boosting machine. *The Annals of Statistics*, v. 29, n. 5, p. 1189–1232, 2001.
- KUHN, M. Building Predictive Models in R Using the caret Package. *Journal of Statistical Software*, v. 28, n. 5, 2008.
- RUDIN, C. Stop explaining black box machine learning models for high stakes decisions and use interpretable models instead. *Nature Machine Intelligence*, v. 1, p. 206–215, 2019.
