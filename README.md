# Predição de doença cardíaca com aprendizado de máquina supervisionado

Código da minha Iniciação Científica (PIBIC 2026): comparação de modelos de aprendizado de máquina para classificar presença de doença arterial coronariana, olhando ao mesmo tempo para **desempenho preditivo**, **calibração** e **interpretabilidade**, inclusive das predições individuais.

**Aluno:** Lucas Bacil Karam

> Este é um estudo experimental de comparação de métodos com uma base histórica de 297 pacientes. Nenhum modelo daqui é uma ferramenta diagnóstica validada nem deve ser usado em decisões clínicas.

## Pergunta de pesquisa

Qual modelo supervisionado tem o melhor equilíbrio entre desempenho preditivo e interpretabilidade clínica na classificação de doença arterial coronariana, quando avaliado sem vazamento de informação e com explicações individuais das predições?

## Dados

[Heart Disease Dataset do UCI](https://archive.ics.uci.edu/dataset/45/heart+disease) (Detrano et al., 1989; Janosi et al., 1989, DOI [10.24432/C52P4X](https://doi.org/10.24432/C52P4X)), licença CC BY 4.0.

- **Cleveland** (base principal): 303 pacientes, 164 sem doença e 139 com doença. Depois de remover 6 casos com ausentes em `ca` e `thal`: **297 pacientes, 160 sem doença (53,9%) e 137 com doença (46,1%)**.
- **Hungria, Suíça e VA Long Beach**: usadas só como validação externa.

Atenção: é a versão do UCI, não o `heart.csv` do Kaggle. O Kaggle recodificou o alvo, e lá aparecem 138/165 com as classes invertidas.

Os arquivos não ficam no repositório: o script `01_obter_dados.R` baixa direto do UCI. Se o download falhar, baixe os arquivos `processed.*.data` pelo site e coloque em `dados/brutos/`.

## O que o pipeline faz

**Dois cenários de variáveis:** completo (13 preditoras) e sem exames (sem `ca` e `thal`, que só existem depois de fluoroscopia e cintilografia).

**Validação cruzada aninhada:** 10 folds externos (avaliação) × 5 folds internos (grid search). Cada paciente é previsto por um modelo que nunca o viu, nem no treino nem no ajuste de hiperparâmetros. A normalização é estimada só no treino de cada fold.

| Modelo | Pacote | Hiperparâmetros testados |
|---|---|---|
| Regressão logística | `glm` (via caret) | — |
| Regressão logística penalizada | `glmnet` | `alpha` ∈ {0 (ridge), 0,5, 1 (LASSO)}, `lambda` com 20 valores de 0,0001 a 1 |
| Árvore de decisão (CART) | `rpart` | `cp` ∈ {0,001; 0,005; …; 0,100} |
| Random forest | `randomForest` | `mtry` ∈ {2, …, 7}, `ntree` = 500 |
| Gradient boosting | `gbm` | `n.trees` ∈ {100, 200, 300}, `interaction.depth` ∈ {1, 2, 3}, `shrinkage` ∈ {0,01; 0,10} |

**Métricas:** AUC-ROC (principal), sensibilidade, especificidade, acurácia, F1, Brier score e calibração (intercepto, inclinação e curva). Comparação entre modelos por teste t pareado da AUC por fold (Holm) e teste de DeLong.

**Interpretabilidade global:** odds ratios da regressão logística, árvore podada, Mean Decrease Gini/Accuracy, influência relativa do GBM.

**Interpretabilidade individual (SHAP):** valores SHAP na escala log-odds, estimados por amostragem de permutações (Štrumbelj e Kononenko, 2014). A implementação é conferida contra o SHAP exato da regressão logística. O script mede a concordância das explicações dos ensembles com a logística e a estabilidade delas entre folds.

**Validação externa:** os modelos do cenário sem exames, treinados só no Cleveland, são aplicados às bases de Hungria, Suíça e VA.

## Estrutura

```
R/
  00_pacotes.R              instala/carrega pacotes, semente
  01_obter_dados.R          download das 4 bases e conferência das classes
  02_analise_exploratoria.R
  03_preprocessamento.R     ausentes, alvo binário, fatores, folds, bases externas
  funcoes.R                 validação aninhada, métricas, calibração, SHAP
  04_regressao_logistica.R
  04b_regressao_penalizada.R  ridge/LASSO, corrige a calibração da logística
  05_arvore_decisao.R
  06_random_forest.R
  07_gradient_boosting.R
  08_avaliacao.R            métricas, ROC, matrizes, calibração, testes
  09_interpretabilidade.R   OR, árvore, importâncias globais
  10_shap.R                 explicações individuais, concordância, estabilidade
  11_validacao_externa.R    Hungria, Suíça, VA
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

Os pacotes que faltarem são instalados automaticamente. A validação aninhada e o SHAP levam alguns minutos. As versões dos pacotes ficam em `resultados/sessionInfo.txt`.

## Referências principais

- BREIMAN, L. Random Forests. *Machine Learning*, v. 45, n. 1, p. 5–32, 2001.
- DETRANO, R. et al. International application of a new probability algorithm for the diagnosis of coronary artery disease. *American Journal of Cardiology*, v. 64, p. 304–310, 1989.
- FRIEDMAN, J. H. Greedy function approximation: a gradient boosting machine. *The Annals of Statistics*, v. 29, n. 5, p. 1189–1232, 2001.
- LUNDBERG, S. M.; LEE, S.-I. A unified approach to interpreting model predictions. *NeurIPS*, v. 30, 2017.
- RUDIN, C. Stop explaining black box machine learning models for high stakes decisions and use interpretable models instead. *Nature Machine Intelligence*, v. 1, p. 206–215, 2019.
- ŠTRUMBELJ, E.; KONONENKO, I. Explaining prediction models and individual predictions with feature contributions. *Knowledge and Information Systems*, v. 41, p. 647–665, 2014.
- VARMA, S.; SIMON, R. Bias in error estimation when using cross-validation for model selection. *BMC Bioinformatics*, v. 7, 91, 2006.
