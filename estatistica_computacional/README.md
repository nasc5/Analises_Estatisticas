# Comparação de métodos de imputação em R

Este trabalho compara métodos para preencher valores ausentes em uma base de dados de nascidos vivos obtida no DATASUS, referente a 2023. Os procedimentos foram desenvolvidos em R.

## Métodos avaliados

- Média, mediana e moda.
- K-Nearest Neighbors (KNN).
- Bagging.
- Multiple Imputation by Chained Equations (MICE).

A comparação considera validação cruzada, simulação de Monte Carlo e métricas de erro, entre elas o Erro Quadrático Médio (MSE) e o coeficiente de determinação (R²).

## Arquivos de resultados

Os resultados são organizados nos seguintes arquivos CSV:

- `coeficientes_resultados.csv`: coeficientes dos modelos ajustados para cada método.
- `mse_resultados.csv`: valores de MSE por método.
- `r2_resultados.csv`: valores de R² por método.

Na análise realizada, o KNN apresentou o maior R² e o menor MSE entre os métodos comparados. Essa conclusão se refere à base e ao desenho de avaliação utilizados neste trabalho, não a uma superioridade geral do KNN em outros conjuntos de dados.

## Gráficos

Os gráficos foram produzidos com `ggplot2` e incluem boxplots dos coeficientes, do MSE e do R², além de gráficos de barras com as médias das métricas.
