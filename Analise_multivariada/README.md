# Análise multivariada: desempenho das equipes da NFL em 2007

O estudo utiliza o conjunto de dados `NFL2007Standings`, disponível no pacote `Stat2Data` do R, para examinar o desempenho das equipes durante a temporada regular de 2007.

A análise considera indicadores ofensivos, como pontos feitos e touchdowns, e indicadores defensivos, como pontos sofridos. O objetivo é investigar como essas variáveis se relacionam com o desempenho geral das equipes, representado por derrotas, percentual de vitórias e diferença de pontos.

## Métodos utilizados

- Análise de Componentes Principais e Análise Fatorial para estudar a estrutura das variáveis.
- Métodos de agrupamento para identificar grupos de equipes com características semelhantes.
- Correlação Canônica para avaliar a relação entre os conjuntos de indicadores ofensivos e defensivos e as medidas de desempenho.
- Análise Discriminante Linear (LDA) e Quadrática (QDA) para classificar as equipes em três categorias: Superior, Mediano e Pior.

Os modelos discriminantes são avaliados pela precisão de classificação. Os códigos e documentos do estudo estão reunidos neste diretório.

## Material complementar

A explicação dos procedimentos e dos resultados está disponível no [documento em PDF](https://drive.google.com/file/d/1QoYRCR6XX9QxsFd3gAJbdZJIUM6vWQff/view?usp=sharing).
