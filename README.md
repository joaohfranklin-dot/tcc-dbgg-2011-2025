# tcc-dbgg-2011-2025
Scripts em R, RMarkdown e resultados da decomposição contábil da DBGG (2011-2025)
# Decomposição Contábil da DBGG (2011–2025)

Repositório complementar da monografia de graduação em Ciências Econômicas (Universidade de Brasília – UnB), contendo a rotina de extração de dados do SGS/BCB, os cálculos da decomposição contábil da Dívida Bruta do Governo Geral (DBGG) e os resultados detalhados em frequência mensal.

## Visualização do relatório completo (HTML)
👉 **[Clique aqui para abrir o relatório interativo em HTML](https://joaohfranklin-dot.github.io/tcc-dbgg-2011-2025/Decomposicao_DBGG_Completa.Tabela.html)**

## Estrutura dos arquivos
- `Decomposicao_DBGG.R`: script completo em R responsável pela extração automatizada das séries via SGS/BCB, consolidação das tabelas anuais/conjunturais e geração de todos os gráficos do trabalho.
- `Decomposicao_DBGG_V2.Rmd`: documento em RMarkdown utilizado para compilar os resultados mensais e anuais.
- `Decomposicao_DBGG_Completa.Tabela.html`: versão renderizada do relatório para leitura direta no navegador.

## Requisitos para reprodução
O código foi desenvolvido em **R** e utiliza, entre outros, os pacotes `GetBCBData`, `rbcb`, `tidyverse`, `lubridate` e `scales`. As séries são extraídas diretamente da API oficial do Sistema Gerenciador de Séries Temporais do Banco Central do Brasil (SGS/BCB).
