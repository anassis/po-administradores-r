# Manual de Pesquisa Operacional para Administradores com R

Scripts em R do livro **Manual de Pesquisa Operacional para Administradores com R: da formulação do problema à decisão ótima, com modelos, código e leitura gerencial**, de Artur Neves de Assis (2027).

Cada arquivo da pasta `scripts/` reúne, em ordem, todo o código de um capítulo ou caso integrador. Os scripts rodam sozinhos, sem depender uns dos outros; todos carregam o arquivo `_common.R`, com as funções comuns do livro.

## Como usar

1. Instale o [R](https://cran.r-project.org) (versão 4.6 ou superior) e o [RStudio](https://posit.co/download/rstudio-desktop/).
2. Rode `instalar-pacotes.R` uma vez.
3. Defina a pasta do repositório como diretório de trabalho (no RStudio, abra o projeto ou use `setwd()`).
4. Abra o script do capítulo e execute linha por linha (Ctrl + Enter), acompanhando o texto do livro.

## Conteúdo

| Script | Capítulo |
|---|---|
| `cap02.R` | 2. R essencial para pesquisa operacional |
| `cap03.R` | 3. Formulação de modelos de programação linear |
| `cap04.R` | 4. Solução gráfica |
| `cap05.R` | 5. O método simplex |
| `cap06.R` | 6. Dualidade e análise de sensibilidade |
| `cap07.R` | 7. Programação inteira |
| `cap08.R` | 8. Problemas de transporte e de designação |
| `cap09.R` | 9. Programação não linear |
| `cap10.R` | 10. Programação dinâmica |
| `cap11.R` | 11. Cadeias de Markov |
| `cap12.R` | 12. Análise de redes (inclui CPM e PERT) |
| `cap13.R` | 13. Teoria das filas e simulação |
| `cap14.R` | 14. Teoria dos jogos e análise de decisão |
| `cap15.R` | 15. Decisão com múltiplos critérios: o método AHP |
| `cap16.R` | 16. Do modelo à decisão: como comunicar resultados |
| `caso2.R` a `caso5.R` | Casos integradores II a V (Vinícola Encosta Alta) |
| `apendiceB-respostas.R` | Respostas numéricas dos exercícios |

O Capítulo 1 e o Caso integrador I não têm código.

## Modelos inteiros

Os modelos com variáveis inteiras ou binárias usam `lp_highs()`, definida em `_common.R`. Ela tem a mesma interface de `lpSolve::lp()`, mas resolve o problema com o HiGHS. O motivo está no Capítulo 7 do livro: o motor embutido no lpSolve 5.6.23 às vezes devolve soluções inteiras piores que a ótima, sem aviso.

## Ambiente de teste

Todos os scripts foram executados no R 4.6.2. As versões dos pacotes estão em `sessionInfo.txt`.

## Créditos e licença

A obra é uma reescrita ampliada da *Apostila de Pesquisa Operacional com R* (Assis, 2016). A sequência de tópicos segue, em linhas gerais, Bronson e Naadimuthu (1997), *Schaum's Outline of Operations Research*, 2. ed., McGraw-Hill; os poucos exemplos derivados dessa obra trazem o crédito no livro. Os casos, os dados e o código são do autor.

O **código** está sob a licença MIT (ver `LICENSE`). O **texto do livro** não faz parte deste repositório e não está coberto por essa licença.
