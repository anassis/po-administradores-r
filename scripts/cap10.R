# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 10 — Programação dinâmica
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


alocar <- function(R, capital) {
  N <- nrow(R); estados <- 0:capital
  m <- matrix(0, N + 1, capital + 1)   # melhor retorno do estágio j em diante
  dec <- matrix(NA, N, capital + 1)
  for (j in N:1) for (u in estados) {
    valores <- sapply(0:u, function(x) R[j, x + 1] + m[j + 1, u - x + 1])
    m[j, u + 1] <- max(valores)
    dec[j, u + 1] <- which.max(valores) - 1
  }
  x <- numeric(N); u <- capital
  for (j in 1:N) { x[j] <- dec[j, u + 1]; u <- u - x[j] }
  list(retorno = m[1, capital + 1], alocacao = x, tabela = m[1:N, ])
}
R <- rbind(c(0, 3, 5, 6, 7),
           c(0, 1, 3, 7, 8),
           c(0, 2, 4, 5, 6))
alocar(R, 4)


beta <- 1 / 1.12
R_desc <- R * beta^(0:2)          # desconta cada linha pelo ano da reforma
res <- alocar(R_desc, 4)
res$alocacao
round(res$retorno, 2)

