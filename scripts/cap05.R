# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 5 — O método simplex
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


pivotar <- function(T, linha, coluna) {
  T[linha, ] <- T[linha, ] / T[linha, coluna]
  for (i in seq_len(nrow(T))[-linha])
    T[i, ] <- T[i, ] - T[i, coluna] * T[linha, ]
  T
}
iterar <- function(T) {          # uma iteração completa do simplex
  m <- nrow(T) - 1; n <- ncol(T) - 1
  coluna <- which.min(T[m + 1, 1:n])                 # coluna de entrada
  razoes <- ifelse(T[1:m, coluna] > 0,
                   T[1:m, n + 1] / T[1:m, coluna], Inf)
  linha <- which.min(razoes)                         # teste da razão
  T <- pivotar(T, linha, coluna)
  rownames(T)[linha] <- colnames(T)[coluna]
  T
}
T0 <- rbind(c( 1,  2,  1, 1, 0,  8),
            c( 2,  1,  2, 0, 1, 10),
            c(-3, -5, -2, 0, 0,  0))
dimnames(T0) <- list(c("x4", "x5", "z"), c(paste0("x", 1:5), "LD"))
T1 <- iterar(T0)
T2 <- iterar(T1)
MASS::fractions(T2)


library(lpSolve)
mgrande <- lp("min", c(2, 3), matrix(c(1, 1, 1, 3), 2, byrow = TRUE),
              c(">=", ">="), c(4, 6))
mgrande$solution; mgrande$objval


library(boot)
s <- simplex(a = c(3, 5, 2),
             A1 = rbind(c(1, 2, 1), c(2, 1, 2)),
             b1 = c(8, 10),
             maxi = TRUE)
s$soln
s$value


lp("max", c(3, 5, 2), rbind(c(1, 2, 1), c(2, 1, 2)),
   c("<=", "<="), c(8, 10))$solution

