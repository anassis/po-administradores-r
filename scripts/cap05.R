# =============================================================================
# Pesquisa Operacional para Administradores: decisões ótimas com R
# Artur Neves de Assis (2027)
# Capítulo 5 — O método simplex
#
# Código extraído do livro. Testado no R 4.6.2.
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

pivotar <- function(T, linha, coluna) {
  T[linha, ] <- T[linha, ] / T[linha, coluna]
  for (i in seq_len(nrow(T))[-linha])
    T[i, ] <- T[i, ] - T[i, coluna] * T[linha, ]
  T
}
T0 <- rbind(c( 1,  2,  3, 1, 0,  9),
            c( 3,  2,  2, 0, 1, 15),
            c(-1, -9, -1, 0, 0,  0))
dimnames(T0) <- list(c("x4", "x5", "z"), c(paste0("x", 1:5), "LD"))
coluna <- which.min(T0["z", 1:5])                    # entra x2
razoes <- ifelse(T0[1:2, coluna] > 0, T0[1:2, "LD"] / T0[1:2, coluna], Inf)
razoes                                               # teste da razão
T1 <- pivotar(T0, which.min(razoes), coluna)
rownames(T1)[1] <- "x2"
MASS::fractions(T1)

library(lpSolve)
mgrande <- lp("min", c(2, 3), matrix(c(1, 1, 1, 3), 2, byrow = TRUE),
              c(">=", ">="), c(4, 6))
mgrande$solution; mgrande$objval

library(boot)
s <- simplex(a = c(1, 9, 1),
             A1 = rbind(c(1, 2, 3), c(3, 2, 2)),
             b1 = c(9, 15),
             maxi = TRUE)
s$soln
s$value

lp("max", c(1, 9, 1), rbind(c(1, 2, 3), c(3, 2, 2)),
   c("<=", "<="), c(9, 15))$solution
