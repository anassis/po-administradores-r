# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 6 — Dualidade e análise de sensibilidade
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


library(lpSolve)
dual <- lp("min", c(100, 80, 40),
           matrix(c(2, 1, 1,
                    1, 1, 0), nrow = 2, byrow = TRUE),
           c(">=", ">="), c(30, 20))
dual$solution
dual$objval


movel <- lp("max", c(30, 20),
            matrix(c(2, 1, 1, 1, 1, 0), nrow = 3, byrow = TRUE),
            c("<=", "<=", "<="), c(100, 80, 40),
            compute.sens = TRUE)
movel$duals[1:3]          # preços-sombra das três restrições
movel$duals[4:5]          # custos reduzidos de x1 e x2


data.frame(restricao = c("acabamento", "carpintaria", "demanda mesas"),
           preco_sombra = movel$duals[1:3],
           de = movel$duals.from[1:3],
           ate = movel$duals.to[1:3])
data.frame(produto = c("mesa", "estante"),
           margem = c(30, 20),
           de = movel$sens.coef.from,
           ate = movel$sens.coef.to)


lp("max", c(30, 17), matrix(c(2, 1, 1, 1, 1, 0), nrow = 3, byrow = TRUE),
   c("<=", "<=", "<="), c(100, 80, 40))$solution


pivotar <- function(T, linha, coluna) {
  T[linha, ] <- T[linha, ] / T[linha, coluna]
  for (i in seq_len(nrow(T))[-linha])
    T[i, ] <- T[i, ] - T[i, coluna] * T[linha, ]
  T
}
T0 <- rbind(c(-1, -1, 1, 0, -4),
            c(-1, -3, 0, 1, -6),
            c( 2,  3, 0, 0,  0))
T1 <- pivotar(T0, 2, 2)    # sai x4 (LD = -6); entra x2 (razão 3/3 = 1 < 2/1)
T2 <- pivotar(T1, 1, 1)    # sai x3 (LD = -2); entra x1
MASS::fractions(T2)        # a última linha mostra -z no lado direito

