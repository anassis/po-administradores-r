# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Caso integrador III: o clube de assinantes
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


P <- matrix(c(0.80, 0.20,
              0.30, 0.70), nrow = 2, byrow = TRUE,
            dimnames = list(c("ativo", "pausado"), c("ativo", "pausado")))
estacionario <- function(P) {          # resolve pi P = pi, soma = 1
  n <- nrow(P)
  A <- rbind(t(P) - diag(n), rep(1, n))
  qr.solve(A, c(rep(0, n), 1))
}
pi0 <- estacionario(P); round(pi0, 3)


P2 <- P; P2["pausado", ] <- c(0.40, 0.60)
pi1 <- estacionario(P2)
ganho <- 2000 * (pi1[1] - pi0[1]) * 90       # R$ por mês
round(pi1, 3); round(ganho)

