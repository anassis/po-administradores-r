# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 14 — Teoria dos jogos e análise de decisão
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


G <- matrix(c(3, -2, -1,
              3,  2,  3,
              2,  1,  1), nrow = 3, byrow = TRUE)
c(maximin = max(apply(G, 1, min)), minimax = min(apply(G, 2, max)))


library(lpSolve)
estrategia_otima <- function(G) {
  k <- 1 - min(G)                                  # torna a matriz positiva
  res <- lp("min", rep(1, nrow(G)), t(G + k),
            rep(">=", ncol(G)), rep(1, ncol(G)))
  v <- 1 / res$objval
  list(X = res$solution * v, valor = round(v - k, 10))
}
dedos <- matrix(c( 2, -3,  4,
                  -3,  4, -5,
                   4, -5,  6), nrow = 3, byrow = TRUE)
ot <- estrategia_otima(dedos)
MASS::fractions(ot$X)
ot$valor


X <- c(1/6, 1/3, 1/2)
X %*% dedos             # ganho esperado de I contra cada coluna


d <- matrix(c( 0, 10, 20,
              10,  0, 15,
              20, 15,  0), 3,
            dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
pop <- c(A = 0.45, B = 0.35, C = 0.20)
participacao <- function(i, j) {
  sum(sapply(names(pop), function(cid) {
    di <- d[i, cid]; dj <- d[j, cid]
    pop[cid] * if (di < dj) 0.90 else if (di == dj) 0.65 else 0.40
  })) * 100
}
M <- outer(c("A", "B"), c("A", "B", "C"), Vectorize(participacao))
dimnames(M) <- list(c("A1 (I em A)", "A2 (I em B)"),
                    c("B1 (II em A)", "B2 (II em B)", "B3 (II em C)"))
M
c(maximin = max(apply(M, 1, min)), minimax = min(apply(M, 2, max)))


p <- c(alta = 0.4, baixa = 0.6)
resultados <- rbind(nacional = c(1200, -400),
                    regional = c(500, 50),
                    nao_lancar = c(0, 0))
vme <- resultados %*% p
vme
rownames(resultados)[which.max(vme)]


vei <- sum(p * apply(resultados, 2, max)) - max(vme)
vei

