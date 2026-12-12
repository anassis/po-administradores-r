# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 15 — Decisão com múltiplos critérios: o método AHP
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


criterios <- c("custo", "cobertura", "servico", "prazo")
C <- matrix(c(1,   2,   3,   5,
              1/2, 1,   2,   4,
              1/3, 1/2, 1,   2,
              1/5, 1/4, 1/2, 1), nrow = 4, byrow = TRUE,
            dimnames = list(criterios, criterios))
C


ahp_pesos <- function(M) {
  e <- eigen(M)
  w <- Re(e$vectors[, 1]); w <- w / sum(w)       # autovetor normalizado
  n <- nrow(M); lmax <- Re(e$values[1])
  IA <- c(0, 0, 0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45, 1.49)[n]
  IC <- (lmax - n) / (n - 1)
  list(pesos = setNames(w, rownames(M)), lambda_max = lmax,
       RC = if (IA > 0) IC / IA else 0)
}
pc <- ahp_pesos(C)
round(pc$pesos, 3); round(pc$RC, 3)


dist <- c("Alfa", "Beta", "Gama")
comissao <- c(16, 13, 18)          # % sobre vendas
pdv      <- c(1200, 700, 1600)     # pontos de venda atendidos
prazo    <- c(45, 30, 60)          # dias para pagar a vinícola
S <- matrix(c(1,   3, 1/2,
              1/3, 1, 1/5,
              2,   5, 1), nrow = 3, byrow = TRUE,
            dimnames = list(dist, dist))     # serviço, par a par
ps <- ahp_pesos(S)
notas <- cbind(custo     = (1 / comissao) / sum(1 / comissao),
               cobertura = pdv / sum(pdv),
               servico   = ps$pesos,
               prazo     = prazo / sum(prazo))
rownames(notas) <- dist
round(notas, 3)
final <- notas %*% pc$pesos
round(final[, 1], 3)


# Figura: Nota final de cada distribuidor conforme o peso dado ao custo.
library(ggplot2)
pesos_custo <- seq(0.2, 0.7, by = 0.05)
sens <- do.call(rbind, lapply(pesos_custo, function(wc) {
  w <- pc$pesos; w[-1] <- w[-1] / sum(w[-1]) * (1 - wc); w[1] <- wc
  data.frame(peso_custo = wc, distribuidor = dist,
             nota = as.vector(notas %*% w))
}))
ggplot(sens, aes(peso_custo, nota, colour = distribuidor)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c(Alfa = "grey55", Beta = "#F28C28",
                                 Gama = "#0B4F6C")) +
  labs(x = "Peso do custo", y = "Nota final", colour = NULL) +
  theme_minimal(base_size = 11)

