# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 13 — Teoria das filas e simulação
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


mm1 <- function(lambda, mu) {
  rho <- lambda / mu
  c(rho = rho, P0 = 1 - rho, L = rho / (1 - rho), Lq = rho^2 / (1 - rho),
    W = 1 / (mu - lambda), Wq = rho / (mu - lambda))
}
doca <- mm1(lambda = 60, mu = 66)
round(doca, 4)
round(doca[c("W", "Wq")] * 66, 1)      # tempos em horas de expediente


# L e lambda * W devem coincidir
c(L = unname(doca["L"]), lambda_W = 60 * unname(doca["W"]))


mmc <- function(lambda, mu, c) {
  a <- lambda / mu; rho <- a / c
  P0 <- 1 / (sum(a^(0:(c - 1)) / factorial(0:(c - 1))) +
             a^c / (factorial(c) * (1 - rho)))
  Lq <- P0 * a^c * rho / (factorial(c) * (1 - rho)^2)
  Wq <- Lq / lambda; W <- Wq + 1 / mu
  c(rho = rho, P0 = P0, L = lambda * W, Lq = Lq, W = W, Wq = Wq)
}
round(mmc(60, 66, 2), 4)


custos <- sapply(1:3, function(c) {
  m <- if (c == 1) mm1(60, 66) else mmc(60, 66, c)
  equipe <- 2400 * c
  espera <- 90 * 60 * unname(m["W"]) * 66
  c(equipes = c, custo_equipes = equipe, custo_espera = round(espera),
    total = round(equipe + espera), W_horas = round(unname(m["W"]) * 66, 2))
})
t(custos)


set.seed(2027)
demanda <- pmax(0, round(rnorm(10000, mean = 500, sd = 120)))
lucro_medio <- function(Q) {
  vendidos <- pmin(demanda, Q)
  sobra <- Q - vendidos
  mean(40 * vendidos + 10 * sobra - 18 * Q)
}
pedidos <- seq(300, 800, by = 10)
lucros <- sapply(pedidos, lucro_medio)
Q_otimo <- pedidos[which.max(lucros)]
c(Q_otimo = Q_otimo, lucro_esperado = round(max(lucros)))


# Figura: Lucro esperado simulado em função da quantidade encomendada de panetones.
library(ggplot2)
ggplot(data.frame(Q = pedidos, lucro = lucros), aes(Q, lucro)) +
  geom_line(colour = "#0B4F6C", linewidth = 0.9) +
  geom_vline(xintercept = Q_otimo, linetype = 2, colour = "#F28C28") +
  labs(x = "Quantidade encomendada", y = "Lucro esperado (R$)") +
  theme_minimal(base_size = 11)


vend <- pmin(demanda, 580)
lucro_580 <- 40 * vend + 10 * (580 - vend) - 18 * 580
mean(lucro_580 < 0)

