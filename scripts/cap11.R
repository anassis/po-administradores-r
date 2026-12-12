# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 11 — Cadeias de Markov
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


P  <- matrix(c(0.9, 0.1,
               0.7, 0.3), nrow = 2, byrow = TRUE,
             dimnames = list(c("A", "B"), c("A", "B")))
x0 <- c(0.2, 0.8)
x  <- x0
for (n in 1:3) { x <- x %*% P; print(round(x, 4)) }


library(markovchain)
mc <- new("markovchain", transitionMatrix = P, states = c("A", "B"),
          name = "Garrafões")
x0 * mc^3              # distribuição após 3 meses
steadyStates(mc)       # distribuição estacionária


# Figura: Evolução da participação de mercado da distribuidora (estado A) a partir de 20%. A linha tracejada é o estado estacionário, 87,5%.
library(ggplot2)
part <- numeric(13); x <- x0
for (k in 0:12) { part[k + 1] <- x[1]; x <- x %*% P }
ggplot(data.frame(mes = 0:12, A = part), aes(mes, A)) +
  geom_hline(yintercept = 0.875, linetype = 2, colour = "#F28C28") +
  geom_line(colour = "#0B4F6C", linewidth = 0.9) +
  geom_point(colour = "#0B4F6C") +
  scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"),
                     limits = c(0, 1)) +
  labs(x = "Mês", y = "Participação da distribuidora") +
  theme_minimal(base_size = 11)


for (migra in c(0.7, 0.4, 0.2)) {
  Pm <- matrix(c(0.9, 0.1, migra, 1 - migra), 2, byrow = TRUE)
  cat("migração", migra, "-> participação de longo prazo",
      round(migra / (migra + 0.1), 3), "\n")
}

