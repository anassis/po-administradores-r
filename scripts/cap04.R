# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 4 — Solução gráfica
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


# Figura: Solução gráfica da moveleira. A região viável está sombreada; as retas tracejadas são curvas de nível de z, e o ótimo está no vértice D.
library(ggplot2)
regiao <- data.frame(x1 = c(0, 40, 40, 20, 0),
                     x2 = c(0, 0, 20, 60, 80))
vert <- data.frame(x1 = c(0, 40, 40, 20, 0), x2 = c(0, 0, 20, 60, 80),
                   rotulo = c("A", "B", "C", "D", "E"))
niveis <- data.frame(z = c(600, 1200, 1800))   # curvas 30x1 + 20x2 = z
ggplot() +
  geom_polygon(data = regiao, aes(x1, x2), fill = "#0B4F6C", alpha = 0.15) +
  geom_abline(intercept = 100, slope = -2, colour = "grey30") + # acabam.
  geom_abline(intercept = 80, slope = -1, colour = "grey30") + # carpint.
  geom_vline(xintercept = 40, colour = "grey30") +   # demanda
  geom_abline(data = niveis, aes(intercept = z / 20, slope = -1.5),
              linetype = 2, colour = "#F28C28") +
  geom_point(data = vert, aes(x1, x2)) +
  geom_text(data = vert, aes(x1, x2, label = rotulo),
            nudge_x = 2.5, nudge_y = 3) +
  annotate("text", x = 52, y = 8, label = "acabamento",
           angle = -55, size = 3.2) +
  annotate("text", x = 70, y = 14, label = "carpintaria",
           angle = -38, size = 3.2) +
  annotate("text", x = 42, y = 75, label = "demanda",
           angle = 90, size = 3.2) +
  coord_cartesian(xlim = c(0, 85), ylim = c(0, 105), expand = FALSE) +
  labs(x = expression(x[1] ~ "(mesas)"),
       y = expression(x[2] ~ "(estantes)")) +
  theme_minimal(base_size = 11)


vert$z <- 30 * vert$x1 + 20 * vert$x2
vert[order(-vert$z), ]


library(lpSolve)
inviavel <- lp("max", c(1, 1), matrix(c(1, 1, 1, 1), 2, byrow = TRUE),
               c("<=", ">="), c(4, 6))
inviavel$status
ilimitado <- lp("max", c(1, 1), matrix(c(1, -1), nrow = 1), "<=", 2)
ilimitado$status

