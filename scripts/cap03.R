# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 3 — Formulação de modelos de programação linear
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


library(lpSolve)
hamb <- lp("min",
           c(72, 54),
           matrix(c(0.18, 0.30,
                    1,    1), nrow = 2, byrow = TRUE),
           c("<=", "="),
           c(0.22, 1))
hamb$solution
hamb$objval


movel <- lp("max",
            c(30, 20),
            matrix(c(2, 1,
                     1, 1,
                     1, 0), nrow = 3, byrow = TRUE),
            c("<=", "<=", "<="),
            c(100, 80, 40))
movel$solution
movel$objval


racao <- lp("min",
            c(1.20, 2.40),
            matrix(c(0.09, 0.46,     # proteína
                     3.3,  3.0,      # energia
                     1,    1),       # consumo máximo
                   nrow = 3, byrow = TRUE),
            c(">=", ">=", "<="),
            c(1.4, 30, 11))
round(racao$solution, 2)
round(racao$objval, 2)


library(ompr)
library(ompr.roi)
library(ROI.plugin.highs)
m <- MIPModel() |>
  add_variable(x[i], i = 1:2, type = "continuous", lb = 0) |>
  set_objective(30 * x[1] + 20 * x[2], "max") |>
  add_constraint(2 * x[1] + x[2] <= 100) |>
  add_constraint(x[1] + x[2] <= 80) |>
  add_constraint(x[1] <= 40)
res <- solve_model(m, with_ROI(solver = "highs"))
get_solution(res, x[i])
objective_value(res)

