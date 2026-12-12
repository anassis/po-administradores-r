# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Caso integrador II: o plano da safra
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


library(lpSolve)
A <- rbind(uva    = c(1.2, 1.4, 1.6),
           envase = c(6,   3,   2),
           esp    = c(1,   0,   0),
           suco   = c(0,   0,   1))
safra <- lp("max", c(18, 12, 5), A, c("<=", "<=", "<=", ">="),
            c(300, 900, 100, 20), compute.sens = TRUE)
round(safra$solution, 1); safra$objval
round(safra$duals[1:4], 2)          # preços-sombra das restrições


library(ompr); library(ompr.roi); library(ROI.plugin.highs)
turno <- MIPModel() |>
  add_variable(x[i], i = 1:3, lb = 0) |>
  add_variable(y, type = "binary") |>
  set_objective(18 * x[1] + 12 * x[2] + 5 * x[3] - 150 * y, "max") |>
  add_constraint(1.2 * x[1] + 1.4 * x[2] + 1.6 * x[3] <= 300) |>
  add_constraint(6 * x[1] + 3 * x[2] + 2 * x[3] <= 900 + 300 * y) |>
  add_constraint(x[1] <= 100) |>
  add_constraint(x[3] >= 20) |>
  solve_model(with_ROI("highs"))
objective_value(turno); get_solution(turno, y)

