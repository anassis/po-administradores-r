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


A2 <- rbind(uva    = c(1.2, 1.4, 1.6,    0),
            envase = c(6,   3,   2,   -300),   # 6x1 + 3x2 + 2x3 - 300y <= 900
            esp    = c(1,   0,   0,      0),
            suco   = c(0,   0,   1,      0))
turno <- lp_highs("max", c(18, 12, 5, -150), A2, c("<=", "<=", "<=", ">="),
                  c(300, 900, 100, 20), binary.vec = 4)  # Capítulo 7
round(turno$solution, 1); turno$objval


dir <- c("<=", "<=", "<=", ">=")
sem <- lp("max", c(18, 12, 5), A, dir, c(300,  900, 100, 20))   # sem turno
com <- lp("max", c(18, 12, 5), A, dir, c(300, 1200, 100, 20))   # com turno
c(sem_turno = sem$objval, com_turno = com$objval - 150)

