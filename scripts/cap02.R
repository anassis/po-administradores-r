# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 2 — R essencial para pesquisa operacional
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


margem <- c(30, 20)          # margem unitária de dois produtos (R$)
quantidade <- c(20, 60)      # quantidades produzidas
margem * quantidade          # multiplicação elemento a elemento
sum(margem * quantidade)     # margem total


A <- matrix(c(2, 1,     # horas de acabamento por unidade
              1, 1),    # horas de carpintaria por unidade
            nrow = 2, byrow = TRUE)
A
A %*% quantidade        # recursos consumidos pelo plano (20, 60)


receita <- function(p) p * (1000 - 20 * p)   # receita em função do preço
receita(20)
receita(c(10, 25, 40))


# install.packages(c("lpSolve", "ggplot2", "pracma", "markovchain",
#                    "igraph", "ompr", "ompr.roi",
#                    "ROI.plugin.highs"))


# source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


library(lpSolve)
modelo <- lp(direction    = "max",
             objective.in = c(30, 20),
             const.mat    = A,
             const.dir    = c("<=", "<="),
             const.rhs    = c(100, 80))
modelo$status
modelo$solution
modelo$objval

