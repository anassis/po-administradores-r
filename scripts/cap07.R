# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 7 — Programação inteira
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


library(lpSolve)
A <- matrix(c(1, 1,
              5, 9), nrow = 2, byrow = TRUE)
linear  <- lp("max", c(5, 8), A, c("<=", "<="), c(6, 45))
inteiro <- lp("max", c(5, 8), A, c("<=", "<="), c(6, 45), all.int = TRUE)
linear$solution;  linear$objval
inteiro$solution; inteiro$objval


# Figura: Região viável do problema da transportadora. Os pontos são as soluções inteiras viáveis; o ótimo linear (triângulo) fica fora da grade, e o ótimo inteiro está em (0, 5).
library(ggplot2)
regiao <- data.frame(x = c(0, 0, 2.25, 6), y = c(0, 5, 3.75, 0))
grade  <- expand.grid(x = 0:6, y = 0:5)
grade  <- subset(grade, x + y <= 6 & 5 * x + 9 * y <= 45)
ggplot() +
  geom_polygon(data = regiao, aes(x, y), fill = "#0B4F6C", alpha = 0.15) +
  geom_point(data = grade, aes(x, y), colour = "grey40") +
  geom_point(aes(2.25, 3.75), shape = 17, size = 3.5, colour = "#F28C28") +
  geom_point(aes(0, 5), size = 4, colour = "#0B4F6C") +
  annotate("text", x = 2.45, y = 3.95, label = "ótimo linear (2,25; 3,75)",
           hjust = 0, size = 3.5) +
  annotate("text", x = 0.2, y = 5.25, label = "ótimo inteiro (0; 5)",
           hjust = 0, size = 3.5) +
  labs(x = expression(x[1] ~ "(caminhões leves)"),
       y = expression(x[2] ~ "(caminhões pesados)")) +
  theme_minimal(base_size = 11)


obj <- c(11, 5)
A <- matrix(c(4, 6,     # solda
              2, 1),    # pintura
            nrow = 2, byrow = TRUE)
P4 <- lp("max", obj,
         rbind(A, c(1, 0), c(0, 1)),   # x1 <= 5 e x2 >= 1
         c("<=", "<=", "<=", ">="), c(23, 11, 5, 1))
P4$solution; P4$objval


lp_highs <- function(direction, objective.in, const.mat, const.dir, const.rhs,
                     int.vec = NULL, binary.vec = NULL,
                     all.int = FALSE, all.bin = FALSE) {
  loadNamespace("ROI.plugin.highs")   # registra o HiGHS no ROI
  n <- length(objective.in)
  tipos <- rep("C", n)                # C = contínua, I = inteira, B = binária
  if (all.int) tipos[] <- "I"
  if (length(int.vec)) tipos[int.vec] <- "I"
  if (all.bin) tipos[] <- "B"
  if (length(binary.vec)) tipos[binary.vec] <- "B"
  dir <- ifelse(const.dir == "=", "==", const.dir)
  modelo <- ROI::OP(objective.in,
                    ROI::L_constraint(matrix(const.mat, ncol = n), dir, const.rhs),
                    types = tipos, maximum = (direction == "max"))
  s <- ROI::ROI_solve(modelo, solver = "highs")
  list(status = s$status$code, solution = ROI::solution(s),
       objval = ROI::solution(s, "objval"))
}
lp_highs("max", obj, A, c("<=", "<="), c(23, 11), all.int = TRUE)$solution


vpl   <- c(0.90, 1.10, 0.60, 0.50, 1.30)
custo <- c(0.80, 1.00, 0.50, 0.40, 1.20)
restr <- rbind(custo,              # orçamento
               c(-1, 1, 0, 0, 0),  # x2 - x1 <= 0
               c( 0, 1, 0, 0, 1))  # x2 + x5 <= 1
carteira <- lp_highs("max", vpl, restr, c("<=", "<=", "<="), c(2.2, 0, 1),
                     all.bin = TRUE)
carteira$solution; carteira$objval


cenarios <- sapply(c(2.2, 2.5), function(orc)
  lp_highs("max", vpl, restr, c("<=", "<=", "<="), c(orc, 0, 1),
           all.bin = TRUE)$solution)
dimnames(cenarios) <- list(c("Secador", "Armazém", "Frota",
                             "Solar", "Sucos"),
                           c("R$ 2,2 mi", "R$ 2,5 mi"))
cenarios

