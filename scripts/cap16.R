# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 16 — Do modelo à decisão: como comunicar resultados
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


library(lpSolve)
A <- rbind(c(1.2, 1.4, 1.6), c(6, 3, 2), c(1, 0, 0), c(0, 0, 1))
dir <- c("<=", "<=", "<=", ">=")
base <- lp("max", c(18, 12, 5), A, dir, c(300, 900, 100, 20),
           compute.sens = TRUE)
turno <- lp("max", c(18, 12, 5), A, dir, c(300, 1200, 100, 20))
uva60 <- lp("max", c(18, 12, 5), A, dir, c(360, 900, 100, 20))
cenarios <- c(Base = base$objval,
              "Segundo turno" = turno$objval - 150,
              "Mais 60 t de uva" = uva60$objval - 60 * 3)
round(cenarios)


# Figura: Margem líquida da safra em cada cenário (R$ mil).
library(ggplot2)
df <- data.frame(cenario = factor(names(cenarios), levels = names(cenarios)),
                 margem = as.numeric(cenarios))
ggplot(df, aes(cenario, margem)) +
  geom_col(fill = c("grey60", "grey60", "#0B4F6C"), width = 0.6) +
  geom_text(aes(label = format(round(margem), big.mark = ".")),
            vjust = -0.4, size = 3.5) +
  labs(x = NULL, y = "Margem (R$ mil)") +
  coord_cartesian(ylim = c(0, 3600)) +
  theme_minimal(base_size = 11)

