# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Caso integrador IV: o centro de enoturismo
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


proj <- data.frame(ativ = LETTERS[1:8],
                   pred = c("", "A", "B", "A", "C", "C,D", "D", "E,F,G"),
                   dur  = c(4, 6, 10, 5, 3, 2, 2, 1))
plano <- cpm(proj$ativ, proj$pred, proj$dur)   # função do Capítulo 12
plano[, c("ativ", "ES", "EF", "folga", "critica")]

