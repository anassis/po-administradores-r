# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 8 — Problemas de transporte e de designação
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


canto_noroeste <- function(oferta, demanda) {
  x <- matrix(0, length(oferta), length(demanda))
  i <- 1; j <- 1
  while (i <= length(oferta) && j <= length(demanda)) {
    q <- min(oferta[i], demanda[j])
    x[i, j] <- q
    oferta[i] <- oferta[i] - q; demanda[j] <- demanda[j] - q
    if (oferta[i] == 0) i <- i + 1 else j <- j + 1
  }
  x
}


library(lpSolve)
frete <- matrix(c( 95, 70, 25,
                  105, 65, 15,
                  100, 80, 35), nrow = 3, byrow = TRUE,
                dimnames = list(c("Cruz Alta", "Passo Fundo", "Ijuí"),
                                c("Rio Grande", "Canoas", "Carazinho")))
oferta  <- c(300, 250, 200)
demanda <- c(400, 200, 150)

inicial <- canto_noroeste(oferta, demanda)
sum(inicial * frete)            # custo da solução inicial (R$ mil)

graos <- lp.transport(frete, "min",
                      row.signs = rep("=", 3), row.rhs = oferta,
                      col.signs = rep("=", 3), col.rhs = demanda)
dimnames(graos$solution) <- dimnames(frete)
graos$solution
graos$objval                    # custo ótimo (R$ mil)


custo <- matrix(c(22, 35, 48, 40,
                  30, 26, 33, 28,
                   0,  0,  0,  0), nrow = 3, byrow = TRUE,
                dimnames = list(c("Canoas", "Gravataí", "Fictícia"),
                                c("Centro", "Aeroporto", "N. Hamburgo",
                                  "S. Leopoldo")))
loc <- lp.transport(custo, "min",
                    row.signs = rep("<=", 3), row.rhs = c(12, 14, 5),
                    col.signs = rep(">=", 4), col.rhs = c(8, 10, 6, 7))
dimnames(loc$solution) <- dimnames(custo)
loc$solution
loc$objval


agua <- matrix(c( 7,  8,  8,
                  9,  7,  8,
                 20, 18, 23), nrow = 3, byrow = TRUE,
               dimnames = list(c("ETA 1", "ETA 2", "Caminhão-pipa"),
                               paste("Município", 1:3)))
abast <- lp.transport(agua, "min",
                      row.signs = rep("<=", 3), row.rhs = c(50, 50, 20),
                      col.signs = rep(">=", 3), col.rhs = c(40, 40, 40))
dimnames(abast$solution) <- dimnames(agua)
abast$solution
abast$objval


horas <- matrix(c(40, 56, 48, 52,
                  44, 46, 54, 50,
                  52, 60, 40, 48,
                  48, 50, 46, 44), nrow = 4, byrow = TRUE,
                dimnames = list(c("Ana", "Bruno", "Carla", "Diego"),
                                c("Vinícola", "Hospital", "Varejo",
                                  "Prefeitura")))
desig <- lp.assign(horas, "min")
dimnames(desig$solution) <- dimnames(horas)
desig$solution
desig$objval

