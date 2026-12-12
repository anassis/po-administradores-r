# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 12 — Análise de redes
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


library(igraph)
trechos <- data.frame(
  de   = c("A", "A", "A", "A", "B", "C", "C", "D", "D", "D", "E", "E", "F"),
  para = c("B", "C", "D", "E", "D", "D", "G", "E", "F", "G", "F", "G", "G"),
  weight = c(2, 4, 1, 10, 1, 4, 3, 7, 10, 7, 8, 5, 3))
parque <- graph_from_data_frame(trechos, directed = FALSE)
arvore <- mst(parque)
as_data_frame(arvore)
sum(E(arvore)$weight)


# Figura: Rede de trechos possíveis do parque tecnológico. Em destaque, a árvore geradora mínima (custo R$ 17 mil).
coords <- rbind(A = c(0, 1), B = c(1, 2), C = c(1, 0), D = c(1.5, 1),
                E = c(3, 2), F = c(3, 0.6), G = c(2.4, -0.2))
lay <- coords[V(parque)$name, ]
na_arvore <- apply(as_edgelist(parque), 1,
                   function(e) are_adjacent(arvore, e[1], e[2]))
plot(parque, layout = lay, vertex.color = "#0B4F6C", vertex.label.color = "white",
     vertex.size = 18, edge.label = E(parque)$weight, edge.label.color = "grey20",
     edge.color = ifelse(na_arvore, "#F28C28", "grey75"),
     edge.width = ifelse(na_arvore, 4, 1.5))


shortest_paths(parque, from = "A", to = "G")$vpath[[1]]
distances(parque, "A", "G")


estradas <- data.frame(
  de   = c("A", "A", "A", "B", "D", "B", "C", "C"),
  para = c("B", "C", "D", "D", "B", "C", "B", "D"),
  capacity = c(10, 7, 8, 4, 4, 5, 5, 10))
leite <- graph_from_data_frame(estradas, directed = TRUE)
fm <- max_flow(leite, source = "A", target = "D")
fm$value
cbind(estradas[, 1:3], fluxo = fm$flow)


proj <- data.frame(
  ativ = LETTERS[1:8],
  pred = c("", "A", "A", "B", "B", "C,D", "D", "E,F,G"),
  a = c(2, 1, 3, 3, 5, 1, 2, 1),
  m = c(3, 2, 4, 5, 8, 2, 3, 2),
  b = c(4, 3, 8, 7, 17, 3, 4, 3))
proj$te  <- (proj$a + 4 * proj$m + proj$b) / 6
proj$var <- ((proj$b - proj$a) / 6)^2

cpm <- function(ativ, pred, dur) {
  preds <- strsplit(pred, ",")
  n <- length(ativ)
  ES <- EF <- numeric(n); names(ES) <- names(EF) <- ativ
  for (i in seq_len(n)) {             # atividades em ordem topológica
    p <- preds[[i]]
    ES[i] <- if (length(p) == 0) 0 else max(EF[p])
    EF[i] <- ES[i] + dur[i]
  }
  LF <- LS <- rep(max(EF), n); names(LF) <- names(LS) <- ativ
  for (i in n:1) {
    suc <- ativ[sapply(preds, function(p) ativ[i] %in% p)]
    LF[i] <- if (length(suc) == 0) max(EF) else min(LS[suc])
    LS[i] <- LF[i] - dur[i]
  }
  data.frame(ativ, dur, ES, EF, LS, LF, folga = LS - ES,
             critica = abs(LS - ES) < 1e-9)
}
tab <- cpm(proj$ativ, proj$pred, proj$te)
tab$dur <- round(tab$dur, 2)
tab
prazo <- max(tab$EF); prazo


critico <- tab$critica
media <- sum(proj$te[critico])
dp <- sqrt(sum(proj$var[critico]))
c(media = media, desvio = round(dp, 2))
pnorm(18, mean = media, sd = dp)       # P(concluir em até 18 semanas)

