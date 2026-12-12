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
  de   = c("A", "A", "A", "B", "B", "C", "C", "C", "D", "E", "E", "F"),
  para = c("B", "C", "D", "C", "E", "D", "E", "F", "F", "F", "G", "G"),
  weight = c(3, 5, 6, 2, 7, 4, 6, 8, 5, 3, 4, 6))
parque <- graph_from_data_frame(trechos, directed = FALSE)
arvore <- mst(parque)
as_data_frame(arvore)
sum(E(arvore)$weight)


# Figura: Rede de trechos possíveis do parque tecnológico. Em destaque, a árvore geradora mínima (custo R$ 21 mil).
coords <- rbind(A = c(0, 1), B = c(1.4, 2.2), C = c(1.6, 0.8), D = c(1.2, -0.8),
                E = c(3.4, 2.0), F = c(3.2, 0.0), G = c(4.8, 1.0))
lay <- coords[V(parque)$name, ]
na_arvore <- apply(as_edgelist(parque), 1,
                   function(e) are_adjacent(arvore, e[1], e[2]))
par(mar = c(0, 0, 0, 0))
plot(parque, layout = lay, rescale = FALSE, asp = 0,
     xlim = c(-0.2, 5), ylim = c(-1, 2.4),
     vertex.color = "#0B4F6C", vertex.frame.color = "white",
     vertex.label.color = "white", vertex.label.cex = 1.1,
     vertex.size = 30, edge.label = E(parque)$weight,
     edge.label.color = "grey15", edge.label.cex = 1,
     edge.label.font = 2, edge.label.family = "sans",
     edge.color = ifelse(na_arvore, "#F28C28", "grey80"),
     edge.width = ifelse(na_arvore, 5, 1.5))


shortest_paths(parque, from = "A", to = "G")$vpath[[1]]
distances(parque, "A", "G")


estradas <- data.frame(
  de   = c("A", "A", "B", "B", "C", "C", "D"),
  para = c("B", "C", "C", "D", "D", "E", "E"),
  capacity = c(12, 9, 4, 8, 5, 7, 10))
leite <- graph_from_data_frame(estradas, directed = TRUE)
fm <- max_flow(leite, source = "A", target = "E")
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

