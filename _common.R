# Funções comuns a todos os capítulos (carregadas antes de cada capítulo)
# num(): número no padrão brasileiro (vírgula decimal, ponto de milhar)
num <- function(x, d = 2) {
  format(round(as.numeric(x), d), decimal.mark = ",", big.mark = ".",
         nsmall = 0, scientific = FALSE, trim = TRUE)
}
# nummat(): o mesmo, para uso dentro de fórmulas em LaTeX
nummat <- function(x, d = 2) gsub(",", "{,}", num(x, d), fixed = TRUE)
br <- num
brm <- nummat

# Funções do livro reutilizadas nos casos integradores
# cpm(): caminho crítico (Capítulo 12)
cpm <- function(ativ, pred, dur) {
  preds <- strsplit(pred, ",")
  n <- length(ativ)
  ES <- EF <- numeric(n); names(ES) <- names(EF) <- ativ
  for (i in seq_len(n)) {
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
# mmc(): fila M/M/c (Capítulo 13)
mmc <- function(lambda, mu, c) {
  a <- lambda / mu; rho <- a / c
  P0 <- 1 / (sum(a^(0:(c - 1)) / factorial(0:(c - 1))) +
             a^c / (factorial(c) * (1 - rho)))
  Lq <- P0 * a^c * rho / (factorial(c) * (1 - rho)^2)
  Wq <- Lq / lambda; W <- Wq + 1 / mu
  c(rho = rho, P0 = P0, L = lambda * W, Lq = Lq, W = W, Wq = Wq)
}

# lp_highs(): mesma interface de lpSolve::lp(), resolvida pelo HiGHS (Capítulo 7)
# Use em modelos com variáveis inteiras ou binárias.
lp_highs <- function(direction, objective.in, const.mat, const.dir, const.rhs,
                     int.vec = NULL, binary.vec = NULL,
                     all.int = FALSE, all.bin = FALSE) {
  loadNamespace("ROI.plugin.highs")   # registra o HiGHS no ROI
  n <- length(objective.in)
  tipos <- rep("C", n)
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
