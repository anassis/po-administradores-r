# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Apêndice B — Respostas dos exercícios
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


library(lpSolve)


A2 <- matrix(c(1, 3, 4, 2), 2, byrow = TRUE)
c2 <- A2 %*% c(2, 3)
e23 <- lp("max", c(4, 5), A2, c("<=", "<="), c(12, 16))


e31 <- lp("max", c(1800, 1200), matrix(c(3, 2, 1, 2), 2, byrow = TRUE), c("<=", "<="), c(240, 160))
e32 <- lp("min", c(5, 8), matrix(c(0.3, 0.6, 1, 1), 2, byrow = TRUE), c(">=", "="), c(0.45, 1))
e33 <- lp("max", c(18, 20), matrix(c(2, 1, 1, 1, 1, 0), 3, byrow = TRUE), rep("<=", 3), c(100, 80, 40))


e52 <- lp("max", c(5, 4), matrix(c(6, 4, 1, 2), 2, byrow = TRUE), c("<=", "<="), c(24, 6))
e53 <- lp("max", c(3, 5, 2), rbind(c(1, 2, 1), c(2, 1, 2)),
          c("<=", "<="), c(12, 10))


d61 <- lp("min", c(24, 6), matrix(c(6, 1, 4, 2), 2, byrow = TRUE), c(">=", ">="), c(5, 4))
Ah <- matrix(c(0.18, 0.30, 1, 1), 2, byrow = TRUE)
h62 <- lp("min", c(72, 54), Ah, c("<=", "="), c(0.22, 1), compute.sens = TRUE)
h62b <- lp("min", c(72, 54), Ah, c("<=", "="), c(0.23, 1))
m63 <- lp("max", c(30, 20), matrix(c(2, 1, 1, 1, 1, 0), 3, byrow = TRUE), rep("<=", 3), c(100, 90, 40))


e1l <- lp("max", c(5, 4), matrix(c(6, 4, 1, 2), 2, byrow = TRUE), c("<=", "<="), c(24, 6))
e1i <- lp_highs("max", c(5, 4), matrix(c(6, 4, 1, 2), 2, byrow = TRUE), c("<=", "<="), c(24, 6), all.int = TRUE)
cob <- matrix(c(1,1,0,0, 1,0,1,0, 0,1,1,1, 0,0,1,1, 1,0,0,1), 5, byrow = TRUE)
e2  <- lp_highs("min", c(40, 30, 35, 25), cob, rep(">=", 5), rep(1, 5), all.bin = TRUE)
restr3 <- rbind(c(0.8, 1, 0.5, 0.4, 1.2), c(-1,1,0,0,0), c(0,1,0,0,1), c(0,0,1,-1,0))
e3  <- lp_highs("max", c(0.9, 1.1, 0.6, 0.5, 1.3), restr3, c("<=","<=","<=","="), c(2.2,0,1,0), all.bin = TRUE)


canto_noroeste <- function(oferta, demanda) {
  x <- matrix(0, length(oferta), length(demanda)); i <- 1; j <- 1
  while (i <= length(oferta) && j <= length(demanda)) {
    q <- min(oferta[i], demanda[j]); x[i, j] <- q
    oferta[i] <- oferta[i] - q; demanda[j] <- demanda[j] - q
    if (oferta[i] == 0) i <- i + 1 else j <- j + 1 }
  x }
cb <- matrix(c(10, 14, 8, 16, 12, 9), 2, byrow = TRUE)
e81 <- lp.transport(cb, "min", rep("=", 2), c(120, 80), rep("=", 3), c(70, 90, 40))
nw81 <- sum(canto_noroeste(c(120, 80), c(70, 90, 40)) * cb)
agua <- matrix(c(7, 8, 8, 9, 7, 8, 20, 18, 23), 3, byrow = TRUE)
e82 <- lp.transport(agua, "min", rep("<=", 3), c(50, 60, 10), rep(">=", 3), c(40, 40, 40))
notas <- matrix(c(7, 9, 6, 8, 7, 9, 9, 8, 7), 3, byrow = TRUE)
e83 <- lp.assign(notas, "max")


secao_aurea <- function(f, a, b, tol = 1e-4, maximo = TRUE) {
  r <- (sqrt(5) - 1) / 2; g <- if (maximo) function(x) -f(x) else f
  x1 <- b - r * (b - a); x2 <- a + r * (b - a); it <- 0
  while (b - a > tol) { it <- it + 1
    if (g(x1) < g(x2)) { b <- x2; x2 <- x1; x1 <- b - r * (b - a) }
    else { a <- x1; x1 <- x2; x2 <- a + r * (b - a) } }
  c(x = (a + b) / 2, f = f((a + b) / 2), iteracoes = it) }
e91 <- secao_aurea(function(x) 20 * x - x^2, 0, 15, tol = 0.001)
e92 <- optimize(function(p) (p - 40) * (800 - 4 * p), c(40, 200), maximum = TRUE)
C <- function(Q) 2400 / Q * 50 + Q / 2 * 6


alocar <- function(R, capital) {
  N <- nrow(R); m <- matrix(0, N + 1, capital + 1); dec <- matrix(NA, N, capital + 1)
  for (j in N:1) for (u in 0:capital) {
    v <- sapply(0:u, function(x) R[j, x + 1] + m[j + 1, u - x + 1])
    m[j, u + 1] <- max(v); dec[j, u + 1] <- which.max(v) - 1 }
  x <- numeric(N); u <- capital
  for (j in 1:N) { x[j] <- dec[j, u + 1]; u <- u - x[j] }
  list(retorno = m[1, capital + 1], alocacao = x) }
R <- rbind(c(0, 3, 5, 6, 7), c(0, 1, 3, 7, 8), c(0, 2, 4, 5, 6))
e101 <- alocar(R, 3)
Rc <- rbind(c(0, 4, 7, 9, 10, 10), c(0, 3, 6, 9, 11, 12), c(0, 5, 8, 9, 9, 9))
e102 <- alocar(Rc, 5)
e103 <- alocar(R * (1 / 1.3)^(0:2), 4)


P1 <- matrix(c(0.85, 0.15, 0.10, 0.90), 2, byrow = TRUE)
x4 <- c(0.35, 0.65); for (k in 1:4) x4 <- x4 %*% P1


library(igraph)
tr <- data.frame(de = c("A","A","A","B","B","C","C","C","D","E","E","F"),
                 para = c("B","C","D","C","E","D","E","F","F","F","G","G"),
                 weight = c(3,5,6,2,7,4,6,2,5,3,4,6))
a121 <- mst(graph_from_data_frame(tr, directed = FALSE))
es <- data.frame(de = c("A","A","B","B","C","C","D"), para = c("B","C","C","D","D","E","E"),
                 capacity = c(12,9,4,8,5,12,10))
g122 <- graph_from_data_frame(es); m122 <- max_flow(g122, "A", "E")
f122 <- m122$value; corte122 <- as_ids(E(g122)[m122$cut])
proj <- data.frame(ativ = LETTERS[1:8], pred = c("", "A", "A", "B", "B", "C,D", "D", "E,F,G"),
                   a = c(2,1,3,3,4,1,2,1), m = c(3,2,4,5,5,2,3,2), b = c(4,3,8,7,6,3,4,3))
proj$te <- (proj$a + 4 * proj$m + proj$b) / 6; proj$var <- ((proj$b - proj$a) / 6)^2
cpm <- function(ativ, pred, dur) {
  preds <- strsplit(pred, ","); n <- length(ativ); ES <- EF <- numeric(n); names(ES) <- names(EF) <- ativ
  for (i in seq_len(n)) { p <- preds[[i]]; ES[i] <- if (length(p) == 0) 0 else max(EF[p]); EF[i] <- ES[i] + dur[i] }
  LF <- LS <- rep(max(EF), n); names(LF) <- names(LS) <- ativ
  for (i in n:1) { suc <- ativ[sapply(preds, function(p) ativ[i] %in% p)]
    LF[i] <- if (length(suc) == 0) max(EF) else min(LS[suc]); LS[i] <- LF[i] - dur[i] }
  data.frame(ativ, ES, EF, LS, folga = LS - ES) }
t123 <- cpm(proj$ativ, proj$pred, proj$te)
crit <- abs(t123$folga) < 1e-9


mmc <- function(lambda, mu, c) {
  a <- lambda / mu; rho <- a / c
  P0 <- 1 / (sum(a^(0:(c - 1)) / factorial(0:(c - 1))) + a^c / (factorial(c) * (1 - rho)))
  Lq <- P0 * a^c * rho / (factorial(c) * (1 - rho)^2); c(rho = rho, Lq = Lq, Wq = Lq / lambda) }
wq <- sapply(3:5, function(c) mmc(12, 5, c)["Wq"] * 60)
c_min <- (3:5)[which(wq < 10)[1]]
set.seed(2027)
dem <- pmax(0, round(rnorm(10000, 500, 120)))
lucros5 <- sapply(seq(300, 800, 10), function(Q) mean(40 * pmin(dem, Q) + 5 * (Q - pmin(dem, Q)) - 18 * Q))


ahp_pesos <- function(M) {
  e <- eigen(M); w <- Re(e$vectors[, 1]); w <- w / sum(w)
  n <- nrow(M); lmax <- Re(e$values[1])
  IA <- c(0, 0, 0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45, 1.49)[n]
  list(pesos = w, RC = ((lmax - n) / (n - 1)) / IA)
}
M151 <- matrix(c(1, 2, 1/2, 1/2, 1, 4, 2, 1/4, 1), 3, byrow = TRUE)
Cc <- matrix(c(1, 2, 3, 5, 1/2, 1, 2, 4, 1/3, 1/2, 1, 2, 1/5, 1/4, 1/2, 1), 4, byrow = TRUE)
wc <- ahp_pesos(Cc)$pesos
Ss <- matrix(c(1, 3, 1/2, 1/3, 1, 1/5, 2, 5, 1), 3, byrow = TRUE)
nota_f <- function(com) cbind((1 / com) / sum(1 / com), c(1200, 700, 1600) / 3500,
                              ahp_pesos(Ss)$pesos, c(45, 30, 60) / 135)
n152 <- nota_f(c(16, 13, 18)) %*% rep(0.25, 4)
dif <- function(cb) { f <- nota_f(c(16, cb, 18)) %*% wc; f[2] - max(f[c(1, 3)]) }
cb153 <- uniroot(dif, c(1, 13))$root


A_s <- rbind(c(1.2, 1.4, 1.6), c(6, 3, 2), c(1, 0, 0), c(0, 0, 1))
d_s <- c("<=", "<=", "<=", ">=")
s300 <- lp("max", c(18, 12, 5), A_s, d_s, c(300, 900, 100, 20))
s360 <- lp("max", c(18, 12, 5), A_s, d_s, c(360, 900, 100, 20))
t360 <- lp("max", c(18, 12, 5), A_s, d_s, c(360, 1200, 100, 20))
P_c <- matrix(c(0.8, 0.2, 0.3, 0.7), 2, byrow = TRUE)
x3 <- c(1400, 600); for (k in 1:3) x3 <- x3 %*% P_c
pi_min <- 0.6 + 8000 / (2000 * 90)
r_min <- 0.2 * pi_min / (1 - pi_min)
w_ref <- 60 * mmc(40, 15, 4)["Wq"]
c50 <- min(which(sapply(1:10, function(c)
  if (50 / (15 * c) < 1) 60 * mmc(50, 15, c)["Wq"] else Inf) <= w_ref))

