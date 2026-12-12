# =============================================================================
# Manual de Pesquisa Operacional para Administradores com R
# Artur Neves de Assis (2027)
# Capítulo 9 — Programação não linear
#
# Código extraído do livro. Testado no R 4.6.2.
# Execute a partir da raiz do repositório (o script carrega _common.R).
# Licença do código: MIT (ver LICENSE). O texto do livro não está incluído.
# =============================================================================

source("_common.R")   # funções comuns (num, cpm, mmc), na raiz do repositório


# Figura: A função f(x) = x sen(4x) em [0, 3] tem um mínimo local e um mínimo global.
library(ggplot2)
f <- function(x) x * sin(4 * x)
ggplot(data.frame(x = c(0, 3)), aes(x)) +
  stat_function(fun = f, linewidth = 0.9, colour = "#0B4F6C") +
  annotate("point", x = c(1.2280, 2.7714), y = f(c(1.2280, 2.7714)),
           colour = "#F28C28", size = 3) +
  annotate("text", x = 1.23, y = f(1.228) - 0.35, label = "mínimo local",
           size = 3.5) +
  annotate("text", x = 2.77, y = f(2.7714) - 0.35, label = "mínimo global",
           size = 3.5) +
  labs(x = "x", y = "f(x)") + theme_minimal(base_size = 11)


f  <- function(x) x * (16 - x)          # lucro diário (R$ centenas)
df <- function(x) 16 - 2 * x             # derivada
uniroot(df, interval = c(0, 20))$root
optimize(f, interval = c(0, 20), maximum = TRUE)


secao_aurea <- function(f, a, b, tol = 1e-4, maximo = TRUE) {
  r <- (sqrt(5) - 1) / 2                 # 0,618...
  g <- if (maximo) function(x) -f(x) else f
  x1 <- b - r * (b - a); x2 <- a + r * (b - a)
  it <- 0
  while (b - a > tol) {
    it <- it + 1
    if (g(x1) < g(x2)) { b <- x2; x2 <- x1; x1 <- b - r * (b - a) }
    else               { a <- x1; x1 <- x2; x2 <- a + r * (b - a) }
  }
  c(x = (a + b) / 2, f = f((a + b) / 2), iteracoes = it)
}
secao_aurea(f, 0, 20)


library(pracma)
g <- function(x) x * sin(4 * x)
fibsearch(g, 0, 3)[c("xmin", "fmin")]
optimize(g, c(0, 3))[c("minimum", "objective")]


optimize(g, c(2, 3))[c("minimum", "objective")]


lucro <- function(p) (p - 15) * (1000 - 20 * p)
otimo <- optimize(lucro, c(15, 50), maximum = TRUE)
otimo


D <- 2400; S <- 50; H <- 6
custo <- function(Q) D / Q * S + Q / 2 * H
optimize(custo, c(1, 2400))
sqrt(2 * D * S / H)                      # fórmula do LEC


lucro2 <- function(p) {
  q1 <- 1000 - 20 * p[1] + 5 * p[2]
  q2 <- 3000 - 150 * p[2] + 10 * p[1]
  (p[1] - 15) * q1 + (p[2] - 4) * q2
}
res <- optim(c(30, 10), function(p) -lucro2(p))
round(res$par, 2)              # preços ótimos (growler, lata)
round(-res$value)              # lucro mensal máximo

