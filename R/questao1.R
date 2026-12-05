# TI0111 - Homework 2 - Questao 1
# Equipe: Gabriel Sampaio (580201), Joao Pedro Alencar (582416),
#         Leonardo Alves (580988), Noah Antunes (582280)
# Requer apenas R base.

if (!dir.exists("figures")) dir.create("figures")

# Parametros da equipe
matriculas <- c(580201, 582416, 580988, 582280)
M <- max(matriculas)
p <- 0.05 + (M %% 100) / 200
n <- 50

p

# 1. Distribuicao de X ~ Bin(50, 0.13) e PMF no suporte {0, ..., 50}
x <- 0:n
prob <- dbinom(x, size = n, prob = p)

sum(prob)

# 2. Graficos da PMF e da CDF (seguindo os slides L10 e L12)

# PMF
png("figures/q1_pmf.png", width = 1600, height = 1000, res = 200)
par(mar = c(5, 5, 4, 2))
plot(x, prob, type = "h", col = "red", lwd = 2,
     xlab = "x (número de requisições com processamento adicional)",
     ylab = expression(P[X](x) == P(X == x)),
     main = "Função Massa de Probabilidade (PMF) de X ~ Bin(50, 0.13)",
     cex.lab = 1.15, cex.axis = 1.05,
     ylim = c(0, max(prob) * 1.12))
points(x, prob, pch = 19, col = "red", cex = 0.75)
abline(h = 0)
legend("topright",
       legend = expression(P[X](x) * " para X ~ Bin(50, 0.13)"),
       col = "red", lwd = 2, pch = 19, bty = "n")
dev.off()

# CDF
cdf <- c(0, cumsum(prob))
cdf.plot <- stepfun(x, cdf, f = 0)

png("figures/q1_cdf.png", width = 1600, height = 1000, res = 200)
par(mar = c(5, 5, 4, 2))
plot.stepfun(cdf.plot, col = "blue",
             xlab = "x (número de requisições com processamento adicional)",
             ylab = expression(F[X](x) == P(X <= x)),
             main = "Função de Distribuição Acumulada (CDF) de X ~ Bin(50, 0.13)",
             verticals = FALSE, do.points = TRUE,
             pch = 19, lwd = 2, cex = 0.65,
             cex.lab = 1.15, cex.axis = 1.05)
abline(h = 0)
legend("bottomright", inset = c(0.02, 0.08),
       legend = expression(F[X](x) * " para X ~ Bin(50, 0.13)"),
       col = "blue", lwd = 2, pch = 19, bty = "n")
dev.off()

# 3. Valor esperado, variancia e desvio padrao
E_X <- n * p
Var_X <- n * p * (1 - p)
DP_X <- sqrt(Var_X)

# Conferencia pela definicao direta com a PMF
E_X_pmf <- sum(x * prob)
Var_X_pmf <- sum((x - E_X_pmf)^2 * prob)
DP_X_pmf <- sqrt(Var_X_pmf)

c(E_X = E_X, Var_X = Var_X, DP_X = DP_X)
c(E_X_pmf = E_X_pmf, Var_X_pmf = Var_X_pmf, DP_X_pmf = DP_X_pmf)

# 4. Probabilidades
# (a) P(X >= 20) = 1 - P(X <= 19)
p_a <- pbinom(19, size = n, prob = p, lower.tail = FALSE)
p_a_pmf <- sum(dbinom(20:n, size = n, prob = p))

# (b) P(30 < X < 43) = P(31 <= X <= 42)
p_b <- sum(dbinom(31:42, size = n, prob = p))
p_b_tail <- pbinom(30, size = n, prob = p, lower.tail = FALSE) -
            pbinom(42, size = n, prob = p, lower.tail = FALSE)

# (c) P(X = 31)
p_c <- dbinom(31, size = n, prob = p)

c(P_ge_20 = p_a, P_30_43 = p_b, P_eq_31 = p_c)

# 5. Estimacao por Maxima Verossimilhanca (MLE) de p
set.seed(582416)

# (c) Amostra de 50 observacoes i.i.d. de Bernoulli(p)
amostra <- rbinom(n = n, size = 1, prob = p)
k <- sum(amostra)
p_hat <- k / n

# Conferencia numerica do MLE usando optimize (slide L18)
minuslogL <- function(p_val, x) -sum(dbinom(x, size = 1, prob = p_val, log = TRUE))
opt <- optimize(minuslogL, interval = c(0, 1), x = amostra)

# Comparacao com p teorico e erro padrao
se_teorico <- sqrt(p * (1 - p) / n)

c(k = k, p_hat = p_hat, p_hat_opt = opt$minimum, p_teorico = p,
  dif = p_hat - p, se_teorico = se_teorico)
