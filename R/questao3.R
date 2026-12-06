# TI0111 - Homework 2 - Questao 3
# Requer apenas R base.

if (!dir.exists("figures")) dir.create("figures")

# Parametros herdados da Questao 1 e modelo da temperatura da CPU
M <- 582416
p <- 0.05 + (M %% 100) / 200
n <- 50

m <- n * p
nT <- round(100 * m)

mu <- 62
sigma <- 3.5

c(m = m, nT = nT)

# 1. Funcao geradora de normais padrao pela transformacao de Box-Muller
box_muller <- function(n_val) {
  n_pares <- ceiling(n_val / 2)

  U1 <- runif(n_pares)
  U2 <- runif(n_pares)

  R <- sqrt(-2 * log(U1))
  theta <- 2 * pi * U2
  Z1 <- R * cos(theta)
  Z2 <- R * sin(theta)

  Z <- c(Z1, Z2)
  Z[1:n_val]
}

# 2. Geracao sequencial dos dois conjuntos de dados com semente unica
set.seed(582416)

Z_bm <- box_muller(nT)
temp_bm <- mu + sigma * Z_bm

temp_rn <- rnorm(nT, mean = mu, sd = sigma)

length(temp_bm)
length(temp_rn)

# 3. Temperatura critica T_crit, probabilidades teoricas e estatisticas amostrais
r <- pbinom(6, size = n, prob = p, lower.tail = FALSE)
r_pmf <- sum(dbinom(7:n, size = n, prob = p))

T_crit <- qnorm(r, mean = mu, sd = sigma, lower.tail = FALSE)
z_crit <- (T_crit - mu) / sigma

c(r = r, r_pmf = r_pmf, z_crit = z_crit, T_crit = T_crit)

p68_teo <- pnorm(68, mean = mu, sd = sigma, lower.tail = FALSE)
p60_65_teo <- pnorm(65, mean = mu, sd = sigma) - pnorm(60, mean = mu, sd = sigma)

resumo_temp <- function(x) {
  c(media = mean(x),
    dp = sd(x),
    minimo = min(x),
    maximo = max(x),
    P_maior_68 = mean(x > 68),
    P_60_65 = mean(x > 60 & x < 65),
    P_maior_Tcrit = mean(x > T_crit))
}

teorico <- c(media = mu, dp = sigma, minimo = NA, maximo = NA,
             P_maior_68 = p68_teo, P_60_65 = p60_65_teo, P_maior_Tcrit = r)

tabela_q3 <- data.frame(
  Box_Muller = resumo_temp(temp_bm),
  rnorm = resumo_temp(temp_rn),
  Teorico = teorico
)
round(tabela_q3, 6)

c(bm_68 = sum(temp_bm > 68), bm_60_65 = sum(temp_bm > 60 & temp_bm < 65),
  bm_crit = sum(temp_bm > T_crit))
c(rn_68 = sum(temp_rn > 68), rn_60_65 = sum(temp_rn > 60 & temp_rn < 65),
  rn_crit = sum(temp_rn > T_crit))

# 4. Histogramas das temperaturas simuladas sobrepostos a PDF teorica
lim_inf <- min(48, floor(min(temp_bm, temp_rn)))
lim_sup <- max(76, ceiling(max(temp_bm, temp_rn)))
classes <- seq(lim_inf, lim_sup, by = 1)
x_curva <- seq(lim_inf, lim_sup, length.out = 400)
y_max <- max(dnorm(mu, mu, sigma),
             hist(temp_bm, breaks = classes, plot = FALSE)$density,
             hist(temp_rn, breaks = classes, plot = FALSE)$density) * 1.12

plot_hist_temp <- function(x, arquivo, titulo, cor) {
  png(file.path("figures", arquivo), width = 1600, height = 1000, res = 200)
  par(mar = c(5, 5, 4, 2))
  hist(x, breaks = classes, freq = FALSE, col = cor, border = "white",
       ylim = c(0, y_max),
       xlab = "Temperatura da CPU, T (°C)",
       ylab = "Densidade",
       main = titulo,
       cex.lab = 1.15, cex.axis = 1.05)
  lines(x_curva, dnorm(x_curva, mean = mu, sd = sigma), col = "red", lwd = 2)
  abline(v = T_crit, col = "black", lty = 2, lwd = 1.5)
  legend("topright",
         legend = c("Temperaturas simuladas",
                    expression("PDF teórica " * N(62, 3.5^2)),
                    bquote(T[crit] == .(round(T_crit, 2)) * " °C")),
         fill = c(cor, NA, NA), border = c("white", NA, NA),
         col = c(NA, "red", "black"), lty = c(NA, 1, 2), lwd = c(NA, 2, 1.5),
         bty = "n", cex = 0.9)
  dev.off()
}

plot_hist_temp(temp_bm, "q3_hist_boxmuller.png",
               sprintf("Temperaturas simuladas por Box-Muller (n = %d)", nT),
               "lightsteelblue")
plot_hist_temp(temp_rn, "q3_hist_rnorm.png",
               sprintf("Temperaturas simuladas por rnorm() (n = %d)", nT),
               "wheat")
