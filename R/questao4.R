# TI0111 - Homework 2 - Questao 4
# Equipe: Gabriel Sampaio (580201), Joao Pedro Alencar (582416),
#         Leonardo Alves (580988), Noah Antunes (582280)
# Requer apenas R base.

fig_dir <- if (dir.exists("figures")) "figures" else "../figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

# ------------------------------------------------------------------------------
# 0. Parametros herdados das Questoes 1 e 3
# ------------------------------------------------------------------------------
M <- 582416
p_q1 <- 0.05 + (M %% 100) / 200          # p = 0.13
n_q1 <- 50                               # Tamanho do lote na Q1
m <- n_q1 * p_q1                         # E[X] = 6.5
c_dp <- sqrt(n_q1 * p_q1 * (1 - p_q1))   # DP(X) = sqrt(5.655) ~= 2.378024

mu_T <- 62                               # Media da temperatura (Q3)
sigma_T <- 3.5                           # Desvio padrao da temperatura (Q3)

# Funcao de Box-Muller definida na Questao 3
box_muller <- function(n_val) {
  n_pares <- ceiling(n_val / 2)
  U1 <- runif(n_pares)
  U2 <- runif(n_pares)
  Z1 <- sqrt(-2 * log(U1)) * cos(2 * pi * U2)
  Z2 <- sqrt(-2 * log(U1)) * sin(2 * pi * U2)
  Z <- c(Z1, Z2)
  return(Z[1:n_val])
}

# ------------------------------------------------------------------------------
# 1. Item 1: Geracao da amostra de n = 100 observacoes emparelhadas (X, T)
# ------------------------------------------------------------------------------
set.seed(582416)
n <- 100
rho_alvo <- 0.70

X <- rbinom(n = n, size = n_q1, prob = p_q1)
Z_bm <- box_muller(n)

# Modelo linear sintetico preservando E[T] = 62 e DP(T) = 3.5:
# T = mu_T + beta1_teo * (X - m) + sigma_ruido * Z_bm
beta1_teo <- rho_alvo * (sigma_T / c_dp)
beta0_teo <- mu_T - beta1_teo * m
sigma_ruido <- sqrt(1 - rho_alvo^2) * sigma_T

T_cpu <- mu_T + beta1_teo * (X - m) + sigma_ruido * Z_bm

cat("=== ITEM 1: RESUMO DA AMOSTRA (n = 100) ===\n")
cat("X -> media =", sprintf("%.4f", mean(X)), "| dp =", sprintf("%.4f", sd(X)),
    "| min =", min(X), "| max =", max(X), "\n")
cat("T -> media =", sprintf("%.4f", mean(T_cpu)), "| dp =", sprintf("%.4f", sd(T_cpu)),
    "| min =", sprintf("%.4f", min(T_cpu)), "| max =", sprintf("%.4f", max(T_cpu)), "\n\n")

# ------------------------------------------------------------------------------
# 2. Item 2: Correlacao linear de Pearson (formula manual L20 vs cor())
# ------------------------------------------------------------------------------
x_bar <- mean(X)
t_bar <- mean(T_cpu)

Sxx <- sum((X - x_bar)^2)
Stt <- sum((T_cpu - t_bar)^2)
Sxt <- sum((X - x_bar) * (T_cpu - t_bar))

r_manual <- Sxt / sqrt(Sxx * Stt)
r_cor <- cor(X, T_cpu)
teste_cor <- cor.test(X, T_cpu)

cat("=== ITEM 2: CORRELACAO DE PEARSON ===\n")
cat("r (manual) =", sprintf("%.6f", r_manual), "\n")
cat("r (cor)    =", sprintf("%.6f", r_cor), "\n")
cat("t-stat     =", sprintf("%.4f", teste_cor$statistic),
    "| p-valor =", sprintf("%.4e", teste_cor$p.value), "\n\n")

# ------------------------------------------------------------------------------
# 3. Item 3: Regressao Linear Simples via OLS (formulas L20 vs lm())
# ------------------------------------------------------------------------------
beta1_manual <- Sxt / Sxx
beta0_manual <- t_bar - beta1_manual * x_bar

modelo <- lm(T_cpu ~ X)
resumo <- summary(modelo)

cat("=== ITEM 3: REGRESSAO LINEAR SIMPLES (OLS) ===\n")
cat("Manual -> beta0 =", sprintf("%.6f", beta0_manual),
    "| beta1 =", sprintf("%.6f", beta1_manual), "\n")
cat("lm()   -> beta0 =", sprintf("%.6f", coef(modelo)[1]),
    "| beta1 =", sprintf("%.6f", coef(modelo)[2]), "\n")
cat("Teorico-> beta0 =", sprintf("%.6f", beta0_teo),
    "| beta1 =", sprintf("%.6f", beta1_teo), "\n\n")
print(resumo)

# ------------------------------------------------------------------------------
# 4. Item 4: Qualidade do ajustamento (R2 e residuos)
# ------------------------------------------------------------------------------
T_hat <- beta0_manual + beta1_manual * X
residuos <- T_cpu - T_hat

SSE <- sum(residuos^2)
SST <- Stt
R2_manual <- 1 - (SSE / SST)
R2_lm <- resumo$r.squared
R2_adj <- resumo$adj.r.squared
RMSE_res <- resumo$sigma

cat("\n=== ITEM 4: QUALIDADE DO AJUSTE E RESIDUOS ===\n")
cat("SSE =", sprintf("%.4f", SSE), "| SST =", sprintf("%.4f", SST), "\n")
cat("R2 (1 - SSE/SST) =", sprintf("%.6f", R2_manual),
    "| R2 (r^2) =", sprintf("%.6f", r_manual^2),
    "| R2 (lm) =", sprintf("%.6f", R2_lm), "\n")
cat("R2 ajustado =", sprintf("%.6f", R2_adj),
    "| Erro padrao residual =", sprintf("%.4f", RMSE_res), "\n")
cat("Residuos -> media =", sprintf("%.4e", mean(residuos)),
    "| dp =", sprintf("%.4f", sd(residuos)),
    "| min =", sprintf("%.4f", min(residuos)),
    "| Q1 =", sprintf("%.4f", quantile(residuos, 0.25)),
    "| mediana =", sprintf("%.4f", median(residuos)),
    "| Q3 =", sprintf("%.4f", quantile(residuos, 0.75)),
    "| max =", sprintf("%.4f", max(residuos)), "\n")

# ------------------------------------------------------------------------------
# 5. Graficos (figures/q4_dispersao_ols.png e figures/q4_residuos.png)
# ------------------------------------------------------------------------------
png(file.path(fig_dir, "q4_dispersao_ols.png"), width = 1600, height = 1000, res = 200)
par(mar = c(5, 5, 4, 2))
plot(X, T_cpu,
     pch = 19, col = rgb(0.11, 0.29, 0.40, 0.75), cex = 1.05,
     xlab = "X (número de requisições com processamento adicional)",
     ylab = "T (temperatura da CPU em °C)",
     main = "Dispersão entre T e X com Reta Ajustada por OLS (n = 100)",
     cex.lab = 1.1, cex.axis = 1.0)
abline(modelo, col = "red", lwd = 2.2)
legend("topleft",
       legend = c(
         "Observações emparelhadas (n = 100)",
         sprintf("Reta OLS: T = %.2f + %.2f X (R² = %.3f)",
                 coef(modelo)[1], coef(modelo)[2], R2_lm)
       ),
       col = c(rgb(0.11, 0.29, 0.40, 0.75), "red"),
       pch = c(19, NA), lty = c(NA, 1), lwd = c(NA, 2.2), bty = "n")
dev.off()

png(file.path(fig_dir, "q4_residuos.png"), width = 1600, height = 1000, res = 200)
par(mar = c(5, 5, 4, 2))
plot(T_hat, residuos,
     pch = 19, col = rgb(0.11, 0.29, 0.40, 0.75), cex = 1.05,
     xlab = expression(hat(T) ~ "(temperatura prevista pelo modelo OLS em °C)"),
     ylab = expression("Resíduo " ~ e[i] == T[i] - hat(T)[i] ~ " (°C)"),
     main = "Resíduos vs. Valores Ajustados da Regressão Linear (OLS)",
     cex.lab = 1.1, cex.axis = 1.0)
abline(h = 0, col = "red", lty = 2, lwd = 2)
dev.off()
