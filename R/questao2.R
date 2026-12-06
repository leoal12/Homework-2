
# ------------------------------------------------------------------------------
# 0. Parâmetros herdados da Questão 1
# ------------------------------------------------------------------------------
M <- 582416                             # Maior matrícula da equipe
p_q1 <- 0.05 + (M %% 100) / 200         # p = 0.13
n_q1 <- 50                              # Tamanho do lote na Q1

m <- n_q1 * p_q1                        # E[X] = 6.5
c_sd <- sqrt(n_q1 * p_q1 * (1 - p_q1))  # DP(X) = sqrt(5.655) ~= 2.378024

# ---------------------------------------------- --------------------------------
# 1. Item 1: Cálculo de N, p_alerta e parâmetro lambda da Poisson
# ------------------------------------------------------------------------------
N <- round(m * 1e6)                     # 6.500.000 requisições por dia
p_alerta <- c_sd / N                    # Probabilidade de alerta por requisição
lambda <- N * p_alerta                  # Parâmetro da Poisson (lambda = c_sd)

cat("=== ITEM 1: PARÂMETROS ===\n")
cat("N        =", N, "\n")
cat("p_alerta =", sprintf("%.8e", p_alerta), "\n")
cat("lambda   =", sprintf("%.8f", lambda), "\n\n")

# ------------------------------------------------------------------------------
# 2. Item 2: E[Y] e Var(Y) - Binomial Exata vs. Aproximação de Poisson
# ------------------------------------------------------------------------------
E_bin   <- N * p_alerta
Var_bin <- N * p_alerta * (1 - p_alerta)

E_pois   <- lambda
Var_pois <- lambda

cat("=== ITEM 2: MÉDIA E VARIÂNCIA ===\n")
cat("Binomial Exata -> E[Y] =", sprintf("%.8f", E_bin),
    "| Var(Y) =", sprintf("%.8f", Var_bin), "\n")
cat("Poisson Aprox. -> E[Y] =", sprintf("%.8f", E_pois),
    "| Var(Y) =", sprintf("%.8f", Var_pois), "\n")
cat("Diferença absoluta em Var(Y) =", sprintf("%.8e", abs(Var_bin - Var_pois)), "\n\n")

# ------------------------------------------------------------------------------
# 3. Item 3: Simulação de 10.000 dias (Binomial Exata) e Comparação com Poisson
# ------------------------------------------------------------------------------
set.seed(582416)                        # Semente fixa para reprodutibilidade
n_dias <- 10000

# Simulação a partir da Binomial exata
sim_alertas <- rbinom(n = n_dias, size = N, prob = p_alerta)

# Estatísticas amostrais da simulação
media_sim <- mean(sim_alertas)
var_sim   <- var(sim_alertas)

# Suporte observado para comparação
k_max <- max(sim_alertas)
k_vals <- 0:k_max

# Frequências relativas observadas e PMF teórica de Poisson
freq_obs <- table(factor(sim_alertas, levels = k_vals))
freq_rel <- as.numeric(freq_obs) / n_dias
pmf_pois <- dpois(k_vals, lambda = lambda)

# Tabela comparativa numérica
comparacao <- data.frame(
  k = k_vals,
  Freq_Relativa_Sim = round(freq_rel, 5),
  PMF_Poisson = round(pmf_pois, 5),
  Diferenca_Abs = round(abs(freq_rel - pmf_pois), 5)
)

cat("=== ITEM 3: SIMULAÇÃO (10.000 DIAS) ===\n")
cat("Média amostral (simulada)    =", sprintf("%.6f", media_sim), "\n")
cat("Variância amostral (simulada)=", sprintf("%.6f", var_sim), "\n")
cat("Erro absoluto máximo         =", sprintf("%.6f", max(abs(freq_rel - pmf_pois))), "\n\n")
print(comparacao, row.names = FALSE)

# ------------------------------------------------------------------------------
# 4. Salvando o Gráfico em figures/q2_comparacao.png
# ------------------------------------------------------------------------------
fig_dir <- if (dir.exists("figures")) "figures" else "../figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
fig_path <- file.path(fig_dir, "q2_comparacao.png")

png(filename = fig_path, width = 1600, height = 1000, res = 200)

ymax <- max(c(freq_rel, pmf_pois)) * 1.15
par(mar = c(5, 5, 4, 2))

bp <- barplot(
  height = freq_rel,
  names.arg = k_vals,
  ylim = c(0, ymax),
  col = "gray85",
  border = "gray40",
  xlab = "k (número diário de alertas críticos)",
  ylab = "Probabilidade / Frequência relativa",
  main = "Simulação Binomial Exata (10.000 dias) vs. PMF de Poisson",
  cex.lab = 1.15,
  cex.axis = 1.05
)

# Sobrepondo a PMF teorica da Poisson (hastes verticais + pontos, sem linha continua)
segments(bp, 0, bp, pmf_pois, col = "red", lwd = 2)
points(bp, pmf_pois, col = "red", pch = 19, cex = 1.1)
abline(h = 0)

legend(
  "topright",
  legend = c(
    "Frequência relativa simulada (Binomial exata)",
    expression(paste("PMF teórica de Poisson (", lambda %~~% 2.38, ")"))
  ),
  fill = c("gray85", NA),
  border = c("gray40", NA),
  col = c(NA, "red"),
  pch = c(NA, 19),
  lwd = c(NA, 2),
  bty = "n"
)

dev.off()

cat("\nGráfico salvo com sucesso em:", normalizePath(fig_path), "\n")