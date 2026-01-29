# ============================================
# TEST SU DATI SIMULATI: SIMPLE vs EM
# ============================================

library(lqmm2fast)
library(lqmm)

cat("========================================\n")
cat("TEST SU DATI SIMULATI\n")
cat("========================================\n\n")

set.seed(42)

# Parametri VERI
true_beta <- c(10, 0.5)
true_sigma_u <- 2.0
true_sigma_e <- 1.0

# Setup
n_groups <- 20
n_per_group <- 5
n_total <- n_groups * n_per_group

# Genera dati
u_true <- rnorm(n_groups, mean = 0, sd = true_sigma_u)
group_ids <- rep(1:n_groups, each = n_per_group)
x <- runif(n_total, min = 0, max = 10)
y <- true_beta[1] + true_beta[2] * x + u_true[group_ids] +
  rnorm(n_total, mean = 0, sd = true_sigma_e)

sim_data <- data.frame(y = y, x = x, group = factor(group_ids))

cat("Parametri VERI:\n")
cat("  Beta:", true_beta, "\n")
cat("  sigma_u:", true_sigma_u, "(varianza =", true_sigma_u^2, ")\n\n")

# ============================================
# FIT CON I TRE METODI
# ============================================

# SIMPLE
fit_simple <- lqmm2_fast(
  fixed = y ~ x,
  random = ~ 1,
  group = group,
  tau = 0.5,
  data = sim_data,
  variance_method = "simple"
)

# EM
fit_em <- lqmm2_fast(
  fixed = y ~ x,
  random = ~ 1,
  group = group,
  tau = 0.5,
  data = sim_data,
  variance_method = "em",
  control = list(trace = 0)
)

# lqmm
fit_lqmm <- lqmm(
  fixed = y ~ x,
  random = ~ 1,
  group = group,
  tau = 0.5,
  data = sim_data
)

# ============================================
# CALCOLA ERRORI
# ============================================

results <- data.frame(
  Method = c("SIMPLE", "EM", "lqmm"),

  # Coefficienti stimati
  Intercept = c(
    coef(fit_simple)[1],
    coef(fit_em)[1],
    fit_lqmm$theta_x[1]
  ),
  Slope = c(
    coef(fit_simple)[2],
    coef(fit_em)[2],
    fit_lqmm$theta_x[2]
  ),

  # Varianza stimata
  Var_RE = c(
    VarCorr(fit_simple),
    VarCorr(fit_em),
    VarCorr(fit_lqmm)
  ),

  # Errori
  Error_Intercept = c(
    abs(coef(fit_simple)[1] - true_beta[1]),
    abs(coef(fit_em)[1] - true_beta[1]),
    abs(fit_lqmm$theta_x[1] - true_beta[1])
  ),
  Error_Slope = c(
    abs(coef(fit_simple)[2] - true_beta[2]),
    abs(coef(fit_em)[2] - true_beta[2]),
    abs(fit_lqmm$theta_x[2] - true_beta[2])
  ),
  Error_Var = c(
    abs(VarCorr(fit_simple) - true_sigma_u^2),
    abs(VarCorr(fit_em) - true_sigma_u^2),
    abs(VarCorr(fit_lqmm) - true_sigma_u^2)
  )
)

# Errore totale
results$Total_Error <- results$Error_Intercept +
  results$Error_Slope +
  results$Error_Var

cat("\n========================================\n")
cat("RISULTATI CONFRONTO\n")
cat("========================================\n\n")

print(results, digits = 3)

cat("\n--- RANKING PER ACCURATEZZA ---\n")
ranking <- results[order(results$Total_Error), ]
for (i in 1:nrow(ranking)) {
  cat(sprintf("%d. %s (errore totale = %.3f)\n",
              i, ranking$Method[i], ranking$Total_Error[i]))
}

cat("\n--- CONCLUSIONE ---\n")
best <- ranking$Method[1]
if (best == "EM") {
  cat("✅ Il metodo EM è il più accurato!\n")
} else if (best == "SIMPLE") {
  cat("⚠️  Il metodo SIMPLE è risultato più accurato (inaspettato!)\n")
} else {
  cat("   lqmm è il più accurato\n")
}

cat("\nDifferenza errore varianza:\n")
cat("  SIMPLE:", round(results$Error_Var[1], 3), "\n")
cat("  EM:    ", round(results$Error_Var[2], 3),
    "(", round((1 - results$Error_Var[2]/results$Error_Var[1])*100, 1), "% meglio)\n")
cat("  lqmm:  ", round(results$Error_Var[3], 3), "\n")
