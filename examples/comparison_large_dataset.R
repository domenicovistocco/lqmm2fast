# ============================================================================
# CONFRONTO CON DATASET PIÙ GRANDE
# ============================================================================

library(lqmm2fast)
library(lqmm)
library(microbenchmark)

cat("\n=== TEST CON DATASET SIMULATO ===\n\n")

# Funzione per creare dataset simulato
create_sim_data <- function(n_subjects, n_per_subject) {
  n_total <- n_subjects * n_per_subject

  # Crea struttura
  subject_id <- rep(1:n_subjects, each = n_per_subject)
  time <- rep(1:n_per_subject, n_subjects)

  # Effetti random (intercette per soggetto)
  u <- rnorm(n_subjects, mean = 0, sd = 2)
  u_expanded <- rep(u, each = n_per_subject)

  # Genera risposta
  beta0 <- 20
  beta1 <- 0.5
  y <- beta0 + beta1 * time + u_expanded + rnorm(n_total, sd = 1)

  data.frame(
    subject = factor(subject_id),
    time = time,
    y = y
  )
}

# Test 1: Dataset medio (100 soggetti, 5 osservazioni ciascuno)
cat("TEST 1: n=100 soggetti, 5 osservazioni = 500 totali\n")
data_medium <- create_sim_data(100, 5)

mb_medium <- microbenchmark(
  lqmm2fast = lqmm2_fast(y ~ time, random = ~ 1, group = subject,
                         tau = 0.5, data = data_medium,
                         control = list(trace = 0)),
  lqmm = lqmm(y ~ time, random = ~ 1, group = subject,
              tau = 0.5, nK = 7, type = "normal", data = data_medium),
  times = 10
)

print(mb_medium)
summary_medium <- summary(mb_medium)
speedup_medium <- summary_medium[2, "median"] / summary_medium[1, "median"]
cat("\nSpeedup lqmm2fast:", round(speedup_medium, 2), "x\n")

# Test 2: Dataset grande (200 soggetti, 10 osservazioni)
cat("\n\nTEST 2: n=200 soggetti, 10 osservazioni = 2000 totali\n")
data_large <- create_sim_data(200, 10)

mb_large <- microbenchmark(
  lqmm2fast = lqmm2_fast(y ~ time, random = ~ 1, group = subject,
                         tau = 0.5, data = data_large,
                         control = list(trace = 0)),
  lqmm = lqmm(y ~ time, random = ~ 1, group = subject,
              tau = 0.5, nK = 7, type = "normal", data = data_large),
  times = 10
)

print(mb_large)
summary_large <- summary(mb_large)
speedup_large <- summary_large[2, "median"] / summary_large[1, "median"]
cat("\nSpeedup lqmm2fast:", round(speedup_large, 2), "x\n")

# Test 3: Dataset molto grande (500 soggetti, 10 osservazioni)
cat("\n\nTEST 3: n=500 soggetti, 10 osservazioni = 5000 totali\n")
data_xlarge <- create_sim_data(500, 10)

mb_xlarge <- microbenchmark(
  lqmm2fast = lqmm2_fast(y ~ time, random = ~ 1, group = subject,
                         tau = 0.5, data = data_xlarge,
                         control = list(trace = 0)),
  lqmm = lqmm(y ~ time, random = ~ 1, group = subject,
              tau = 0.5, nK = 7, type = "normal", data = data_xlarge),
  times = 5
)

print(mb_xlarge)
summary_xlarge <- summary(mb_xlarge)
speedup_xlarge <- summary_xlarge[2, "median"] / summary_xlarge[1, "median"]
cat("\nSpeedup lqmm2fast:", round(speedup_xlarge, 2), "x\n")

# Riepilogo
cat("\n\n=== RIEPILOGO SCALABILITÀ ===\n")
cat("Dataset piccolo (n=44):   speedup =", round(speedup_median, 2), "x\n")
cat("Dataset medio (n=500):    speedup =", round(speedup_medium, 2), "x\n")
cat("Dataset grande (n=2000):  speedup =", round(speedup_large, 2), "x\n")
cat("Dataset molto grande (n=5000): speedup =", round(speedup_xlarge, 2), "x\n")
