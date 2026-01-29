# ============================================
# ESEMPIO: Confronto tra metodo SIMPLE e EM
# ============================================

library(lqmm2fast)
library(lqmm)
library(nlme)

cat("========================================\n")
cat("CONFRONTO METODI: SIMPLE vs EM\n")
cat("========================================\n\n")

# Carica dati Orthodont
data(Orthodont)

# ============================================
# METODO 1: SIMPLE (veloce, varianza approssimata)
# ============================================

cat("--- Metodo SIMPLE ---\n")
start_time_simple <- Sys.time()

fit_simple <- lqmm2_fast(
  fixed = distance ~ age,
  random = ~ 1,
  group = Subject,
  tau = 0.5,
  data = Orthodont,
  variance_method = "simple",
  control = list(trace = 0)
)

time_simple <- Sys.time() - start_time_simple

cat("\nRisultati SIMPLE:\n")
cat("Coefficienti:", coef(fit_simple), "\n")
cat("Varianza RE:", VarCorr(fit_simple), "\n")
cat("Tempo:", round(as.numeric(time_simple), 2), "secondi\n\n")

# ============================================
# METODO 2: EM (accurato, più lento)
# ============================================

cat("--- Metodo EM ---\n")
start_time_em <- Sys.time()

fit_em <- lqmm2_fast(
  fixed = distance ~ age,
  random = ~ 1,
  group = Subject,
  tau = 0.5,
  data = Orthodont,
  variance_method = "em",
  control = list(trace = 1)
)

time_em <- Sys.time() - start_time_em

cat("\nRisultati EM:\n")
cat("Coefficienti:", coef(fit_em), "\n")
cat("Varianza RE:", VarCorr(fit_em), "\n")
cat("Tempo:", round(as.numeric(time_em), 2), "secondi\n\n")

# ============================================
# METODO 3: lqmm (per confronto)
# ============================================

cat("--- lqmm (package originale) ---\n")
start_time_lqmm <- Sys.time()

fit_lqmm <- lqmm(
  fixed = distance ~ age,
  random = ~ 1,
  group = Subject,
  tau = 0.5,
  data = Orthodont
)

time_lqmm <- Sys.time() - start_time_lqmm

cat("\nRisultati lqmm:\n")
cat("Coefficienti:", fit_lqmm$theta_x, "\n")
cat("Varianza RE:", VarCorr(fit_lqmm), "\n")
cat("Tempo:", round(as.numeric(time_lqmm), 2), "secondi\n\n")

# ============================================
# CONFRONTO FINALE
# ============================================

cat("\n========================================\n")
cat("CONFRONTO FINALE\n")
cat("========================================\n\n")

comparison <- data.frame(
  Method = c("lqmm2fast-SIMPLE", "lqmm2fast-EM", "lqmm"),
  Intercept = c(coef(fit_simple)[1], coef(fit_em)[1], fit_lqmm$theta_x[1]),
  Slope = c(coef(fit_simple)[2], coef(fit_em)[2], fit_lqmm$theta_x[2]),
  Variance_RE = c(VarCorr(fit_simple), VarCorr(fit_em), VarCorr(fit_lqmm)),
  Time_sec = c(
    as.numeric(time_simple),
    as.numeric(time_em),
    as.numeric(time_lqmm)
  )
)

print(comparison, digits = 4)

cat("\n--- RACCOMANDAZIONI ---\n")
cat("• Usa SIMPLE quando: velocità è prioritaria, focus su effetti fissi\n")
cat("• Usa EM quando: serve stima accurata della varianza RE\n")
cat("• lqmm: riferimento (usa quadratura Gaussiana)\n")
