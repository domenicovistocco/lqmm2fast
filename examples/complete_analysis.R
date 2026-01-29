# ============================================================================
# ANALISI COMPLETA CON lqmm2fast
# Esempio: Quantile Regression con Bootstrap Inference
# ============================================================================

library(lqmm2fast)
library(nlme)

# Carica dati
data(Orthodont)

cat("\n=== DATASET ===\n")
cat("Dimensioni:", nrow(Orthodont), "osservazioni,",
    length(unique(Orthodont$Subject)), "soggetti\n")
print(head(Orthodont))

# ============================================================================
# PARTE 1: Modello al Mediano (tau = 0.5)
# ============================================================================

cat("\n\n=== PARTE 1: MODELLO AL MEDIANO ===\n")

fit_median <- lqmm2_fast(
  fixed = distance ~ age,
  random = ~ 1,
  group = Subject,
  tau = 0.5,
  data = Orthodont,
  control = list(trace = 1)
)

print(fit_median)

cat("\n--- Coefficienti stimati ---\n")
print(coef(fit_median))

cat("\n--- Effetti random (primi 10 soggetti) ---\n")
print(head(random_effects(fit_median), 10))

# ============================================================================
# PARTE 2: Bootstrap Inference
# ============================================================================

cat("\n\n=== PARTE 2: BOOTSTRAP INFERENCE ===\n")
cat("Calcolo intervalli di confidenza bootstrap...\n")

boot_median <- bootstrap_lqmm2(
  fit_median,
  nboot = 500,  # Usa 1000+ per analisi finale
  method = "residual",
  parallel = TRUE,
  seed = 123
)

print(boot_median)

cat("\n--- Intervalli di confidenza 95% ---\n")
ci_table <- data.frame(
  Parameter = names(boot_median$original),
  Estimate = boot_median$original,
  SE = boot_median$se,
  CI_Lower = boot_median$ci_lower,
  CI_Upper = boot_median$ci_upper
)
print(ci_table, digits = 4)

# Plot distribuzioni bootstrap
plot(boot_median)

# ============================================================================
# PARTE 3: Confronto tra Quantili
# ============================================================================

cat("\n\n=== PARTE 3: CONFRONTO TRA QUANTILI ===\n")

quantiles <- c(0.10, 0.25, 0.50, 0.75, 0.90)
cat("Stimo modelli ai quantili:", paste(quantiles, collapse = ", "), "\n\n")

# Adatta modelli
fits_list <- lapply(quantiles, function(tau) {
  cat("Quantile", tau, "... ")
  fit <- lqmm2_fast(
    fixed = distance ~ age,
    random = ~ 1,
    group = Subject,
    tau = tau,
    data = Orthodont,
    control = list(trace = 0)
  )
  cat("OK\n")
  return(fit)
})
names(fits_list) <- paste0("Q", quantiles * 100)

# Estrai coefficienti in modo robusto
coef_list <- lapply(fits_list, function(fit) {
  cf <- coef(fit)
  names(cf) <- c("Intercept", "Age")  # Forza i nomi
  return(cf)
})

coef_matrix <- do.call(cbind, coef_list)
colnames(coef_matrix) <- names(fits_list)

cat("\n--- Coefficienti per quantile ---\n")
print(round(coef_matrix, 4))

# ============================================================================
# PARTE 4: Visualizzazione Risultati
# ============================================================================

cat("\n\n=== PARTE 4: VISUALIZZAZIONE ===\n")

# Colori professionali
col_q10 <- "#3498db"    # Blu
col_q50 <- "#e74c3c"    # Rosso
col_q90 <- "#2ecc71"    # Verde
col_grid <- "#ecf0f1"   # Grigio chiaro

# Setup grafico generale
par(mfrow = c(2, 2),
    mar = c(4.5, 4.5, 3, 1),
    family = "sans",
    cex.main = 1.3,
    cex.lab = 1.1,
    cex.axis = 1.0)

# ============================================================================
# PLOT 1: Evoluzione coefficiente Age
# ============================================================================
plot(quantiles, coef_matrix["Age", ],
     type = "n",
     xlab = "Quantile",
     ylab = "Coefficiente Age",
     main = "Effetto dell'età sui quantili",
     ylim = range(coef_matrix["Age", ]) + c(-0.05, 0.05),
     las = 1)

grid(col = col_grid, lty = 1, lwd = 1)
abline(h = coef(fit_median)[2], col = col_q50, lty = 2, lwd = 2)

lines(quantiles, coef_matrix["Age", ], col = "navy", lwd = 2.5)
points(quantiles, coef_matrix["Age", ],
       pch = 21, cex = 2,
       bg = c(col_q10, "#f39c12", col_q50, "#9b59b6", col_q90),
       col = "black", lwd = 1.5)

points(0.5, coef(fit_median)[2],
       pch = 21, cex = 2.5, bg = col_q50, col = "black", lwd = 2)

legend("topleft",
       legend = c("Coefficienti stimati", "Mediana"),
       col = c("navy", col_q50),
       lty = c(1, 2), lwd = 2,
       bty = "n", cex = 0.9)

# ============================================================================
# PLOT 2: Evoluzione intercetta
# ============================================================================
plot(quantiles, coef_matrix["Intercept", ],
     type = "n",
     xlab = "Quantile",
     ylab = "Intercetta",
     main = "Intercetta sui quantili",
     las = 1)

grid(col = col_grid, lty = 1, lwd = 1)

lines(quantiles, coef_matrix["Intercept", ], col = "darkgreen", lwd = 2.5)
points(quantiles, coef_matrix["Intercept", ],
       pch = 21, cex = 2,
       bg = c(col_q10, "#f39c12", col_q50, "#9b59b6", col_q90),
       col = "black", lwd = 1.5)

points(0.5, coef(fit_median)[1],
       pch = 21, cex = 2.5, bg = col_q50, col = "black", lwd = 2)

# ============================================================================
# PLOT 3: Distribuzione effetti random
# ============================================================================
hist(random_effects(fit_median),
     breaks = 15,
     col = "#3498db",
     border = "white",
     main = "Distribuzione effetti random (mediano)",
     xlab = "Effetto random",
     ylab = "Frequenza",
     las = 1)

abline(v = 0, col = "red", lwd = 2, lty = 2)

legend("topright",
       legend = "Media = 0",
       col = "red",
       lty = 2, lwd = 2,
       bty = "n", cex = 0.9)

# ============================================================================
# PLOT 4: Rette di regressione quantile
# ============================================================================
plot(Orthodont$age, Orthodont$distance,
     pch = 16, cex = 0.8,
     col = rgb(0, 0, 0, 0.2),
     xlab = "Age",
     ylab = "Distance",
     main = "Rette di regressione quantile",
     las = 1)

grid(col = col_grid, lty = 1, lwd = 1)

abline(a = coef_matrix["Intercept", "Q10"],
       b = coef_matrix["Age", "Q10"],
       col = col_q10, lwd = 3)

abline(a = coef_matrix["Intercept", "Q50"],
       b = coef_matrix["Age", "Q50"],
       col = col_q50, lwd = 3)

abline(a = coef_matrix["Intercept", "Q90"],
       b = coef_matrix["Age", "Q90"],
       col = col_q90, lwd = 3)

legend("bottomright",
       legend = c("Q10 (10° percentile)",
                  "Q50 (Mediano)",
                  "Q90 (90° percentile)"),
       col = c(col_q10, col_q50, col_q90),
       lwd = 3,
       bty = "n",
       cex = 0.95)

par(mfrow = c(1, 1))

# ============================================================================
# PLOT BONUS: Grafici Bootstrap
# ============================================================================

cat("\nCreo grafici bootstrap...\n")

# Plot distribuzioni bootstrap (quello già esistente)
plot(boot_median)

# NUOVO: Grafico intervalli di confidenza
dev.new()
par(mar = c(5, 8, 4, 2))

param_names <- names(boot_median$original)
n_params <- length(param_names)

# Plot intervalli di confidenza
plot(1, type = "n",
     xlim = range(c(boot_median$ci_lower, boot_median$ci_upper)),
     ylim = c(0.5, n_params + 0.5),
     xlab = "Valore parametro",
     ylab = "",
     main = "Intervalli di Confidenza Bootstrap (95%)",
     yaxt = "n",
     las = 1)

grid(col = col_grid, lty = 1, lwd = 1)

# Aggiungi intervalli
for (i in 1:n_params) {
  # Intervallo
  segments(x0 = boot_median$ci_lower[i],
           x1 = boot_median$ci_upper[i],
           y0 = n_params - i + 1,
           y1 = n_params - i + 1,
           col = "navy", lwd = 3)

  # Punto stima
  points(boot_median$original[i],
         n_params - i + 1,
         pch = 21, cex = 2,
         bg = col_q50, col = "black", lwd = 1.5)

  # Estremi intervallo
  points(c(boot_median$ci_lower[i], boot_median$ci_upper[i]),
         rep(n_params - i + 1, 2),
         pch = "|", cex = 1.5, col = "navy", lwd = 2)
}

# Linea verticale a zero (se rilevante)
abline(v = 0, col = "gray50", lty = 2)

# Etichette asse Y
axis(2, at = n_params:1, labels = param_names, las = 1, cex.axis = 1.1)

legend("topright",
       legend = c("Stima puntuale", "IC 95%"),
       pch = c(21, NA),
       lty = c(NA, 1),
       pt.bg = c(col_q50, NA),
       col = c("black", "navy"),
       lwd = c(1.5, 3),
       pt.cex = 2,
       bty = "n")

# ============================================================================
# PARTE 5: Bootstrap per Più Quantili (Opzionale - più lento)
# ============================================================================

cat("\n\n=== PARTE 5: BOOTSTRAP PER QUANTILI MULTIPLI (OPZIONALE) ===\n")
cat("Vuoi eseguire bootstrap per tutti i quantili? (Richiede tempo)\n")
cat("Decommentare il codice seguente per eseguire:\n\n")

# boot_list <- lapply(seq_along(quantiles), function(i) {
#   tau <- quantiles[i]
#   cat("Bootstrap per quantile", tau, "...\n")
#
#   boot <- bootstrap_lqmm2(
#     fits_list[[i]],
#     nboot = 200,
#     method = "residual",
#     parallel = TRUE,
#     seed = 123 + i
#   )
#
#   return(boot)
# })
# names(boot_list) <- names(fits_list)
#
# # Confronta intervalli di confidenza
# ci_comparison <- lapply(boot_list, function(b) {
#   data.frame(
#     Estimate = b$original,
#     CI_Lower = b$ci_lower,
#     CI_Upper = b$ci_upper
#   )
# })
#
# print(ci_comparison)

# ============================================================================
# RIEPILOGO FINALE
# ============================================================================

cat("\n\n=== RIEPILOGO FINALE ===\n")
cat("✓ Modello al mediano stimato e validato con bootstrap\n")
cat("✓ Confronto tra", length(quantiles), "quantili completato\n")
cat("✓ Visualizzazioni create\n")
cat("\nAnalisi completata con successo!\n")
