#' @name lqmm2fast-examples
#' @title Examples for lqmm2fast package
#' @description Complete examples showing how to use lqmm2fast for quantile regression
#'   with bootstrap inference
#'
#' @examples
#' \dontrun{
#' library(lqmm2fast)
#' library(nlme)
#'
#' # Load example data
#' data(Orthodont)
#'
#' # ==========================================
#' # EXAMPLE 1: Simple model at median
#' # ==========================================
#'
#' fit_median <- lqmm2_fast(
#'   fixed = distance ~ age,
#'   random = ~ 1,
#'   group = Subject,
#'   tau = 0.5,
#'   data = Orthodont
#' )
#'
#' print(fit_median)
#' summary(fit_median)
#'
#' # Extract coefficients
#' coef(fit_median)
#' fixed_effects(fit_median)
#' random_effects(fit_median)
#'
#' # ==========================================
#' # EXAMPLE 2: Bootstrap inference
#' # ==========================================
#'
#' boot_res <- bootstrap_lqmm2(
#'   fit_median,
#'   nboot = 500,
#'   method = "residual",
#'   parallel = TRUE,
#'   seed = 123
#' )
#'
#' print(boot_res)
#' plot(boot_res)
#'
#' # ==========================================
#' # EXAMPLE 3: Multiple quantiles comparison
#' # ==========================================
#'
#' quantiles <- c(0.10, 0.25, 0.50, 0.75, 0.90)
#'
#' # Fit models at different quantiles
#' fits <- lapply(quantiles, function(tau) {
#'   lqmm2_fast(
#'     fixed = distance ~ age,
#'     random = ~ 1,
#'     group = Subject,
#'     tau = tau,
#'     data = Orthodont,
#'     control = list(trace = 0)
#'   )
#' })
#' names(fits) <- paste0("Q", quantiles * 100)
#'
#' # Compare coefficients across quantiles
#' coef_matrix <- sapply(fits, coef)
#' print(coef_matrix)
#'
#' # Plot coefficient evolution
#' plot(quantiles, coef_matrix[2, ],
#'      type = "b", pch = 19,
#'      xlab = "Quantile",
#'      ylab = "Age coefficient",
#'      main = "Age effect across quantiles")
#' }
#'
#' @keywords internal
NULL
