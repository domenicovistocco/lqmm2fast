#' Bootstrap for Multilevel Quantile Mixed Models
#'
#' Perform bootstrap inference for lqmm2fast models
#'
#' @param object A fitted lqmm2fast object
#' @param nboot Number of bootstrap replicates (default 100)
#' @param method Bootstrap method: "residual" or "case" (default "residual")
#' @param level Confidence level (default 0.95)
#' @param parallel Logical, use parallel processing (default TRUE)
#' @param ncores Number of cores to use (default: detectCores() - 1)
#' @param progress Logical, show progress bar (default TRUE)
#' @param seed Random seed for reproducibility
#'
#' @return A list containing:
#' \itemize{
#'   \item boot_coef - Matrix of bootstrap coefficient estimates
#'   \item ci_lower - Lower confidence bounds
#'   \item ci_upper - Upper confidence bounds
#'   \item se - Bootstrap standard errors
#' }
#'
#' @export
bootstrap_lqmm2 <- function(object,
                            nboot = 100,
                            method = c("residual", "case"),
                            level = 0.95,
                            parallel = TRUE,
                            ncores = NULL,
                            progress = TRUE,
                            seed = NULL) {

  method <- match.arg(method)

  if (!is.null(seed)) {
    set.seed(seed)
  }

  # Estrai informazioni dal modello
  call_obj <- object$call
  data_name <- deparse(call_obj$data)
  data <- eval(call_obj$data, parent.frame())

  # Parametri
  n_params <- length(object$coefficients)
  alpha <- 1 - level

  # Setup parallelizzazione
  if (parallel) {
    if (is.null(ncores)) {
      ncores <- parallel::detectCores() - 1
    }
    ncores <- min(ncores, nboot)

    if (.Platform$OS.type == "windows") {
      cl <- parallel::makeCluster(ncores)
      parallel::clusterExport(cl, c("object", "data", "method"),
                              envir = environment())
      parallel::clusterEvalQ(cl, library(lqmm2fast))
    } else {
      cl <- parallel::makeCluster(ncores, type = "FORK")
    }

    on.exit(parallel::stopCluster(cl))
  }

  # Funzione bootstrap singola
  boot_single <- function(b, object, data, method) {

    if (method == "residual") {
      # Bootstrap residuale (più efficiente per mixed models)
      fitted_vals <- predict_lqmm2(object, data)
      residuals <- data[[all.vars(object$formula_fixed)[1]]] - fitted_vals

      # Resample residui
      boot_residuals <- sample(residuals, replace = TRUE)

      # Crea nuovo y
      data_boot <- data
      data_boot[[all.vars(object$formula_fixed)[1]]] <- fitted_vals + boot_residuals

    } else {
      # Case bootstrap (resample gruppi interi)
      group_var <- all.vars(object$call$group)
      unique_groups <- unique(data[[group_var]])
      boot_groups <- sample(unique_groups, replace = TRUE)

      # Ricostruisci dataset
      data_boot <- do.call(rbind, lapply(boot_groups, function(g) {
        data[data[[group_var]] == g, ]
      }))
    }

    # Ri-adatta il modello
    tryCatch({
      fit_boot <- lqmm2_fast(
        fixed = object$formula_fixed,
        random = object$formula_random,
        group = eval(object$call$group),
        tau = object$tau,
        data = data_boot,
        control = list(trace = 0, maxiter = 200)
      )

      if (fit_boot$convergence == 0) {
        return(fit_boot$coefficients)
      } else {
        return(rep(NA, n_params))
      }
    }, error = function(e) {
      return(rep(NA, n_params))
    })
  }

  # Esegui bootstrap
  if (progress && !parallel) {
    cat("Eseguo", nboot, "replicazioni bootstrap...\n")
  }

  if (parallel) {
    boot_results <- parallel::parLapply(
      cl,
      1:nboot,
      function(b) boot_single(b, object, data, method)
    )
  } else {
    if (progress) {
      boot_results <- pbapply::pblapply(
        1:nboot,
        function(b) boot_single(b, object, data, method)
      )
    } else {
      boot_results <- lapply(
        1:nboot,
        function(b) boot_single(b, object, data, method)
      )
    }
  }

  # Organizza risultati
  boot_coef <- do.call(rbind, boot_results)

  # Assegna nomi ai parametri
  if (is.null(names(object$coefficients))) {
    param_names <- colnames(model.matrix(object$formula_fixed,
                                         data = eval(object$call$data)))
  } else {
    param_names <- names(object$coefficients)
  }

  colnames(boot_coef) <- param_names

  # Rimuovi righe con NA (convergenza fallita)
  valid_rows <- complete.cases(boot_coef)
  boot_coef_clean <- boot_coef[valid_rows, , drop = FALSE]

  n_failed <- sum(!valid_rows)
  if (n_failed > 0) {
    warning(n_failed, " replicazioni bootstrap non sono convergite")
  }

  # Calcola statistiche
  ci_lower <- apply(boot_coef_clean, 2, quantile, probs = alpha/2, na.rm = TRUE)
  ci_upper <- apply(boot_coef_clean, 2, quantile, probs = 1 - alpha/2, na.rm = TRUE)
  se <- apply(boot_coef_clean, 2, sd, na.rm = TRUE)

  # Aggiungi nomi all'originale
  original_named <- object$coefficients
  names(original_named) <- param_names

  result <- list(
    boot_coef = boot_coef_clean,
    original = original_named,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    se = se,
    level = level,
    nboot = nrow(boot_coef_clean),
    n_failed = n_failed,
    method = method
  )

  class(result) <- "bootstrap_lqmm2"
  return(result)
}

#' Predict method for lqmm2fast (helper function)
#' @keywords internal
predict_lqmm2 <- function(object, newdata = NULL) {

  if (is.null(newdata)) {
    stop("newdata required")
  }

  # Matrice design effetti fissi
  X <- model.matrix(object$formula_fixed, data = newdata)

  # Predizioni solo effetti fissi
  fitted <- as.vector(X %*% object$coefficients)

  return(fitted)
}

#' Print method for bootstrap results
#'
#' @param x A bootstrap_lqmm2 object
#' @param ... Additional arguments
#' @export
print.bootstrap_lqmm2 <- function(x, ...) {
  cat("\nBootstrap Results for Multilevel Quantile Mixed Model\n")
  cat("======================================================\n\n")
  cat("Method:", x$method, "\n")
  cat("Number of successful replicates:", x$nboot, "\n")
  if (x$n_failed > 0) {
    cat("Failed replicates:", x$n_failed, "\n")
  }
  cat("Confidence level:", x$level, "\n\n")

  # Tabella risultati
  results_table <- data.frame(
    Estimate = x$original,
    SE = x$se,
    CI_lower = x$ci_lower,
    CI_upper = x$ci_upper
  )

  print(results_table, digits = 4)

  invisible(x)
}

#' Summary method for bootstrap results
#'
#' @param object A bootstrap_lqmm2 object
#' @param ... Additional arguments
#' @export
summary.bootstrap_lqmm2 <- function(object, ...) {
  print(object)

  cat("\nBootstrap coefficient distribution:\n")
  print(summary(object$boot_coef))

  invisible(object)
}

#' Plot bootstrap distributions
#'
#' @param x A bootstrap_lqmm2 object
#' @param ... Additional arguments passed to hist
#' @export
plot.bootstrap_lqmm2 <- function(x, ...) {

  n_params <- ncol(x$boot_coef)
  param_names <- colnames(x$boot_coef)

  # Layout dei plot
  par(mfrow = c(ceiling(n_params/2), 2))

  for (i in 1:n_params) {
    hist(x$boot_coef[, i],
         main = paste("Bootstrap:", param_names[i]),
         xlab = param_names[i],
         col = "lightblue",
         border = "white",
         ...)

    # Aggiungi linee verticali
    abline(v = x$original[i], col = "red", lwd = 2, lty = 1)
    abline(v = x$ci_lower[i], col = "blue", lwd = 2, lty = 2)
    abline(v = x$ci_upper[i], col = "blue", lwd = 2, lty = 2)

    legend("topright",
           legend = c("Original", "CI"),
           col = c("red", "blue"),
           lty = c(1, 2),
           lwd = 2,
           cex = 0.8)
  }

  par(mfrow = c(1, 1))
  invisible(x)
}
