#' Extract coefficients from lqmm2fast object
#'
#' @param object An object of class "lqmm2fast"
#' @param ... Additional arguments
#' @export
coef.lqmm2fast <- function(object, ...) {
  object$coefficients
}

#' Extract fixed effects
#'
#' @param object An object of class "lqmm2fast"
#' @export
#' @importFrom nlme fixef
fixed_effects <- function(object) {
  UseMethod("fixed_effects")
}

#' Variance-Covariance Matrix of Random Effects
#'
#' @param x A fitted model object
#' @param ... Additional arguments
#' @importFrom nlme VarCorr
#' @export VarCorr
#' @name VarCorr
NULL


#' @export
fixed_effects.lqmm2fast <- function(object) {
  object$fixed_effects
}

#' Extract random effects
#'
#' @param object An object of class "lqmm2fast"
#' @export
random_effects <- function(object) {
  UseMethod("random_effects")
}

#' @export
random_effects.lqmm2fast <- function(object) {
  object$random_effects
}

#' Fitted values
#'
#' @param object An object of class "lqmm2fast"
#' @param ... Additional arguments
#' @export
fitted.lqmm2fast <- function(object, ...) {
  warning("fitted() non ancora implementato completamente")
  return(NULL)
}

#' Residuals
#'
#' @param object An object of class "lqmm2fast"
#' @param ... Additional arguments
#' @export
residuals.lqmm2fast <- function(object, ...) {
  warning("residuals() non ancora implementato completamente")
  return(NULL)
}


#' Variance-Covariance Matrix of Random Effects
#'
#' @param x A fitted model object
#' @param ... Additional arguments
#' @importFrom nlme VarCorr
#' @export VarCorr
#' @name VarCorr
NULL

#' Variance-Covariance Matrix of Random Effects
#'
#' @param x A fitted model object
#' @param ... Additional arguments
#' @importFrom nlme VarCorr
#' @export VarCorr
#' @name VarCorr
NULL

#' @rdname VarCorr
#' @param sigma Optional residual standard error (not used)
#' @export
VarCorr.lqmm2fast <- function(x, sigma = NULL, ...) {
  # Estrai matrice effetti random
  re_matrix <- x$random_effects
  if (is.null(re_matrix)) {
    warning("No random effects in model")
    return(NULL)
  }

  # Il metodo dipende da come è stato stimato il modello
  if (x$variance_method == "em") {
    # Usa il parametro theta_z stimato dal modello EM
    if (is.null(x$theta_z)) {
      warning("EM method was used but no theta_z found")
      return(NULL)
    }
    result <- x$theta_z^2

  } else {
    # Metodo semplice: usa varianza empirica (con avviso)
    variances <- apply(re_matrix, 2, var)
    result <- variances

    # Aggiungi attributo per avvisare l'utente
    attr(result, "note") <- "Empirical variance (may underestimate true variance)"
  }

  names(result) <- colnames(re_matrix)

  # Aggiungi classe
  class(result) <- c("VarCorr.lqmm2fast", "numeric")
  attr(result, "model") <- "lqmm2fast"
  attr(result, "method") <- x$variance_method

  return(result)
}

#' Print method for VarCorr.lqmm2fast
#'
#' @param x A VarCorr.lqmm2fast object
#' @param ... Additional arguments
#' @export
print.VarCorr.lqmm2fast <- function(x, ...) {
  method <- attr(x, "method")
  note <- attr(x, "note")

  cat("Random effects variance")
  if (!is.null(method)) {
    cat(" (method:", method, ")")
  }
  cat(":\n")

  print(unclass(x), digits = 4)

  if (!is.null(note)) {
    cat("\nNote:", note, "\n")
  }

  invisible(x)
}
