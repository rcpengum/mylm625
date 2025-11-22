#' Fit a Linear Regression Model (from scratch)
#'
#' `my_lm()` fits a linear regression model using ordinary least squares (OLS).
#' This is a simplified re-implementation of `stats::lm()` for educational
#' purposes in the context of this homework.
#'
#' @param formula A model formula, e.g. `y ~ x1 + x2`.
#' @param data A data frame containing the variables in the model.
#'
#' @return An object of class `"my_lm"` containing:
#' \describe{
#'   \item{coefficients}{Estimated regression coefficients.}
#'   \item{fitted.values}{Predicted (fitted) values.}
#'   \item{residuals}{Observed minus fitted values.}
#'   \item{sigma}{Residual standard error.}
#'   \item{df.residual}{Residual degrees of freedom.}
#'   \item{r.squared}{R-squared.}
#'   \item{adj.r.squared}{Adjusted R-squared.}
#'   \item{vcov}{Variance–covariance matrix of the coefficients.}
#'   \item{terms}{Model terms object.}
#'   \item{model}{Model frame used to fit the model.}
#'   \item{call}{The original function call.}
#' }
#'
#' @examples
#' set.seed(123)
#' x <- rnorm(100)
#' y <- 1 + 2 * x + rnorm(100, sd = 0.3)
#' df <- data.frame(x = x, y = y)
#' fit <- my_lm(y ~ x, data = df)
#' summary(fit)
#'
#' @export
my_lm <- function(formula, data) {

  call <- match.call()

  ## Build model frame, response and design matrix
  mf <- stats::model.frame(formula = formula, data = data)
  y  <- stats::model.response(mf)
  X  <- stats::model.matrix(attr(mf, "terms"), data = mf)

  n <- nrow(X)
  p <- ncol(X)

  ## OLS estimator: beta = (X'X)^(-1) X'y
  XtX     <- crossprod(X)
  XtX_inv <- solve(XtX)
  XtY     <- crossprod(X, y)
  beta_hat <- XtX_inv %*% XtY

  ## Fitted values and residuals (drop any names)
  fitted    <- unname(as.vector(X %*% beta_hat))
  residuals <- unname(y - fitted)

  df_resid <- n - p

  ## Residual variance and sigma
  rss    <- sum(residuals^2)
  sigma2 <- rss / df_resid
  sigma  <- sqrt(sigma2)

  ## Variance–covariance matrix of coefficients
  vcov_beta <- as.matrix(sigma2 * XtX_inv)

  ## R-squared and adjusted R-squared
  tss    <- sum((y - mean(y))^2)
  r2     <- 1 - rss / tss
  adj_r2 <- 1 - (1 - r2) * (n - 1) / df_resid

  out <- list(
    coefficients   = as.vector(beta_hat),
    fitted.values  = fitted,
    residuals      = residuals,
    sigma          = sigma,
    df.residual    = df_resid,
    r.squared      = r2,
    adj.r.squared  = adj_r2,
    vcov           = vcov_beta,
    terms          = attr(mf, "terms"),
    model          = mf,
    call           = call
  )

  class(out) <- "my_lm"
  out
}

#' Print method for my_lm objects
#'
#' @param x A \code{my_lm} object.
#' @param ... Ignored.
#'
#' @export
print.my_lm <- function(x, ...) {
  cat("Call:\n")
  print(x$call)
  cat("\nCoefficients:\n")
  print(x$coefficients)
  invisible(x)
}

#' Summary method for my_lm objects
#'
#' @param object A \code{my_lm} object.
#' @param ... Ignored.
#'
#' @return An object of class \code{"summary_my_lm"}.
#'
#' @export
summary.my_lm <- function(object, ...) {

  beta <- object$coefficients
  se   <- sqrt(diag(object$vcov))
  tval <- beta / se
  pval <- 2 * stats::pt(-abs(tval), df = object$df.residual)

  coef_tab <- cbind(
    Estimate    = beta,
    "Std. Error" = se,
    "t value"    = tval,
    "Pr(>|t|)"   = pval
  )

  out <- list(
    call          = object$call,
    coefficients  = coef_tab,
    sigma         = object$sigma,
    df.residual   = object$df.residual,
    r.squared     = object$r.squared,
    adj.r.squared = object$adj.r.squared
  )

  class(out) <- "summary_my_lm"
  out
}

#' Print method for summary_my_lm objects
#'
#' @param x A \code{summary_my_lm} object.
#' @param ... Ignored.
#'
#' @export
print.summary_my_lm <- function(x, ...) {
  cat("Call:\n")
  print(x$call)
  cat("\nCoefficients:\n")
  stats::printCoefmat(x$coefficients, P.values = TRUE, has.Pvalue = TRUE)

  cat("\nResidual standard error:",
      format(signif(x$sigma, 4)),
      "on", x$df.residual, "degrees of freedom\n")
  cat("Multiple R-squared:",
      format(signif(x$r.squared, 4)),
      ", Adjusted R-squared:",
      format(signif(x$adj.r.squared, 4)),
      "\n")

  invisible(x)
}

#' Prediction method for my_lm objects
#'
#' @param object A \code{my_lm} object.
#' @param newdata Optional data frame of new observations. If \code{NULL},
#'   the fitted values are returned.
#' @param ... Ignored.
#'
#' @return A numeric vector of predictions.
#'
#' @export
predict.my_lm <- function(object, newdata = NULL, ...) {

  if (is.null(newdata)) {
    return(object$fitted.values)
  }

  mf_new <- stats::model.frame(object$terms, data = newdata,
                               na.action = stats::na.pass)
  X_new <- stats::model.matrix(object$terms, data = mf_new)

  as.vector(X_new %*% object$coefficients)
}


