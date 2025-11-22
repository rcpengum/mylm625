# tests/testthat/test-my_lm.R
# Comprehensive tests for my_lm(), summary.my_lm(), print methods, and predict.my_lm()

test_that("my_lm and lm produce (almost) identical results for simple regression", {
  set.seed(625)
  n <- 200
  x <- rnorm(n)
  y <- 1 + 2 * x + rnorm(n, sd = 0.5)
  dat <- data.frame(x = x, y = y)

  fit_lm   <- stats::lm(y ~ x, data = dat)
  fit_mylm <- my_lm(y ~ x, data = dat)

  # 1) coefficients
  expect_equal(
    unname(coef(fit_mylm)),
    unname(coef(fit_lm)),
    tolerance = 1e-10
  )

  # 2) fitted values
  expect_equal(
    unname(fit_mylm$fitted.values),
    unname(stats::fitted(fit_lm)),
    tolerance = 1e-10
  )

  # 3) residuals
  expect_equal(
    unname(fit_mylm$residuals),
    unname(stats::residuals(fit_lm)),
    tolerance = 1e-10
  )

  # 4) sigma (residual standard error)
  expect_equal(
    fit_mylm$sigma,
    summary(fit_lm)$sigma,
    tolerance = 1e-10
  )

  # 5) variance–covariance matrix (ignore dimnames)
  expect_equal(
    unname(fit_mylm$vcov),
    unname(stats::vcov(fit_lm)),
    tolerance = 1e-10
  )
})

test_that("my_lm works correctly for multiple predictors and matches lm", {
  set.seed(625)
  n <- 300
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  x3 <- rbinom(n, size = 1, prob = 0.3)
  y  <- 1 + 2 * x1 - 3 * x2 + 0.5 * x3 + rnorm(n, sd = 0.7)
  dat <- data.frame(y = y, x1 = x1, x2 = x2, x3 = x3)

  fit_lm   <- stats::lm(y ~ x1 + x2 + x3, data = dat)
  fit_mylm <- my_lm(y ~ x1 + x2 + x3, data = dat)

  # Same number of coefficients
  expect_identical(length(coef(fit_mylm)), length(coef(fit_lm)))

  # Coefficients close (ignore names)
  expect_equal(
    unname(coef(fit_mylm)),
    unname(coef(fit_lm)),
    tolerance = 1e-10
  )

  # R-squared and adjusted R-squared
  sum_lm <- summary(fit_lm)
  expect_equal(fit_mylm$r.squared,     sum_lm$r.squared,     tolerance = 1e-10)
  expect_equal(fit_mylm$adj.r.squared, sum_lm$adj.r.squared, tolerance = 1e-10)
})

test_that("summary.my_lm produces a correct coefficient table", {
  set.seed(777)
  n <- 150
  x <- rnorm(n)
  y <- -1 + 0.7 * x + rnorm(n, sd = 1)
  dat <- data.frame(x = x, y = y)

  fit_lm   <- stats::lm(y ~ x, data = dat)
  fit_mylm <- my_lm(y ~ x, data = dat)

  sum_lm   <- summary(fit_lm)
  sum_mylm <- summary(fit_mylm)

  expect_s3_class(sum_mylm, "summary_my_lm")
  expect_true(is.matrix(sum_mylm$coefficients))

  # Compare coefficient statistics (ignore names)
  expect_equal(
    unname(sum_mylm$coefficients[, "Estimate"]),
    unname(sum_lm$coefficients[, "Estimate"]),
    tolerance = 1e-10
  )

  expect_equal(
    unname(sum_mylm$coefficients[, "Std. Error"]),
    unname(sum_lm$coefficients[, "Std. Error"]),
    tolerance = 1e-10
  )

  expect_equal(
    unname(sum_mylm$coefficients[, "t value"]),
    unname(sum_lm$coefficients[, "t value"]),
    tolerance = 1e-10
  )

  expect_equal(
    unname(sum_mylm$coefficients[, "Pr(>|t|)"]),
    unname(sum_lm$coefficients[, "Pr(>|t|)"]),
    tolerance = 1e-10
  )

  # Residual df and sigma
  expect_equal(sum_mylm$df.residual, sum_lm$df[2])
  expect_equal(sum_mylm$sigma,       sum_lm$sigma, tolerance = 1e-10)
})

test_that("predict.my_lm matches predict.lm for newdata and uses fitted values by default", {
  set.seed(999)
  n <- 120
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  y  <- 5 + 1.5 * x1 - 0.8 * x2 + rnorm(n, sd = 0.4)
  dat <- data.frame(y = y, x1 = x1, x2 = x2)

  fit_lm   <- stats::lm(y ~ x1 + x2, data = dat)
  fit_mylm <- my_lm(y ~ x1 + x2, data = dat)

  # 1) Default predict() returns fitted values
  preds_default <- predict(fit_mylm)
  expect_equal(
    unname(preds_default),
    unname(fit_mylm$fitted.values),
    tolerance = 1e-10
  )

  # 2) Predictions on newdata
  newdat    <- dat[1:10, ]
  preds_lm  <- predict(fit_lm,   newdata = newdat)
  preds_mylm <- predict(fit_mylm, newdata = newdat)

  expect_equal(
    unname(preds_mylm),
    unname(as.numeric(preds_lm)),
    tolerance = 1e-10
  )
})

test_that("my_lm object has correct structure and S3 methods run without error", {
  set.seed(321)
  x <- rnorm(50)
  y <- 3 - 2 * x + rnorm(50, sd = 0.2)
  dat <- data.frame(x = x, y = y)

  fit <- my_lm(y ~ x, data = dat)

  expect_s3_class(fit, "my_lm")

  expected_components <- c(
    "coefficients", "fitted.values", "residuals",
    "sigma", "df.residual", "r.squared", "adj.r.squared",
    "vcov", "terms", "model", "call"
  )

  expect_true(all(expected_components %in% names(fit)))

  expect_type(fit$coefficients, "double")
  expect_gte(length(fit$coefficients), 2L)

  expect_equal(length(fit$fitted.values), nrow(dat))
  expect_equal(length(fit$residuals),     nrow(dat))

  # print() and summary() should not error (they are allowed to print output)
  expect_no_error(print(fit))
  expect_no_error(print(summary(fit)))
})
