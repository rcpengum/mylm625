# mylm625

An educational R package that implements a simplified version of the
ordinary least squares (OLS) estimator **from scratch**.

`mylm625` provides:

- A linear model fitting function: `my_lm()`
- S3 methods:
  - `print.my_lm()`
  - `summary.my_lm()`
  - `print.summary_my_lm()`
  - `predict.my_lm()`
- Full roxygen2 documentation
- Comprehensive testthat tests

---

## Installation

```r
# install.packages("devtools")
devtools::install_github("rcpengum/mylm625")
```

Load the package:

```r
library(mylm625)
```

---

## Example: Fit a model using `my_lm()`

```r
set.seed(123)
x <- rnorm(100)
y <- 1 + 2 * x + rnorm(100)
df <- data.frame(x, y)

fit <- my_lm(y ~ x, data = df)
fit
```

Example output:

```
my_lm(formula = y ~ x, data = df)

Coefficients:
(Intercept)          x 
     1.04          1.97
```

---

## Summary method

```r
summary(fit)
```

Produces:

- Estimate  
- Standard Error  
- t value  
- p value  

and:

- Residual standard error  
- R-squared  
- Adjusted R-squared  
- Degrees of freedom  

---

## Prediction

```r
newdat <- data.frame(x = c(-1, 0, 1))
predict(fit, newdat)
```

---

## How `my_lm()` works internally

This function computes:

### 1. Coefficients  

β̂ = (Xᵀ X)^(-1) Xᵀ y

### 2. Fitted values  

ŷ = X β̂

### 3. Residuals  

e = y - ŷ

### 4. Residual standard error  

sqrt( Σ(e_i^2) / (n - p) )

### 5. Standard errors  

SE(β̂) = sqrt( diag( σ² (Xᵀ X)^(-1) ) )

### 6. t-statistics and p-values  

All computations are implemented **without using R's built-in `lm()`**.

---

## Comparison with base R `lm()`

```r
fit1 <- my_lm(y ~ x, data = df)
fit2 <- lm(y ~ x, data = df)

coef(fit1)
coef(fit2)
```

---

## Testing

This package includes 25+ unit tests covering:

- coefficient correctness  
- fitted values and residuals  
- summary table  
- prediction  
- error handling  
- S3 method registration  

Run all tests:

```r
devtools::test()
```

---

## Documentation

Generate documentation:

```r
devtools::document()
```

---

## Vignette

Build vignettes:

```r
devtools::build_vignettes()
```

---

## License

MIT License © 2025 Ruicong Peng


