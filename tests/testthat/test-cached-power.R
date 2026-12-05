test_that("cached information gives the same effect and parameter power", {
  design = expand.grid(a = c(-1, 1), b = c("a", "b", "c"), rep = 1:3)
  X = model.matrix(~ a * b, data = design)
  attr(design, "model_matrix") = X
  levels = c(1L, 1L, 2L, 2L)
  b = seq_len(ncol(X)) / 10
  alpha = 0.05
  df = nrow(X) - ncol(X)
  V = diag(nrow(X)) + outer(design$rep, design$rep, `==`)
  for (vinv in list(NULL, solve(V))) {
    reference_power = function(L) {
      precision = if (is.null(vinv)) diag(nrow(X)) else vinv
      covariance = solve(t(X) %*% precision %*% X)
      lambda = t(L %*% b) %*% solve(L %*% covariance %*% t(L)) %*% L %*% b
      calculatepower(X, L, lambda, alpha, df)
    }
    effects = list(1L, 2L, 3:4, 5:6)
    expected_effects = vapply(effects, function(i) {
      reference_power(diag(ncol(X))[i, , drop = FALSE])
    }, 0.0)
    expected_parameters = vapply(seq_len(ncol(X)), function(i) {
      reference_power(diag(ncol(X))[i, , drop = FALSE])
    }, 0.0)
    expect_identical(effectpower(design, levels, b, alpha, vinv), expected_effects)
    expect_identical(parameterpower(design, levels, b, alpha, vinv), expected_parameters)
  }
})

test_that("zero-df contrasts still skip solving a singular information matrix", {
  design = data.frame(a = c(1, 1))
  attr(design, "model_matrix") = cbind("(Intercept)" = 1, a = design$a)
  b = c(0, 1)
  expect_equal(effectpower(design, c(1L, 1L), b, 0.05), c(NA_real_, NA_real_))
  expect_equal(parameterpower(design, c(1L, 1L), b, 0.05), c(NA_real_, NA_real_))
})
