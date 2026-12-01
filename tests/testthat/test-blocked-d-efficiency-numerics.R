test_that("blocked log helper returns normalized efficiency after determinant overflow", {
  X = 10 * diag(200)
  V = diag(200)
  logdet = as.numeric(determinant(crossprod(X, solve(V, X)), logarithm = TRUE)$modulus)

  expect_equal(logdet, 200 * log(100), tolerance = 1e-12)
  expect_true(is.infinite(DOptimalityBlocked(X, V)))
  expect_equal(100 * DOptimalityBlockedLog(X, V), 50, tolerance = 1e-12)

  # This also overflows the old helper's square root of the determinant.
  X = 100 * diag(200)
  expect_equal(100 * DOptimalityBlockedLog(X, V), 5000, tolerance = 1e-12)
})

test_that("blocked log helper agrees with an independent ordinary-scale calculation", {
  set.seed(9301)
  X = cbind(1, matrix(rnorm(32 * 6), nrow = 32))
  Z = model.matrix(~ 0 + factor(rep(seq_len(8), each = 4)))
  V = diag(32) + 0.75 * tcrossprod(Z)
  information = crossprod(X, solve(V, X))
  logdet = as.numeric(determinant(information, logarithm = TRUE)$modulus)
  expected = 100 * exp(logdet / ncol(X)) / nrow(X)
  actual = 100 * DOptimalityBlockedLog(X, V)
  direct = 100 * DOptimalityBlocked(X, V)^(1 / ncol(X)) / nrow(X)

  expect_true(is.finite(expected) && expected > 0)
  expect_equal(actual / expected, 1, tolerance = 1e-12)
  expect_equal(direct / expected, 1, tolerance = 1e-12)
  expect_equal(100 * DOptimalityBlockedLog(matrix(2, 8, 1), diag(8)), 400)
})

test_that("blocked log helper preserves positive efficiency when the determinant underflows", {
  X = 0.1 * diag(200)
  V = diag(200)
  logdet = as.numeric(determinant(crossprod(X), logarithm = TRUE)$modulus)

  expect_equal(logdet, -200 * log(100), tolerance = 1e-12)
  expect_identical(DOptimalityBlocked(X, V), 0)
  # Compare the ratio so an absolute tolerance cannot accept an erroneous zero.
  expect_equal((100 * DOptimalityBlockedLog(X, V)) / 0.005, 1, tolerance = 1e-12)

  X = exp(-740 / 400) * diag(200)
  expected = 100 * exp(-740 / 200) / 200
  raw_determinant = DOptimalityBlocked(X, V)
  expect_true(raw_determinant > 0 && raw_determinant < .Machine$double.xmin)
  expect_equal((100 * DOptimalityBlockedLog(X, V)) / expected, 1, tolerance = 1e-12)
})

test_that("blocked log helper returns zero for an exactly zero information direction", {
  X = 10 * diag(20)
  X[, 20] = 0
  V = diag(20)

  expect_identical(DOptimalityBlocked(X, V), 0)
  expect_identical(DOptimalityBlockedLog(X, V), 0)
})

test_that("blocked log helper returns zero for dense exactly duplicated columns", {
  for (dimensions in list(c(32L, 7L), c(320L, 172L))) {
    N = dimensions[[1]]
    p = dimensions[[2]]
    X = sin(outer(seq_len(N), seq_len(p), "*") * 1.2345)
    X[, p] = X[, 1]

    # The exact duplicated columns make the determinant mathematically zero.
    # Taking a log determinant of the information matrix can miss this dependence.
    expect_identical(DOptimalityBlockedLog(X, diag(N)), 0)
  }
})

test_that("blocked log helper preserves an ill-conditioned positive determinant", {
  X = diag(c(rep(1, 199), 1e-8))
  expected = 100 * exp(2 * log(1e-8) / 200) / 200

  # A naive default numerical-rank check would incorrectly zero this result.
  expect_equal((100 * DOptimalityBlockedLog(X, diag(200))) / expected,
               1, tolerance = 1e-12)
})

test_that("blocked log helper retains information lost by forming crossprod", {
  X = cbind(c(1, 0, 0), c(1, 1e-8, 0))
  expected = 1e-8 / 3

  # Analytically det(X'X) = 1e-16, but crossprod rounds 1 + 1e-16 to 1.
  expect_equal(DOptimalityBlockedLog(X, diag(3)) / expected,
               1, tolerance = 1e-12)
})

test_that("blocked log helper keeps extreme column scales in log space", {
  X = diag(c(1e200, 1e-200))
  expect_equal(DOptimalityBlockedLog(X, diag(2)) / 0.5,
               1, tolerance = 1e-12)

  subnormal_X = diag(c(1e-320, 1e300))
  expected_subnormal = subnormal_X[1, 1] * subnormal_X[2, 2] / 2
  expect_equal(DOptimalityBlockedLog(subnormal_X, diag(2)) / expected_subnormal,
               1, tolerance = 1e-12)

  # Whitening the unscaled first column would overflow despite a finite result.
  result = DOptimalityBlockedLog(X, 1e-300 * diag(2))
  expect_true(is.finite(result))
  expect_equal(result / 5e299, 1, tolerance = 1e-12)

  # exp(logdet) overflows here; exp(logdet - log(N)) remains representable.
  result = DOptimalityBlockedLog(matrix(1e154, 4, 1), diag(4))
  expect_true(is.finite(result))
  expect_equal(result / 1e308, 1, tolerance = 1e-12)
})

test_that("blocked log helper detects dependence after covariance whitening", {
  x = seq(-1, 1, length.out = 8)
  X = cbind(1, x, 2 + 3 * x)
  block = rep(seq_len(2), each = 4)
  V = diag(8) + 0.75 * outer(block, block, "==")

  expect_identical(DOptimalityBlockedLog(X, V), 0)
  expect_identical(DOptimalityBlockedLog(cbind(diag(2), 1), diag(2)), 0)
})

test_that("blocked log helper restores column units and respects permutations", {
  set.seed(9302)
  X = cbind(1, matrix(rnorm(8 * 3), nrow = 8))
  V = (-0.4)^abs(outer(seq_len(8), seq_len(8), "-"))
  logdet = as.numeric(determinant(crossprod(X, solve(V, X)), logarithm = TRUE)$modulus)
  expected = exp(logdet / ncol(X)) / nrow(X)
  expect_equal(DOptimalityBlockedLog(X, V) / expected, 1, tolerance = 1e-12)

  scales = c(1e-100, -4, 1e100, 0.5)
  scaled_X = sweep(X, 2, scales, "*")
  expected_scaled = expected * exp(2 * mean(log(abs(scales))))
  expect_equal(DOptimalityBlockedLog(scaled_X, V) / expected_scaled,
               1, tolerance = 1e-12)

  rows = c(6, 1, 8, 3, 5, 4, 2, 7)
  columns = c(4, 2, 1, 3)
  expect_equal(
    DOptimalityBlockedLog(scaled_X[rows, columns], V[rows, rows]) / expected_scaled,
    1, tolerance = 1e-12
  )
})

test_that("blocked log helper rejects invalid inputs before native matrix operations", {
  X = cbind(1, c(-1, 0, 1))
  expect_error(DOptimalityBlockedLog(matrix(numeric(), 0, 1), matrix(numeric(), 0, 0)),
               "at least one run and one parameter")
  expect_error(DOptimalityBlockedLog(matrix(numeric(), 1, 0), diag(1)),
               "at least one run and one parameter")
  expect_error(DOptimalityBlockedLog(X, diag(2)), "one row per design run")
  expect_error(DOptimalityBlockedLog(X, matrix(1, 3, 2)), "one row per design run")

  nonfinite_X = X
  nonfinite_X[1, 1] = NA_real_
  expect_error(DOptimalityBlockedLog(nonfinite_X, diag(3)), "finite design and covariance")
  nonfinite_V = diag(3)
  nonfinite_V[1, 1] = Inf
  expect_error(DOptimalityBlockedLog(X, nonfinite_V), "finite design and covariance")

  asymmetric_V = diag(3)
  asymmetric_V[1, 2] = 0.2
  expect_error(DOptimalityBlockedLog(X, asymmetric_V), "must be symmetric")
  expect_error(DOptimalityBlockedLog(X, matrix(1, 3, 3)), "must be positive definite")
  expect_error(DOptimalityBlockedLog(X, diag(c(1, -1, 1))), "must be positive definite")
  expect_error(DOptimalityBlockedLog(matrix(1, 2, 3), -diag(2)), "must be positive definite")
})

test_that("blocked Monte Carlo evaluation keeps D-efficiency finite after determinant overflow", {
  set.seed(1)
  n_blocks = 80
  N = n_blocks * 4
  whole_plot = rep(rep(c(-1, 1), length.out = n_blocks), each = 4)
  subplot = matrix(sample(c(-1, 1), N * 17, replace = TRUE), nrow = N)
  design = data.frame(
    Block1 = factor(rep(seq_len(n_blocks), each = 4)),
    x1 = whole_plot,
    subplot
  )
  colnames(design)[-(1:2)] = paste0("x", 2:18)

  # Only the final deterministic optimality calculation is under test here.
  # Two simulations exercise real model fitting without estimating power precisely.
  result = suppressWarnings(eval_design_mc(
    design,
    model = ~ (.)^2,
    blocking = TRUE,
    nsim = 2,
    calceffect = FALSE,
    progress = FALSE
  ))
  X = attr(result, "model_matrix_cor")
  V = attr(result, "variance.matrix")
  logdet = as.numeric(determinant(crossprod(X, solve(V, X)), logarithm = TRUE)$modulus)
  expected = 100 * exp(logdet / ncol(X)) / nrow(X)
  actual = get_optimality(result, "D")$D

  expect_equal(dim(X), c(320L, 172L))
  expect_true(is.infinite(DOptimalityBlocked(X, V)))
  expect_true(is.finite(actual))
  expect_equal(actual / expected, 1, tolerance = 1e-10)
})
