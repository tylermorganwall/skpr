test_that("eval_design computes blocked D-efficiency accurately when det(X'V^-1 X) overflows", {
  exact_blocked_d = function(res) {
    mm = attr(res, "model_matrix")
    V = attr(res, "variance.matrix")
    logdet = as.numeric(determinant(t(mm) %*% solve(V, mm), logarithm = TRUE)$modulus)
    100 * exp(logdet / ncol(mm)) / nrow(mm)
  }

  # Moderate blocked design where det(X'V^-1 X) is finite
  set.seed(1)
  n_blocks_small = 8
  N_small = n_blocks_small * 4
  df_small = data.frame(
    Block1 = factor(rep(seq_len(n_blocks_small), each = 4)),
    x1 = rep(rep(c(-1, 1), length.out = n_blocks_small), each = 4),
    x2 = sample(c(-1, 1), N_small, replace = TRUE),
    x3 = sample(c(-1, 1), N_small, replace = TRUE)
  )
  res_small = suppressWarnings(eval_design(df_small, model = ~ (.)^2, alpha = 0.05, blocking = TRUE))
  expect_equal(get_optimality(res_small, "D")$D, exact_blocked_d(res_small), tolerance = 1e-6)

  res_small_mc = suppressWarnings(eval_design_mc(
    df_small,
    model = ~ (.)^2,
    alpha = 0.05,
    blocking = TRUE,
    nsim = 5,
    progress = FALSE
  ))
  expect_equal(get_optimality(res_small_mc, "D")$D, exact_blocked_d(res_small), tolerance = 1e-6)

  # Blocked design where det(X'V^-1 X) overflows double (> 1e308)
  set.seed(1)
  n_blocks = 80
  N = n_blocks * 4
  wp = rep(rep(c(-1, 1), length.out = n_blocks), each = 4)
  sp = matrix(sample(c(-1, 1), N * 17, replace = TRUE), nrow = N)
  df_med = data.frame(Block1 = factor(rep(seq_len(n_blocks), each = 4)), x1 = wp, sp)
  colnames(df_med)[-(1:2)] = paste0("x", 2:18)
  res_med = suppressWarnings(eval_design(df_med, model = ~ (.)^2, alpha = 0.05, blocking = TRUE))
  expect_true(is.infinite(DOptimalityBlocked(attr(res_med, "model_matrix"), attr(res_med, "variance.matrix"))))
  expect_equal(get_optimality(res_med, "D")$D, exact_blocked_d(res_med), tolerance = 1e-6)

  # Larger blocked design where sqrt(det(X'V^-1 X)) also overflows (> 1e616)
  set.seed(2)
  n_blocks_lg = 160
  N_lg = n_blocks_lg * 4
  wp_lg = rep(rep(c(-1, 1), length.out = n_blocks_lg), each = 4)
  sp_lg = matrix(sample(c(-1, 1), N_lg * 24, replace = TRUE), nrow = N_lg)
  df_lg = data.frame(Block1 = factor(rep(seq_len(n_blocks_lg), each = 4)), x1 = wp_lg, sp_lg)
  colnames(df_lg)[-(1:2)] = paste0("x", 2:25)
  res_lg = suppressWarnings(eval_design(df_lg, model = ~ (.)^2, alpha = 0.05, blocking = TRUE))
  expect_true(is.finite(get_optimality(res_lg, "D")$D))
  expect_equal(get_optimality(res_lg, "D")$D, exact_blocked_d(res_lg), tolerance = 1e-6)
})
