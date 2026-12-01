test_that("I is the pointwise mean on the joint grid under every coding", {
  candidates = expand.grid(flour = factor(LETTERS[1:3]), x = -1:1, y = -1:1)
  grid = expand.grid(flour = factor(LETTERS[1:3]), x = (-4:4)/4, y = (-4:4)/4)
  grid = subset(grid, flour == "A" | (flour == "B" & x + y <= 0) | (flour == "C" & x + y >= 0))
  for (coding in list(contr.simplex, contr.sum, contr.treatment)) {
    set.seed(82)
    d = gen_design(candidates, ~ flour * (x + y), 24, optimality = "I", repeats = 3,
                   contrasts = coding, high_resolution_candidate_set = grid)
    X = attr(d, "model_matrix")
    G = model.matrix(attr(d, "generating_model"), grid, contrasts.arg = list(flour = coding))
    expect_equal(attr(d, "moments.matrix"), crossprod(G)/nrow(G))
    expected = mean(rowSums((G %*% solve(crossprod(X))) * G))
    expect_equal(attr(d, "I"), expected)
    expect_equal(attr(eval_design(d, contrasts = contr.treatment), "I"), expected)
    expect_equal(attr(eval_design_mc(d, nsim = 2, contrasts = contr.sum), "I"), expected)
  }
})

test_that("unconstrained moments integrate continuous powers and actual factor contrasts", {
  candidates = expand.grid(x = -1:1, flour = factor(LETTERS[1:3]))
  model = ~ x * flour + I(x^2)
  # Three-point Gauss-Legendre quadrature is exact through degree five.
  grid = expand.grid(x = c(-sqrt(3/5), 0, sqrt(3/5)), flour = factor(LETTERS[1:3]))
  weights = rep(c(5, 8, 5)/54, times = 3)
  for (coding in list(contr.simplex, contr.sum, contr.treatment)) {
    d = gen_design(candidates, model, 16, optimality = "I", repeats = 2, contrasts = coding)
    G = model.matrix(attr(d, "generating_model"), grid, contrasts.arg = list(flour = coding))
    expect_equal(attr(d, "moments.matrix"), crossprod(G * sqrt(weights)))
  }
})

test_that("split-plot I uses the joint grid in whole-plot and subplot column order", {
  candidates = expand.grid(x = -1:1, flour = factor(LETTERS[1:3]))
  whole = data.frame(flour = factor(rep(c("C", "B", "A"), 2), levels = c("C", "B", "A")))
  grid = subset(candidates, flour != "C" | x >= 0)
  d = gen_design(candidates, ~ x * flour, trials = 18, splitplotdesign = whole, blocksizes = 3,
                 optimality = "I", repeats = 3, contrasts = contr.treatment,
                 high_resolution_candidate_set = grid)
  grid$flour = factor(grid$flour, levels = levels(whole$flour))
  G = model.matrix(attr(d, "generating_model"), grid, contrasts.arg = list(flour = contr.treatment))
  X = attr(d, "model_matrix")
  G = G[, colnames(X), drop = FALSE]
  expect_equal(attr(d, "moments.matrix"), crossprod(G)/nrow(G))
  info = crossprod(X, solve(attr(d, "variance.matrix"), X))
  expect_equal(attr(d, "I"), mean(rowSums((G %*% solve(info)) * G)))
})

test_that("convex-hull moments use the search contrasts even after a cached search", {
  candidates = expand.grid(x = -1:1, flour = factor(LETTERS[1:3]))
  candidates = subset(candidates, flour != "A" | x <= 0)
  # Each flour uses three integration points on its interval, with total
  # mass proportional to interval length (1 for A, 2 each for B and C).
  grid = candidates[rep(1, 9), ]
  grid$flour = factor(rep(LETTERS[1:3], each = 3))
  grid$x = c(-1, -0.5, 0, -1, 0, 1, -1, 0, 1)
  weights = rep(c(1, 2, 2)/15, each = 3)
  for (coding in list(contr.simplex, contr.treatment, contr.sum, contr.treatment)) {
    expect_warning({
      d = gen_design(candidates, ~ flour * x, 14, optimality = "I", repeats = 2,
                     contrasts = coding, moment_sample_density = 3)
    }, "convex hull")
    G = model.matrix(attr(d, "generating_model"), grid, contrasts.arg = list(flour = coding))
    expect_equal(attr(d, "moments.matrix"), crossprod(G * sqrt(weights)))
  }
})

test_that("categorical-only constraints integrate the admissible combinations", {
  grid = subset(expand.grid(a = factor(LETTERS[1:3]), b = factor(letters[1:2])),
                a != "C" | b != "b")
  fit = gen_design(grid, ~ a + b, 11, optimality = "I", repeats = 2, contrasts = contr.treatment)
  G = model.matrix(~ a + b, grid, contrasts.arg = list(a = contr.treatment, b = contr.treatment))
  expect_equal(attr(fit, "moments.matrix"), crossprod(G)/nrow(G))
})
