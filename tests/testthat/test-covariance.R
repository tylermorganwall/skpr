test_that("singleton and noncontiguous plots contribute only to their own runs", {
  blocks = cbind(
    whole = c("1", "1", "2", "1", "2", "2"),
    sub = c("1", "2", "3", "1", "4", "4"),
    run = as.character(1:6)
  )
  groups = lapply(seq_len(ncol(blocks)), function(i) table(blocks[, i]))
  V = calculate_v_from_blocks(6L, groups, blocks, c(2, 3, 1))

  expected = rbind(
    c(6, 2, 0, 5, 0, 0),
    c(2, 6, 0, 2, 0, 0),
    c(0, 0, 6, 0, 2, 2),
    c(5, 2, 0, 6, 0, 0),
    c(0, 0, 2, 0, 6, 5),
    c(0, 0, 2, 0, 5, 6)
  )
  expect_equal(V, expected)
  expect_equal(crossprod(chol(V)), expected, tolerance = 1e-12)
})
