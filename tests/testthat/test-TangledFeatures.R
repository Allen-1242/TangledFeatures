test_that("correlated columns share a group and the target is never selected", {
  set.seed(42)
  n <- 200
  x1 <- rnorm(n)
  x2 <- x1 + rnorm(n, sd = 0.05) # Nearly a copy of x1
  x3 <- rnorm(n)
  df <- data.frame(x1, x2, x3, target = 2 * x1 + x3 + rnorm(n, sd = 0.1))

  result <- suppressMessages(TangledFeatures(df, Y_var = "target"))

  same_group <- vapply(result$Variable_groups,
                       function(group) all(c("x1", "x2") %in% group), logical(1))
  expect_true(any(same_group))

  expect_gt(length(result$Final_Variables), 0)
  expect_false("target" %in% result$Final_Variables)
})
