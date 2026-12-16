testthat::test_that("F-002 excludes ineligible vocabulary", {
  docs <- list(
    rep(c("alpha", "beta"), 10),
    rep(c("alpha", "beta"), 10),
    rep("gamma", 10),
    rep("gamma", 10)
  )

  result <- cluster_top_words(
    docs, c(1, 1, 2, 2), character(0)
  )

  testthat::expect_setequal(
    result[[1]], c("alpha", "beta")
  )
})

testthat::test_that("F-002 handles no eligible vocabulary", {
  docs <- list(
    "alpha", "beta", "gamma", "delta"
  )

  result <- cluster_top_words(
    docs, c(1, 1, 2, 2), character(0)
  )

  testthat::expect_length(result[[1]], 0)
  testthat::expect_length(result[[2]], 0)
})
