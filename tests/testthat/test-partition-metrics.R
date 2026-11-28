source_r("partition_metrics.R")

test_that("adjusted_rand is 1 for the same partition under relabelling and about 0 for unrelated ones", {
  expect_equal(adjusted_rand(c(1, 1, 2, 2, 3, 3), c(3, 3, 1, 1, 2, 2)), 1)
  expect_lt(abs(adjusted_rand(rep(1:2, 10), rep(1:2, each = 10))), 0.1)
  expect_equal(adjusted_rand(1, 1), 1)
})

test_that("unit_rows gives unit length and leaves zero rows alone", {
  u <- unit_rows(rbind(c(3, 4), c(0, 0)))
  expect_equal(u[1, ], c(0.6, 0.8))
  expect_equal(u[2, ], c(0, 0))
})

test_that("cosine_silhouette is high for separated groups, NA for one group and 0 for singletons", {
  emb <- unit_rows(rbind(c(1, 0.05), c(1, -0.05), c(0.05, 1), c(-0.05, 1)))
  expect_gt(cosine_silhouette(emb, c(1, 1, 2, 2)), 0.9)
  expect_lt(cosine_silhouette(emb, c(1, 2, 1, 2)), 0)
  expect_true(is.na(cosine_silhouette(emb, rep(1, 4))))
  expect_equal(cosine_silhouette(emb, 1:4), 0)
})
