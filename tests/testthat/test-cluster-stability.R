source_r("utils.R")
source_r("document_clusters.R")
source_r("partition_metrics.R")
source_r("cluster_stability.R")

two_blobs <- function(){
  set.seed(3)
  d <- rbind(matrix(rnorm(40, 5, 0.1), 10), matrix(rnorm(40, -5, 0.1), 10))
  rownames(d) <- sprintf("f%02d", 1:20)
  d
}

test_that("well-separated clusters are fully stable", {
  d <- two_blobs()
  cl <- cluster_documents(d, 2)$cluster
  s <- cluster_stability(d, cl, k = 2, base_seed = 5, n_seeds = 4, n_resamples = 6)
  expect_equal(s$summary$mean_ari, c(1, 1))
  expect_true(all(s$documents$cohesion == 1))
  expect_equal(nrow(s$documents), 20)
})

test_that("stability leaves the caller's random stream alone and is repeatable", {
  d <- two_blobs()
  cl <- cluster_documents(d, 2)$cluster
  set.seed(11); before <- runif(1)
  set.seed(11)
  a <- cluster_stability(d, cl, k = 2, base_seed = 5, n_seeds = 2, n_resamples = 3)
  expect_equal(runif(1), before)
  b <- cluster_stability(d, cl, k = 2, base_seed = 5, n_seeds = 2, n_resamples = 3)
  expect_identical(a, b)
})

test_that("coarsen_to_final gives each cluster its majority final theme", {
  expect_equal(coarsen_to_final(c(1, 1, 2, 2, 3), c("a", "a", "b", "a", "b")), c("a", "a", "b", "b", "b"))
  expect_equal(coarsen_to_final(c(1, 2, 1), c(7L, 8L, 7L)), c(7L, 8L, 7L))
})

test_that("stability of a merged grouping is measured on the final themes", {
  set.seed(8)
  d <- rbind(matrix(rnorm(40, 5, 0.1), 10), matrix(rnorm(40, 0, 0.1), 10), matrix(rnorm(40, -5, 0.1), 10))
  rownames(d) <- sprintf("f%02d", 1:30)
  # Clusters 1 and 2 are one final theme; cluster 3 is the other.
  final <- stats::setNames(rep(c(1L, 1L, 2L), each = 10), rownames(d))
  s <- cluster_stability(d, NULL, k = 3, base_seed = 5, n_seeds = 4, n_resamples = 6, final = final)
  expect_equal(s$summary$mean_ari, c(1, 1))
  expect_setequal(s$documents$cluster, 1:2)
  expect_true(all(s$documents$cohesion == 1))
})
