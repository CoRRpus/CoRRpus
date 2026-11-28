source_r("utils.R")
source_r("document_clusters.R")

test_that("document embeddings are unit-length means per file", {
  emb <- rbind(c(2, 0), c(0, 2), c(0, 3))
  d <- document_embeddings(emb, c("b", "a", "a"))
  expect_equal(rownames(d), c("a", "b"))
  expect_equal(d["a", ], c(0, 1))
  expect_equal(d["b", ], c(1, 0))
})

test_that("documents cluster as units and are deterministic for a seed", {
  set.seed(1)
  d <- rbind(matrix(rnorm(20, 5, 0.1), 5), matrix(rnorm(20, -5, 0.1), 5))
  rownames(d) <- paste0("f", 1:10)
  set.seed(7); a <- cluster_documents(d, 2)
  set.seed(7); b <- cluster_documents(d, 2)
  expect_identical(a$cluster, b$cluster)
  expect_equal(length(unique(a$cluster[1:5])), 1)
  expect_false(a$cluster[1] == a$cluster[6])
  expect_equal(cluster_documents(d[1:3, ], 5)$cluster, c(f1 = 1L, f2 = 2L, f3 = 3L))
})

test_that("nearest_centre picks the most similar centre", {
  centres <- rbind(c(1, 0), c(0, 1))
  expect_equal(nearest_centre(rbind(c(3, 1), c(1, 4)), centres), c(1, 2))
})

test_that("a one-PDF cluster is folded into its nearest neighbour", {
  d <- rbind(a1 = c(1, 0.05), a2 = c(1, -0.05), a3 = c(1, 0), b1 = c(0, 1), b2 = c(0.05, 1), c1 = c(0.8, 0.6))
  d <- d / sqrt(rowSums(d^2))
  r <- fold_small_clusters(d, c(1, 1, 1, 2, 2, 3), min_docs = 2)
  expect_equal(length(unique(r$cluster)), 2)
  expect_equal(unname(r$cluster["c1"]), unname(r$cluster["a1"]))
  expect_equal(r$folded$file, "c1")
  expect_equal(nrow(r$centers), 2)
  expect_equal(nrow(fold_small_clusters(d, c(1, 1, 1, 2, 2, 2), 2)$folded), 0)
})
