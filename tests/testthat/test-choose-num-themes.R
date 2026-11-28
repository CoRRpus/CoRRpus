source_r("utils.R")
source_r("defaults.R")
source_r("document_clusters.R")
source_r("partition_metrics.R")
source_r("cluster_stability.R")
source_r("cluster_coherence.R")
source_r("choose_num_themes.R")

blobs <- function(sizes, seed = 3, dim = 6, sd = 0.05){
  set.seed(seed)
  centres <- diag(dim)[seq_along(sizes), , drop = FALSE]
  d <- do.call(rbind, Map(function(m, c) matrix(rnorm(m * dim, rep(c, each = m), sd), m), sizes, split(centres, row(centres))))
  d <- unit_rows(d)
  rownames(d) <- sprintf("f%02d", seq_len(nrow(d)))
  d
}

test_that("well-separated groups give their own number of themes", {
  d <- blobs(c(8, 8, 8))
  r <- choose_num_themes(d, k_min = 2, k_max = 6, base_seed = 5, n_seeds = 2, n_resamples = 6)
  expect_equal(r$chosen, 3)
  expect_equal(r$tier, "silhouette")
  expect_equal(sum(r$scores$chosen), 1)
  expect_equal(r$scores$k, 2:6)
})

test_that("a k that loses a theme to the minimum-size fold is not eligible", {
  # Two blobs and one far outlier: with min_docs = 2 the outlier is folded, so k = 3 gives 2 themes.
  d <- rbind(blobs(c(8, 8)), outlier = c(0, 0, 0, 0, 0, 1))
  r <- choose_num_themes(d, k_min = 2, k_max = 3, min_docs = 2, base_seed = 5, n_seeds = 2, n_resamples = 6)
  expect_false(r$scores$eligible[r$scores$k == 3])
  expect_equal(r$scores$produced[r$scores$k == 3], 2)
  expect_equal(r$chosen, 2)
})

test_that("a tie in silhouette goes to the smaller k, and the margin widens the tie", {
  d <- blobs(c(8, 8, 8))
  base <- choose_num_themes(d, k_min = 2, k_max = 4, base_seed = 5, n_seeds = 2, n_resamples = 6)
  wide <- choose_num_themes(d, k_min = 2, k_max = 4, sil_margin = 10, base_seed = 5, n_seeds = 2, n_resamples = 6)
  expect_equal(base$chosen, 3)
  expect_equal(wide$chosen, min(base$scores$k[base$scores$resample_ari >= 0.6 & base$scores$eligible]))
})

test_that("with no k above the ARI floor the most stable eligible k wins", {
  d <- blobs(c(8, 8, 8))
  r <- choose_num_themes(d, k_min = 2, k_max = 4, ari_floor = 2, base_seed = 5, n_seeds = 2, n_resamples = 6)
  expect_equal(r$tier, "most_stable")
  e <- r$scores[r$scores$eligible, ]
  expect_equal(r$chosen, e$k[which.max(e$resample_ari)])
})

test_that("too few PDFs, or no eligible k, return the default as selection_failed", {
  d <- blobs(c(2, 2))
  r <- choose_num_themes(d, k_min = 3, k_max = 8, default = 5, min_docs = 2)
  expect_equal(r$chosen, 5)
  expect_equal(r$tier, "selection_failed")
  expect_equal(r$scores$k, 5)
  expect_true(r$scores$chosen)
  expect_match(r$scores$reason, "too few PDFs")

  # Every k loses a theme to the fold: the default's row is marked, not added
  odd <- rbind(blobs(c(8, 8)), o1 = c(0, 0, 0, 0, 0, 1), o2 = c(0, 0, 0, 0, 1, 0))
  r2 <- choose_num_themes(odd, k_min = 3, k_max = 3, default = 3, min_docs = 3, base_seed = 5, n_seeds = 2, n_resamples = 4)
  expect_equal(r2$tier, "selection_failed")
  expect_equal(nrow(r2$scores), 1)
  expect_true(r2$scores$chosen)
})

test_that("the choice is deterministic and leaves the caller's random stream alone", {
  d <- blobs(c(8, 8, 8))
  set.seed(11); before <- runif(1)
  set.seed(11)
  a <- choose_num_themes(d, k_min = 2, k_max = 5, base_seed = 5, n_seeds = 2, n_resamples = 4)
  after <- runif(1)
  b <- choose_num_themes(d, k_min = 2, k_max = 5, base_seed = 5, n_seeds = 2, n_resamples = 4)
  expect_equal(a, b)
  expect_equal(after, before)
})

test_that("the coherence rule scores every k and leaves the pick alone when it cannot bind", {
  d <- blobs(c(8, 8, 8))
  cl3 <- rep(1:3, each = 8)
  # Each blob has its own vocabulary of words that co-occur; a 4th cluster would split one of them.
  words <- list(c("alpha", "beta", "gamma", "delta", "kappa"), c("river", "stone", "cloud", "forest", "field"),
                c("copper", "silver", "carbon", "nickel", "iron"))
  toks <- lapply(seq_len(24), function(i){
    w <- words[[cl3[i]]]
    rep(c(w, paste0("filler", seq_len(95))), 6)
  })
  off <- choose_num_themes(d, k_min = 2, k_max = 5, base_seed = 5, n_seeds = 2, n_resamples = 6)
  on <- choose_num_themes(d, k_min = 2, k_max = 5, base_seed = 5, n_seeds = 2, n_resamples = 6,
                          doc_tokens = toks, min_coherence = -1, stop_words = "the")
  expect_equal(on$chosen, off$chosen)
  expect_true(all(is.na(off$scores$min_coherence)))
  expect_true(all(!is.na(on$scores$min_coherence)))
  # An impossible floor: no stable k can be confirmed, so the default stands.
  high <- choose_num_themes(d, k_min = 2, k_max = 5, default = 4, base_seed = 5, n_seeds = 2, n_resamples = 6,
                            doc_tokens = toks, min_coherence = 2, stop_words = "the")
  expect_equal(high$chosen, 4)
  expect_equal(high$tier, "no_coherent_k")
  expect_equal(sum(high$scores$chosen), 1)
  expect_error(choose_num_themes(d, k_min = 2, k_max = 5, doc_tokens = toks, min_coherence = -1), "stop_words")
  # Stop words stay out of the coherence vocabulary.
  tops <- cluster_top_words(toks, cl3, stop_words = c("alpha", "river", "copper"))
  expect_false(any(unlist(tops) %in% c("alpha", "river", "copper")))
})

test_that("the shipped defaults choose the number of themes with the coherence floor on", {
  cfg <- pipeline_defaults()$step_01_scout
  expect_identical(cfg$scout_num_themes, "auto")
  expect_equal(cfg$scout_num_themes_min_coherence, 0.05)
  expect_equal(cfg$scout_num_themes_ari_floor, 0.6)
})
