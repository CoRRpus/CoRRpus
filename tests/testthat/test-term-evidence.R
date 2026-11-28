term_env <- function(){
  env <- new.env(parent = globalenv())
  for(f in c("utils.R", "term_filters.R", "name_roots.R", "phrase_coverage.R", "boilerplate.R", "scout_params.R", "scout_text.R", "scout_naming.R"))
    sys_source_r(f, env)
  env$encoded <- character(0)
  # Stand-in embedder: the same text always gives the same vector; records what it was asked to embed.
  env$scout_encode_texts <- function(texts, ...){
    env$encoded <- c(env$encoded, texts)
    t(vapply(texts, function(s){ v <- c(sum(utf8ToInt(s)) %% 7, nchar(s) %% 5, 1); v / sqrt(sum(v^2)) }, numeric(3)))
  }
  env
}

test_that("cached term evidence equals the uncached result and embeds each term once", {
  env <- term_env()
  set.seed(7261)
  chunk_embeddings <- matrix(stats::rnorm(24 * 3), 24, 3)
  file_names <- rep(c("b", "a", "c", "d"), each = 6)
  params <- list(scout_phrase_semantic_top_chunks = 2L)
  first <- c("glacial debris", "turbine wake", "river delta")
  second <- c("turbine wake", "wind shear", "glacial debris", "tidal flat")

  plain <- lapply(list(first, second), function(x) env$term_evidence(x, chunk_embeddings, file_names, params, model = NULL))
  env$encoded <- character(0)
  params$term_evidence_cache <- env$scout_term_evidence_cache()
  cached <- lapply(list(first, second), function(x) env$term_evidence(x, chunk_embeddings, file_names, params, model = NULL))

  for(i in 1:2){
    expect_identical(cached[[i]]$emb, plain[[i]]$emb)
    expect_identical(cached[[i]]$scores, plain[[i]]$scores)
  }
  expect_identical(env$encoded, c(first, "wind shear", "tidal flat"))
})

test_that("a different set of PDFs bypasses the cached scores", {
  env <- term_env()
  set.seed(1483)
  chunk_embeddings <- matrix(stats::rnorm(12 * 3), 12, 3)
  params <- list(scout_phrase_semantic_top_chunks = 1L, term_evidence_cache = env$scout_term_evidence_cache())
  x <- c("glacial debris", "turbine wake")
  env$term_evidence(x, chunk_embeddings, rep(c("a", "b"), each = 6), params, model = NULL)
  other <- env$term_evidence(x, chunk_embeddings, rep(c("a", "b", "c"), each = 4), params, model = NULL)
  expect_equal(rownames(other$scores), c("a", "b", "c"))
})
