source_r("utils.R")
source_r("phrase_coverage.R")

test_that("doc scores are the mean of the top-k chunk similarities", {
  chunks <- rbind(c(1, 0), c(0, 1), c(1, 1))
  d <- phrase_doc_scores(chunks, rbind(c(1, 0)), c("b", "a", "a"), top_k = 1)
  expect_equal(rownames(d), c("a", "b"))
  expect_equal(unname(d[, 1]), c(sqrt(0.5), 1))
})

test_that("coverage separates a phrase that belongs to one group from one used everywhere", {
  scores <- cbind(own = c(.9, .8, .85, .1, .2, .15), everywhere = c(.5, .5, .5, .5, .5, .5))
  rownames(scores) <- letters[1:6]
  g <- c(1, 1, 1, 2, 2, 2)
  cov <- semantic_coverage(scores, g, quantile = 0.75)
  expect_equal(unname(cov["1", "own"]), 1)
  expect_equal(unname(cov["2", "own"]), 0)
  expect_equal(unname(cov[, "everywhere"]), c(0, 0))
  expect_equal(unname(semantic_coverage(scores, rep(1, 6))[1, ]), c(1, 1))
})

# The unblocked implementation this one replaced, kept as the reference.
phrase_doc_scores_reference <- function(chunk_embeddings, phrase_embeddings, file_names, top_k = 3){
  sim <- cosine_similarity_matrix(chunk_embeddings, phrase_embeddings)
  files <- sort(unique(file_names))
  out <- t(vapply(files, function(f){
    s <- sim[file_names == f, , drop = FALSE]
    k <- min(top_k, nrow(s))
    apply(s, 2, function(v) mean(sort(v, decreasing = TRUE)[seq_len(k)]))
  }, numeric(ncol(sim))))
  if(ncol(sim) == 1){ out <- matrix(out, ncol = 1) }
  rownames(out) <- files
  out
}

test_that("blocked doc scores match the unblocked reference on random data", {
  set.seed(6502)
  # Uneven files, including files with fewer chunks than top_k.
  counts <- c(1L, 2L, 3L, 4L, 9L, 17L, 30L)
  files <- rep(sprintf("f%02d.pdf", c(5, 2, 7, 1, 3, 6, 4)), counts)
  chunks <- matrix(rnorm(sum(counts) * 12), ncol = 12)
  phrases <- matrix(rnorm(23 * 12), ncol = 12, dimnames = list(sprintf("phrase %02d", 1:23), NULL))
  for(k in c(1, 3, 5)){
    ref <- phrase_doc_scores_reference(chunks, phrases, files, top_k = k)
    for(block in c(1L, 4L, 10L, 23L, 1000L)){
      got <- phrase_doc_scores(chunks, phrases, files, top_k = k, block_size = block)
      expect_equal(got, ref, tolerance = 1e-12)
      expect_identical(dimnames(got), dimnames(ref))
    }
  }
})

# The running-maxima implementation (pmax/pmin over each file's rows) that the max.col version replaced.
phrase_doc_scores_running_max <- function(chunk_embeddings, phrase_embeddings, file_names, top_k = 3, block_size = 1000L){
  files <- sort(unique(file_names))
  rows <- lapply(files, function(f) which(file_names == f))
  n_phrases <- if(is.matrix(phrase_embeddings)) nrow(phrase_embeddings) else 1L
  out <- matrix(0, nrow = length(files), ncol = n_phrases, dimnames = list(files, NULL))
  for(start in seq(1L, n_phrases, by = block_size)){
    cols <- start:min(start + block_size - 1L, n_phrases)
    y <- if(is.matrix(phrase_embeddings)) phrase_embeddings[cols, , drop = FALSE] else phrase_embeddings
    sim <- cosine_similarity_matrix(chunk_embeddings, y)
    for(i in seq_along(files)){
      idx <- rows[[i]]
      k <- min(top_k, length(idx))
      top <- rep(list(rep(-Inf, length(cols))), k)
      for(r in idx){
        carry <- sim[r, ]
        for(j in seq_len(k)){
          hi <- pmax(top[[j]], carry)
          carry <- pmin(top[[j]], carry)
          top[[j]] <- hi
        }
      }
      out[i, cols] <- apply(do.call(cbind, top), 1, mean)
    }
  }
  if(n_phrases > 1 && !is.null(rownames(phrase_embeddings))){ colnames(out) <- rownames(phrase_embeddings) }
  out
}

test_that("doc scores are identical to the running-maximum version, including ties and short files", {
  set.seed(3071)
  counts <- c(1L, 2L, 3L, 4L, 9L, 17L, 30L)
  files <- rep(sprintf("f%02d.pdf", c(5, 2, 7, 1, 3, 6, 4)), counts)
  chunks <- matrix(rnorm(sum(counts) * 12), ncol = 12)
  # Repeated chunk rows give tied similarities within a file.
  chunks[c(11, 12, 13), ] <- chunks[rep(10, 3), ]
  phrases <- matrix(rnorm(37 * 12), ncol = 12, dimnames = list(sprintf("phrase %02d", 1:37), NULL))
  phrases[5, ] <- 0
  for(k in c(1, 3, 5)){
    for(block in c(1L, 8L, 37L, 1000L)){
      expect_identical(phrase_doc_scores(chunks, phrases, files, top_k = k, block_size = block),
        phrase_doc_scores_running_max(chunks, phrases, files, top_k = k, block_size = block))
    }
  }
  vec <- rnorm(12)
  expect_identical(phrase_doc_scores(chunks, vec, files), phrase_doc_scores_running_max(chunks, vec, files))
})

test_that("blocked doc scores handle one phrase, a vector phrase and unnamed phrases", {
  set.seed(2819)
  files <- rep(c("b", "a"), c(2, 5))
  chunks <- matrix(rnorm(7 * 4), ncol = 4)
  one <- matrix(rnorm(4), nrow = 1, dimnames = list("only phrase", NULL))
  expect_equal(phrase_doc_scores(chunks, one, files), phrase_doc_scores_reference(chunks, one, files), tolerance = 1e-12)
  expect_identical(dimnames(phrase_doc_scores(chunks, one, files)), dimnames(phrase_doc_scores_reference(chunks, one, files)))
  vec <- rnorm(4)
  expect_equal(phrase_doc_scores(chunks, vec, files), phrase_doc_scores_reference(chunks, vec, files), tolerance = 1e-12)
  unnamed <- matrix(rnorm(6 * 4), ncol = 4)
  expect_equal(phrase_doc_scores(chunks, unnamed, files, block_size = 4L), phrase_doc_scores_reference(chunks, unnamed, files), tolerance = 1e-12)
  expect_null(colnames(phrase_doc_scores(chunks, unnamed, files)))
})
