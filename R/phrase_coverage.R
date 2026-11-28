# Semantic phrase coverage and author-keyword candidates.
#
# A phrase can name a theme only if the theme's PDFs use it. A literal string match
# misses paraphrase ("talking to troops" for "communication"), so coverage is also
# measured in embedding space: a PDF's score for a phrase is the mean of its top-k
# chunk similarities to the phrase (the same score the premise probes use), and a PDF
# covers the phrase when its score beats a high quantile of the scores of the PDFs
# outside the group. A phrase used everywhere therefore covers about 1 - quantile of
# every group, and a phrase that belongs to one group covers most of it and little of
# the others.

# Mean of each PDF's top_k chunk similarities to each phrase.
# chunk_embeddings: one row per chunk; phrase_embeddings: one row per phrase;
# file_names: file of each chunk. Returns a matrix, one row per file (sorted), one
# column per phrase.
# Phrases are taken in blocks of `block_size`, so only chunks x block_size similarities are held
# (the full chunks x phrases matrix is 5.4 GB at 30000 chunks x 22500 phrases). Within a block each
# file's top_k similarities per phrase are taken in descending order with top_k passes of
# max.col() (a comparison, so the values are exact; a tie removes one copy); the mean is taken per
# phrase with mean(), as before. The similarities come from
# cosine_similarity_matrix(), but BLAS may round a product differently for a different number of
# columns, so a score can differ from the unblocked one in the last digit (about 1e-16).
phrase_doc_scores <- function(chunk_embeddings, phrase_embeddings, file_names, top_k = 3, block_size = 1000L){
  files <- sort(unique(file_names))
  rows <- lapply(files, function(f) which(file_names == f))
  n_phrases <- if(is.matrix(phrase_embeddings)) nrow(phrase_embeddings) else 1L
  out <- matrix(0, nrow = length(files), ncol = n_phrases, dimnames = list(files, NULL))
  for(start in if(n_phrases > 0) seq(1L, n_phrases, by = block_size)){
    cols <- start:min(start + block_size - 1L, n_phrases)
    y <- if(is.matrix(phrase_embeddings)) phrase_embeddings[cols, , drop = FALSE] else phrase_embeddings
    sim <- cosine_similarity_matrix(chunk_embeddings, y)
    for(i in seq_along(files)){
      # One phrase per row; each pass takes every phrase's largest remaining chunk similarity.
      s <- t(sim[rows[[i]], , drop = FALSE])
      k <- min(top_k, ncol(s))
      pos <- seq_len(nrow(s))
      top <- matrix(0, nrow(s), k)
      for(j in seq_len(k)){
        at <- cbind(pos, max.col(s, ties.method = "first"))
        top[, j] <- s[at]
        if(j < k){ s[at] <- -Inf }
      }
      out[i, cols] <- apply(top, 1, mean)
    }
    rm(sim)
  }
  if(n_phrases > 1 && !is.null(rownames(phrase_embeddings))){ colnames(out) <- rownames(phrase_embeddings) }
  out
}

# Share of each group's PDFs that cover each phrase.
# doc_scores: matrix from phrase_doc_scores; group: group of each row (same order).
# A PDF in group g covers a phrase when its score is above the `quantile` of the scores
# of the PDFs outside g (the single group case has no outsiders and every PDF covers).
# Returns a matrix, one row per group (sorted), one column per phrase.
semantic_coverage <- function(doc_scores, group, quantile = 0.75){
  groups <- sort(unique(group))
  out <- t(vapply(groups, function(g){
    inside <- group == g
    if(all(inside)){ return(rep(1, ncol(doc_scores))) }
    vapply(seq_len(ncol(doc_scores)), function(j){
      thr <- stats::quantile(doc_scores[!inside, j], quantile, names = FALSE)
      mean(doc_scores[inside, j] > thr)
    }, numeric(1))
  }, numeric(ncol(doc_scores))))
  if(ncol(doc_scores) == 1){ out <- matrix(out, ncol = 1) }
  rownames(out) <- as.character(groups)
  colnames(out) <- colnames(doc_scores)
  out
}
