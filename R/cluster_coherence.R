# Topic coherence of document clusters, used by choose_num_themes() to reject a k that has a
# theme with no coherent vocabulary.
#
# doc_tokens: a list of lower-case word vectors, one per PDF (document_tokens()). For each
# cluster the top words are the COHERENCE_TOP_WORDS highest-scoring words by smoothed log-odds (z-scored)
# against the other clusters: words of at least 3 letters outside the shared stop-word list
# (stopwords/stopwords.txt plus the course's extra words, passed as stop_words), with at
# least 5 occurrences overall and in at least 2 of the cluster's PDFs (1 for a one-PDF
# cluster); counts are capped at 20 per PDF so one long document cannot supply the vocabulary.
# The coherence of a cluster is the mean NPMI over pairs of its top words, with co-occurrence
# counted in consecutive windows of COHERENCE_WINDOW_WORDS words. NPMI is -1 for a pair that never co-occurs
# and 1 for a pair that occurs together in every window.

document_tokens <- function(texts){
  lapply(texts, function(x){
    tk <- strsplit(tolower(paste(x, collapse = " ")), "[^\\p{L}]+", perl = TRUE)[[1]]
    tk[nzchar(tk)]
  })
}

# FIXED CONVENTIONS for the coherence score.
COHERENCE_TOP_WORDS <- 10L        # top words per cluster that are scored
COHERENCE_LOG_ODDS_PRIOR <- 500   # prior size of the log-odds ranking
COHERENCE_WORD_MIN_CHARS <- 3L    # shorter words are ignored
COHERENCE_DOC_COUNT_CAP <- 20     # per-document count cap of a word
COHERENCE_WORD_MIN_TOTAL <- 5     # a top word occurs at least this often overall
COHERENCE_WORD_MIN_DOCS <- 2L     # and in at least this many documents of the cluster
COHERENCE_WINDOW_WORDS <- 100L    # words per co-occurrence window

cluster_top_words <- function(doc_tokens, cluster, stop_words){
  counts <- lapply(doc_tokens, function(tk){
    tk <- tk[nchar(tk) >= COHERENCE_WORD_MIN_CHARS & !tk %in% stop_words]
    tab <- table(tk)
    stats::setNames(pmin(as.numeric(tab), COHERENCE_DOC_COUNT_CAP), names(tab))
  })
  vocab <- unique(unlist(lapply(counts, names)))
  m <- Matrix::sparseMatrix(i = rep(seq_along(counts), lengths(counts)), j = match(unlist(lapply(counts, names)), vocab),
                            x = unlist(counts), dims = c(length(counts), length(vocab)), dimnames = list(NULL, vocab))
  total <- Matrix::colSums(m)
  lapply(split(seq_along(cluster), cluster), function(ix){
    in_c <- Matrix::colSums(m[ix, , drop = FALSE])
    docs_c <- Matrix::colSums(m[ix, , drop = FALSE] > 0)
    out_c <- total - in_c
    p <- COHERENCE_LOG_ODDS_PRIOR * total / sum(total)
    log_odds <- log((in_c + p) / (sum(in_c) + COHERENCE_LOG_ODDS_PRIOR - in_c - p)) - log((out_c + p) / (sum(out_c) + COHERENCE_LOG_ODDS_PRIOR - out_c - p))
    z <- log_odds / sqrt(1 / (in_c + p) + 1 / (out_c + p))
    z[!(total >= COHERENCE_WORD_MIN_TOTAL & docs_c >= min(COHERENCE_WORD_MIN_DOCS, length(ix)) & in_c > 0)] <- -Inf
    eligible <- which(is.finite(z))
ranked <- eligible[order(-z[eligible])]
head(vocab[ranked], COHERENCE_TOP_WORDS)
  })
}

# Presence of each vocabulary word in each window of every document (windows do not cross documents).
window_presence <- function(doc_tokens, vocab){
  pieces <- list(); n_windows <- 0L
  for(tk in doc_tokens){
    if(!length(tk)) next
    w <- (seq_along(tk) - 1L) %/% COHERENCE_WINDOW_WORDS + 1L
    keep <- tk %in% vocab
    pieces[[length(pieces) + 1]] <- unique(data.frame(w = n_windows + w[keep], term = tk[keep]))
    n_windows <- n_windows + max(w)
  }
  pres <- do.call(rbind, pieces)
  Matrix::sparseMatrix(i = pres$w, j = match(pres$term, vocab), x = 1, dims = c(n_windows, length(vocab)),
                       dimnames = list(NULL, vocab))
}

# Coherence of several partitions at once (one shared window scan). `clusters` is a list of
# cluster vectors; returns a list of named numeric vectors (coherence per cluster, NA when a
# cluster has fewer than two usable top words).
partition_coherence <- function(doc_tokens, clusters, stop_words){
  tops <- lapply(clusters, function(cl) cluster_top_words(doc_tokens, cl, stop_words))
  vocab <- unique(unlist(tops))
  if(!length(vocab)) return(lapply(tops, function(t) stats::setNames(rep(NA_real_, length(t)), names(t))))
  m <- window_presence(doc_tokens, vocab)
  co <- as.matrix(Matrix::crossprod(m)) / nrow(m)
  p1 <- diag(co)
  npmi <- function(words){
    words <- words[words %in% names(p1)]
    if(length(words) < 2) return(NA_real_)
    mean(apply(utils::combn(words, 2), 2, function(pr){
      pij <- co[pr[1], pr[2]]
      if(pij == 0) return(-1)
      if(pij >= 1) return(1)
      log(pij / (p1[pr[1]] * p1[pr[2]])) / -log(pij)
    }))
  }
  lapply(tops, function(t) vapply(t, npmi, numeric(1)))
}
