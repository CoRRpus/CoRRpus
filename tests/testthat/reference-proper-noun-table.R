# Frozen copy of proper_noun_table() as it was before it was vectorised: one split,
# one table() and one data.frame per distinct word. test-term-filters.R sources it into its own
# environment and compares the vectorised function with it. Do not edit: its point is to stay
# the original. It uses the PROPER_NOUN_* constants of the package.

proper_noun_table <- function(tokens){
  n <- nrow(tokens)
  empty <- data.frame(word = character(0), n_mid = integer(0), n_docs = integer(0),
                      share_cap = numeric(0), top_doc_share = numeric(0),
                      title_share = numeric(0), neighbour_share = numeric(0), is_name = logical(0))
  if(n == 0){ return(empty) }
  prev_word <- c(NA_character_, tokens$word[-n])
  prev_cap <- c(FALSE, tokens$capitalised[-n]) & !tokens$sentence_start
  next_cap <- c(tokens$capitalised[-1] & !tokens$sentence_start[-1], FALSE)
  tokens$after_title <- !is.na(prev_word) & prev_word %in% PROPER_NOUN_TITLES & !tokens$sentence_start
  tokens$neighbour <- prev_cap | next_cap
  mid <- tokens[!tokens$sentence_start, , drop = FALSE]
  if(nrow(mid) == 0){ return(empty) }
  by_word <- split(mid, mid$word)
  tab <- do.call(rbind, lapply(names(by_word), function(w){
    d <- by_word[[w]]
    per_doc <- table(d$file_name)
    data.frame(word = w, n_mid = nrow(d), n_docs = length(per_doc),
               share_cap = mean(d$capitalised), top_doc_share = max(per_doc) / nrow(d),
               title_share = mean(d$after_title), neighbour_share = mean(d$neighbour),
               stringsAsFactors = FALSE)
  }))
  tab <- tab[tab$n_mid >= PROPER_NOUN_MIN_MID & tab$share_cap >= PROPER_NOUN_MIN_SHARE_CAP, , drop = FALSE]
  tab$is_name <- tab$n_docs <= PROPER_NOUN_MAX_DOCS | tab$top_doc_share >= PROPER_NOUN_MAX_TOP_DOC_SHARE |
    tab$title_share >= PROPER_NOUN_MIN_TITLE_SHARE | tab$neighbour_share >= PROPER_NOUN_MIN_NEIGHBOUR_SHARE
  rownames(tab) <- NULL
  tab
}
