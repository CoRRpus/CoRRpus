# Step 01: names each theme and picks its subthemes with one scorer.
#
# Candidates: every 1-to-4-word letters-only n-gram used in at least 2 PDFs of the cluster (and
# NAME_MIN_DOCS_SHARE of them), with at least one non-stop word, no filler word, no repeated word,
# no organisation pattern. Two lists, phrases (2+ words) and words, each ranked by the mean of four
# percentile ranks within the list:
#   centroid similarity (embedding vs the cluster centre), semantic coverage contrast (own minus the
#   best other cluster), own semantic coverage, literal coverage (share of the cluster's PDFs that
#   contain the text);
# times penalties: a stop word at an end (factor = how evenly the word is spread over the corpus's
# PDFs, so "of" is near 0 and a topical word such as "space" near 1; a function word such as "among" gets the fixed
# NAME_FUNCTION_EDGE_FACTOR), a personal pronoun anywhere (NAME_PRONOUN_FACTOR), names (the proper-noun table
# and its share of the phrase), -ed/-ly ends, and inner stop words (factor = 1 - their share of a
# phrase of 3+ words), and names written with capitals wherever they occur (a phrase whose pairs and words are capitalised at
# least NAME_CAP_DROP_SHARE of the time: factor = (1 - that share)^2). Phrases with a line-break hyphen fragment ("controver- sial") are dropped.
# The top NAME_TOP_FOR_GUARDS of each list then go through the cover-page guard (edge_filter in
# R/boilerplate.R). A candidate inside a longer one that scores at least NAME_SUBSUME_KEEP as high
# is dropped.
# Name: the best phrase when its pooled score is at least NAME_PHRASE_MARGIN times the best word's
# (the pooled score ranks the four parts over both lists together, so the lists are comparable);
# otherwise a phrase from fallback_phrase_name() (step 1 by its own evidence, step 2 by closeness to the theme,
# names kept out), and only when neither finds one, three words by MMR. Subthemes: MMR over phrases first, then words, none sharing a root
# with the name. Only candidates whose pooled score is at least NAME_ELIGIBLE_FLOOR of the
# cluster's best can name a theme or be a subtheme.
# Relative thresholds only: nothing here is an absolute score.
#
# Three stages, so a tool can cache the slow one: naming_candidates() (embeddings and coverage),
# score_name_candidates() (penalties and guards), pick_theme_names() (name and subthemes).
# name_themes() runs all three. Acronyms the corpus writes in capitals are restored in the displayed names (corpus_acronyms()).

.datatable.aware <- TRUE

name_pct <- function(x) rank(x, ties.method = "average") / length(x)

# How evenly each stop word is spread over the PDFs: percentile of the coefficient of variation of
# its per-PDF rate (low = function word, high = topical). Words too rare to judge get 0.5.
stop_word_spread <- function(chunks, stop_words){
  txt <- chunks %>%
    dplyr::group_by(file_name) %>%
    dplyr::summarise(text = paste(strip_web_and_transcriber(chunk_text), collapse = " "), .groups = "drop")
  toks <- stringr::str_extract_all(stringr::str_to_lower(txt$text), "\\p{L}[\\p{L}']*")
  totals <- lengths(toks)
  w <- sort(unique(stop_words))
  counts <- vapply(toks, function(t) as.numeric(table(factor(t, levels = w))), numeric(length(w)))
  rate <- sweep(counts, 2, totals, "/")
  cv <- apply(rate, 1, function(r) if(mean(r) > 0) stats::sd(r) / mean(r) else NA_real_)
  ok <- rowSums(counts) >= NAME_SPREAD_MIN_USES & !is.na(cv)
  out <- rep(0.5, length(w)); out[ok] <- name_pct(cv[ok])
  stats::setNames(out, w)
}

# Factor of a phrase's first or last word: NAME_FUNCTION_EDGE_FACTOR for a function word ("among", "of"), else the word's
# spread factor if it is a stop word (the run's stop list also holds content words, which `spread` rates), else 1.
end_word_factor <- function(wd, stop_words, spread){
  ifelse(wd %in% NAME_FUNCTION_WORDS, NAME_FUNCTION_EDGE_FACTOR, ifelse(wd %in% stop_words, spread[wd], 1))
}

# Factor for a phrase with a personal pronoun anywhere in it ("doctor he remarked"): NAME_PRONOUN_FACTOR, else 1.
# One-word phrases get 1. `w`: each phrase's words.
function_word_factor <- function(w){
  vapply(w, function(t) if(length(t) >= 2 && any(t %in% NAME_PRONOUNS)) NAME_PRONOUN_FACTOR else 1, numeric(1))
}

# Phrases that cannot name a theme in the fallback steps: a function word at an edge ("among the rocks") or a personal
# pronoun anywhere ("doctor he remarked"). The fallback scores are relative, so a penalty alone still lets such a phrase win
# a theme whose other candidates are all weak. `w`: each phrase's words.
function_word_phrase <- function(w){
  vapply(w, function(t) length(t) >= 2 && (t[1] %in% NAME_FUNCTION_WORDS || t[length(t)] %in% NAME_FUNCTION_WORDS || any(t %in% NAME_PRONOUNS)), logical(1))
}

# One row per (file, term) for all 1-to-4-word letters-only n-grams, with the file's cluster. With a
# `cache` (scout_naming_text_cache()) the rows are built once per run, from the text alone, and only
# the cluster column is filled in again: a file is in one cluster, so the rows do not depend on it.
name_ngram_table <- function(chunks, cache = NULL){
  if(is.null(cache)) return(name_ngram_rows(chunks))
  base <- naming_text_item(cache, "ngram_table", chunks, NULL,
                           function() name_ngram_rows(dplyr::mutate(chunks, cluster = 0L)))
  data.table::data.table(file_name = base$file_name,
                         cluster = chunks$cluster[match(base$file_name, chunks$file_name)],
                         term = base$term)
}

name_ngram_rows <- function(chunks){
  parts <- lapply(1:NAME_MAX_WORDS, function(k){
    x <- chunks %>% dplyr::transmute(file_name, cluster, text = strip_web_and_transcriber(chunk_text))
    x <- if(k == 1) tidytext::unnest_tokens(x, term, text, token = "words") else tidytext::unnest_tokens(x, term, text, token = "ngrams", n = k)
    x <- data.table::as.data.table(x)[!is.na(term)]
    x <- unique(x[, .(file_name, cluster, term)])
    x[grepl(sprintf("^\\p{L}[\\p{L}']+( \\p{L}[\\p{L}']+){%d}$", k - 1), term, perl = TRUE)]
  })
  data.table::rbindlist(parts)
}

# Words that occur (almost) only as one side of a line-break hyphen ("controver- sial") are fragments.
hyphen_fragment_words <- function(texts){
  alltxt <- paste(strip_web_and_transcriber(texts), collapse = " ")
  brk <- stringr::str_match_all(alltxt, "(\\p{L}+)-\\s+(\\p{L}+)")[[1]]
  at_break <- table(stringr::str_to_lower(c(brk[, 2], brk[, 3])))
  total <- table(stringr::str_to_lower(stringr::str_extract_all(alltxt, "\\p{L}+")[[1]]))
  names(at_break)[at_break >= 1 & at_break / as.numeric(total[names(at_break)]) >= NAME_FRAGMENT_SHARE]
}

#' New cache of the naming inputs that depend only on the text, for one run
#'
#' Set it as `params$naming_text_cache`; without it every naming pass computes them again. A trial
#' merge changes the clusters, not the text, so the stop-word spread, the (file, term) n-gram table,
#' the hyphen-fragment words and the capitalised-pair table are the same on every pass.
#'
#' @return An environment; entries are filled by `naming_text_item()`.
#' @keywords internal
#' @noRd
scout_naming_text_cache <- function(){
  new.env(hash = TRUE, parent = emptyenv())
}

# One text-only item from the cache, or `compute()` when there is no cache. An entry is reused only
# when the PDF names, chunk texts and `extra` (what else the value reads) are identical to those it
# was built from; otherwise it is built again.
naming_text_item <- function(cache, name, chunks, extra, compute){
  if(is.null(cache)) return(compute())
  key <- list(chunks$file_name, chunks$chunk_text, extra)
  hit <- cache[[name]]
  if(!is.null(hit) && identical(hit$key, key)) return(hit$value)
  value <- compute()
  cache[[name]] <- list(key = key, value = value)
  value
}

#' New cache of per-term evidence for one run
#'
#' Set it as `params$term_evidence_cache`; without it every call embeds and scores all its terms.
#' A trial merge changes two clusters, so most candidate terms repeat. The embedding of a term and
#' its score per PDF depend only on the term (and the run's chunks), not on the clustering.
#'
#' @return An environment holding `emb` and `scores` (one entry per term) and `files`.
#' @keywords internal
#' @noRd
scout_term_evidence_cache <- function(){
  cache <- new.env(hash = TRUE, parent = emptyenv())
  cache$emb <- new.env(hash = TRUE, parent = emptyenv())
  cache$scores <- new.env(hash = TRUE, parent = emptyenv())
  cache$files <- NULL
  cache
}

# Embeddings of `terms` (rows named by term) and their PDF scores (PDFs by terms), from the run's
# cache when `params$term_evidence_cache` is set; only terms not yet seen are embedded and scored.
term_evidence <- function(terms, chunk_embeddings, file_names, params, model){
  cache <- params$term_evidence_cache
  encode <- function(x) scout_encode_texts(x, params = params, model = model)
  score <- function(e) phrase_doc_scores(chunk_embeddings, e, file_names, params$scout_phrase_semantic_top_chunks)
  if(is.null(cache) || length(terms) == 0){
    emb <- timed("candidate_sbert_encode", encode(terms))
    rownames(emb) <- terms
    return(list(emb = emb, scores = timed("candidate_phrase_scores", score(emb))))
  }
  seen <- function(env, x) vapply(x, exists, logical(1), envir = env, inherits = FALSE, USE.NAMES = FALSE)
  timed("candidate_sbert_encode", {
    miss <- terms[!seen(cache$emb, terms)]
    if(length(miss)){
      e <- encode(miss)
      for(i in seq_along(miss)) assign(miss[i], e[i, ], envir = cache$emb)
    }
  })
  emb <- timed("candidate_evidence_assembly", {
    e <- do.call(rbind, unname(mget(terms, envir = cache$emb)))
    rownames(e) <- terms
    e
  })
  files <- sort(unique(file_names))
  if(is.null(cache$files)) cache$files <- files
  if(!identical(cache$files, files)){
    return(list(emb = emb, scores = timed("candidate_phrase_scores", score(emb))))
  }
  timed("candidate_phrase_scores", {
    miss <- terms[!seen(cache$scores, terms)]
    if(length(miss)){
      sc <- score(emb[miss, , drop = FALSE])
      for(i in seq_along(miss)) assign(miss[i], unname(sc[, i]), envir = cache$scores)
    }
  })
  scores <- timed("candidate_evidence_assembly", {
    sc <- do.call(cbind, unname(mget(terms, envir = cache$scores)))
    dimnames(sc) <- list(files, terms)
    sc
  })
  list(emb = emb, scores = scores)
}

# PDFs per (cluster, term) and the terms used in enough of a cluster's PDFs. `ng` is name_ngram_table():
# one row per (file, term), and a file is in one cluster, so a row is one PDF and .N counts PDFs.
candidate_pool_counts <- function(ng, docs_in){
  per_cluster <- ng[, .(docs = .N), by = .(cluster, term)]
  n_in <- as.integer(docs_in[as.character(per_cluster$cluster)])
  per_cluster[, floor_docs := pmin(pmax(NAME_MIN_DOCS, ceiling(NAME_MIN_DOCS_SHARE * n_in)), n_in)]
  list(per_cluster = per_cluster, pool = per_cluster[docs >= floor_docs])
}

# Which candidate phrases (`w`: each phrase's words) pass the word checks: every word has 2+ letters, at
# least one word is a non-stop word of 3+ letters, no filler word, no repeated word, and a one-word
# phrase is not a stop word. One %in% over the words of all phrases: %in% hashes its table on every
# call, which made one call per phrase the slowest part of the term filter.
valid_candidate_words <- function(w, stop_words, filler){
  group <- rep.int(seq_along(w), lengths(w))
  word <- unlist(w, use.names = FALSE)
  n <- length(w)
  is_stop <- word %in% stop_words
  n_chars <- nchar(word)
  has <- function(i) tabulate(group[i], nbins = n) > 0
  !has(n_chars < 2) & has(!is_stop & n_chars >= 3) & !has(word %in% filler) &
    !has(duplicated(paste(group, word))) & !(lengths(w) == 1 & has(is_stop))
}

# Stage 1: the candidate pool and everything that needs embeddings. `chunks` has file_name,
# chunk_text and cluster; `centers` is the unit cluster centres (one row per cluster, in id order);
# `proper_words` the words the proper-noun table calls names. Returns a list that depends on the
# clustering only through the cluster of each PDF.
naming_candidates <- function(chunks, chunk_embeddings, centers, proper_words, model, params){
  stop_words <- params$scout_stop_words; filler <- params$scout_filler_words
  files <- chunks %>% dplyr::distinct(file_name, cluster)
  docs_in <- table(files$cluster)
  cache <- params$naming_text_cache
  spread <- timed("candidate_stop_word_spread",
    naming_text_item(cache, "stop_word_spread", chunks, stop_words, function() stop_word_spread(chunks, stop_words)))
  ng <- timed("candidate_ngram_table", name_ngram_table(chunks, cache))
  pooled <- timed("candidate_pool", candidate_pool_counts(ng, docs_in))
  per_cluster <- pooled$per_cluster; pool <- pooled$pool
  # Candidate validity depends only on the text.
  terms <- unique(pool$term)
  w <- stringr::str_split(terms, " ")
  ok <- timed("candidate_term_filter",
    valid_candidate_words(w, stop_words, filler) & !is_bad_candidate_term(terms, params = params))
  terms <- terms[ok]; w <- w[ok]
  pool <- pool[term %in% terms]

  evidence <- term_evidence(terms, chunk_embeddings, chunks$file_name, params, model)
  emb <- evidence$emb
  scores <- evidence$scores
  cov <- timed("candidate_coverage", {
    file_cluster <- stats::setNames(chunks$cluster[match(rownames(scores), chunks$file_name)], rownames(scores))
    semantic_coverage(scores, file_cluster, SCOUT_PHRASE_SEMANTIC_QUANTILE)
  })
  sim_all <- timed("candidate_centre_similarity", cosine_similarity_matrix(emb, centers))
  timed("candidate_term_features", {
    proper_share <- stats::setNames(vapply(w, function(t) mean(t %in% proper_words), numeric(1)), terms)
    ends <- t(vapply(w, function(t) c(t[1], t[length(t)]), character(2)))
    fe <- end_word_factor(ends[, 1], stop_words, spread) * end_word_factor(ends[, 2], stop_words, spread)
    fe[lengths(w) == 1] <- 1
    fe <- pmin(fe, function_word_factor(w))
    names(fe) <- terms
    last_word <- ends[, 2]
    verb_adv <- nchar(last_word) >= 5 & grepl("(ed|ly)$", last_word) & !grepl("eed$", last_word)
    names(verb_adv) <- terms
    # Every use of a valid term in a cluster (one PDF is enough), for the fallback name choice.
    occurs <- per_cluster[term %in% terms, .(cluster, term, docs)]
  })
  list(pool = pool, terms = terms, w = w, emb = emb, cov = cov, sim_all = sim_all,
       proper_share = proper_share, fe = fe, verb_adv = verb_adv, occurs = occurs)
}

# Stage 2: scores every candidate per cluster, applies the cover-page guard and the subsumption rule.
# Returns list(scored = one data.table per cluster, edge_rejected = the rows the guard removed).
score_name_candidates <- function(f, chunks, edge_doc_texts, params){
  stop_words <- params$scout_stop_words
  clusters <- sort(unique(chunks$cluster))
  docs_in <- table(chunks %>% dplyr::distinct(file_name, cluster) %>% dplyr::pull(cluster))
  terms <- f$terms; w <- f$w
  cache <- params$naming_text_cache
  frag_words <- naming_text_item(cache, "frag_words", chunks, NULL, function() hyphen_fragment_words(chunks$chunk_text))
  has_frag <- vapply(w, function(t) any(t %in% frag_words), logical(1))
  inner_stop <- vapply(w, function(t){
    n <- length(t); if(n < 3) return(0)
    sum(t[2:(n - 1)] %in% stop_words) / n
  }, numeric(1))
  inner_factor <- stats::setNames(1 - inner_stop, terms)
  pool <- f$pool[term %in% terms[!has_frag]]
  # Person names ("Andy Clark") are written capitalised wherever they occur; the proper-noun table
  # misses a name whose second word is also an ordinary cited author.
  cap_tab <- naming_text_item(cache, "cap_tab", chunks, NULL, function() capitalised_pair_table(chunks$chunk_text))
  cap_share <- stats::setNames(phrase_capitalised_share(terms, cap_tab), terms)
  edge_rows <- list()

  scored <- lapply(clusters, function(cl){
    p <- data.table::copy(pool[cluster == cl])
    i <- match(p$term, terms)
    p[, `:=`(
      sim = f$sim_all[i, cl],
      own = f$cov[as.character(cl), i],
      other = vapply(i, function(j) max(c(0, f$cov[rownames(f$cov) != as.character(cl), j])), numeric(1)),
      cover = docs / as.integer(docs_in[as.character(cl)]),
      end_factor = f$fe[i] * inner_factor[i], name_factor = pmin((1 - f$proper_share[i])^2, ifelse(cap_share[i] >= NAME_CAP_DROP_SHARE, (1 - cap_share[i])^2, 1)),
      verb_factor = ifelse(f$verb_adv[i], NAME_VERB_ADV_FACTOR, 1)
    )]
    p[, contrast := own - other]
    p[, n_words := lengths(stringr::str_split(term, " "))]
    p[, list := ifelse(n_words == 1, "word", "phrase")]
    four <- function(d) (name_pct(d$sim) + name_pct(d$contrast) + name_pct(d$own) + name_pct(d$cover)) / 4
    p[, pooled_base := four(.SD), .SDcols = c("sim", "contrast", "own", "cover")]
    p[, list_base := four(.SD), by = list, .SDcols = c("sim", "contrast", "own", "cover")]
    pen <- function(d) d$end_factor * d$name_factor * d$verb_factor
    p[, `:=`(score = list_base * pen(.SD), pooled = pooled_base * pen(.SD)), .SDcols = c("end_factor", "name_factor", "verb_factor")]
    data.table::setorder(p, -score)
    # Cover pages and running heads: phrases that sit mostly in the first or last part of documents.
    top <- rbind(utils::head(p[list == "phrase"], NAME_TOP_FOR_GUARDS), utils::head(p[list == "word"], NAME_TOP_FOR_GUARDS))
    top[, `:=`(edge_share = NA_real_, edge_docs = NA_integer_, edge_occurrences = NA_integer_)]
    if(!is.null(edge_doc_texts) && any(top$n_words >= 2)){
      es <- phrase_edge_stats(top$term[top$n_words >= 2], edge_doc_texts)
      top[n_words >= 2, `:=`(edge_share = es$edge_share, edge_docs = es$docs, edge_occurrences = es$occurrences)]
    }
    top[, edge_bad := n_words >= 2 & phrase_is_edge_boilerplate(data.frame(edge_share = edge_share, docs = ifelse(is.na(edge_docs), 0L, edge_docs)))]
    edge_rows[[length(edge_rows) + 1L]] <<- top[edge_bad == TRUE]
    top <- top[edge_bad == FALSE]
    data.table::setorder(top, -score)
    # A candidate inside a longer one that scores nearly as well is dropped.
    padded <- paste0(" ", top$term, " ")
    drop <- vapply(seq_len(nrow(top)), function(a){
      inside <- which(top$n_words > top$n_words[a] & grepl(paste0(" ", top$term[a], " "), padded, fixed = TRUE))
      length(inside) > 0 && any(top$score[inside] >= NAME_SUBSUME_KEEP * top$score[a])
    }, logical(1))
    top[!drop]
  })
  names(scored) <- clusters
  # What the fallback name choice (stage 3) needs for every valid term, not only a cluster's own pool.
  wide <- list(terms = terms, k = lengths(w), sim_all = f$sim_all, docs_in = docs_in, occurs = f$occurs,
               pen = unname(f$fe * inner_factor * (1 - f$proper_share)^2 * ifelse(f$verb_adv, NAME_VERB_ADV_FACTOR, 1)),
               pair_cap = phrase_pair_capitalised_share(terms, cap_tab), function_phrase = function_word_phrase(w),
               acronyms = naming_text_item(cache, "acronyms", chunks, NULL, function() corpus_acronyms(chunks$chunk_text)))
  list(scored = scored, edge_rejected = data.table::rbindlist(edge_rows, fill = TRUE), wide = wide)
}

# The name of a cluster the phrase margin sends to a word list, as a phrase if one can be found; NULL if not.
# `p` is the cluster's eligible scored table, `wide` the stage 2 table of every valid term. Names are kept out:
# a phrase whose word pairs are capitalised in at least NAME_CAP_DROP_SHARE of their uses is skipped. So is a
# function_word_phrase(): the fallback scores are relative, so a penalty alone would still let one win.
#   Step 1, by its own evidence: the eligible phrase with the best mean percentile of contrast, own coverage and literal
#   coverage (times the stage 2 penalties), if its centre similarity is at least NAME_FALLBACK_PHRASE_SIM of the best
#   word's. The source is "phrase", or "thin_phrase" (low confidence) if fewer than NAME_FALLBACK_MIN_COVER of the
#   cluster's PDFs use it.
#   Step 2, by closeness to the theme: of the 2-to-NAME_WIDE_MAX_WORDS-word terms used in at least one of the cluster's
#   PDFs, closer to this cluster's centre than to any other, the best centre similarity x the stage 2 penalties x
#   (share of the cluster's PDFs using it)^NAME_WIDE_COVER_POWER. The source is "similarity".
#   An "article + one word" term ("the darkness", which function_word_phrase() keeps out) also competes, scored the same way;
#   if it scores at least NAME_ARTICLE_GAIN times the best phrase (or there is none), the name is its word without the article
#   ("Darkness"): the theme's concept is then a single noun its PDFs set off with an article, which beats a phrase far from the
#   theme's centre ("few moments"). Gated, because ungated it replaced good names ("solar system" with "crater", 2.2 times its score);
#   "darkness" scores 11 times "few moments". The factor is fitted on that one case.
fallback_phrase_name <- function(p, wide, cl, params){
  ph <- p[list == "phrase"]; wd <- p[list == "word"]
  if(nrow(ph)){
    ev <- (((name_pct(p$contrast) + name_pct(p$own) + name_pct(p$cover)) / 3) * p$end_factor * p$name_factor * p$verb_factor)[p$list == "phrase"]
    ok <- unname(wide$pair_cap[match(ph$term, wide$terms)]) < NAME_CAP_DROP_SHARE & !wide$function_phrase[match(ph$term, wide$terms)]
    if(nrow(wd)) ok <- ok & ph$sim >= NAME_FALLBACK_PHRASE_SIM * max(wd$sim)
    if(any(ok)){
      j <- which(ok)[which.max(ev[ok])]
      return(list(term = ph$term[j], source = if(ph$cover[j] < NAME_FALLBACK_MIN_COVER) "thin_phrase" else "phrase"))
    }
  }
  best <- similarity_phrase_name(wide, cl)
  art <- article_noun_name(wide, cl)
  if(!is.null(art) && (is.null(best) || art$score >= NAME_ARTICLE_GAIN * best$score)) return(list(term = art$term, source = "similarity"))
  if(is.null(best)) return(NULL)
  list(term = best$term, source = "similarity")
}

# Fallback step 2 proper: the best phrase by closeness to the theme, as list(term, score), or NULL.
similarity_phrase_name <- function(wide, cl){
  i <- which(wide$k >= 2 & wide$k <= NAME_WIDE_MAX_WORDS & wide$pair_cap < NAME_CAP_DROP_SHARE & !wide$function_phrase)
  occ <- wide$occurs[cluster == cl]
  i <- i[wide$terms[i] %in% occ$term]
  if(length(i) == 0) return(NULL)
  other <- apply(wide$sim_all[i, -cl, drop = FALSE], 1, max)
  keep <- wide$sim_all[i, cl] > other
  i <- i[keep]
  if(length(i) == 0) return(NULL)
  cover <- occ$docs[match(wide$terms[i], occ$term)] / as.integer(wide$docs_in[as.character(cl)])
  score <- wide$sim_all[i, cl] * wide$pen[i] * cover^NAME_WIDE_COVER_POWER
  if(all(score <= 0)) return(NULL)
  list(term = wide$terms[i][which.max(score)], score = max(score))
}

# The best "article + one word" term ("the darkness") of a cluster, as list(term = the word without its article, score), or
# NULL. Scored like step 2 (the term's own similarity and document share) with the bare word's penalty, since the article
# is dropped from the name. function_word_phrase() keeps such a term out of step 2 itself.
article_noun_name <- function(wide, cl){
  parts <- stringr::str_split_fixed(wide$terms, " ", 2)
  i <- which(wide$k == 2L & parts[, 1] %in% NAME_ARTICLES & !parts[, 2] %in% NAME_FUNCTION_WORDS & wide$pair_cap < NAME_CAP_DROP_SHARE)
  bare <- match(parts[i, 2], wide$terms)
  occ <- wide$occurs[cluster == cl]
  ok <- !is.na(bare) & wide$terms[i] %in% occ$term
  i <- i[ok]; bare <- bare[ok]
  if(length(i) == 0) return(NULL)
  keep <- wide$sim_all[i, cl] > apply(wide$sim_all[i, -cl, drop = FALSE], 1, max)
  i <- i[keep]; bare <- bare[keep]
  if(length(i) == 0) return(NULL)
  cover <- occ$docs[match(wide$terms[i], occ$term)] / as.integer(wide$docs_in[as.character(cl)])
  score <- wide$sim_all[i, cl] * wide$pen[bare] * cover^NAME_WIDE_COVER_POWER
  if(all(score <= 0)) return(NULL)
  j <- which.max(score)
  list(term = wide$terms[bare[j]], score = score[j])
}

# toTitleCase leaves a small first word lowercase ("few Moments"); a theme name always starts with a capital. Subthemes keep
# toTitleCase ("von Braun").
title_case <- function(x){
  x <- tools::toTitleCase(x)
  substr(x, 1, 1) <- toupper(substr(x, 1, 1))
  x
}

# Words the corpus writes in capitals ("AI", "GDP"): 2 to 6 letters, at least NAME_ACRONYM_MIN_USES all-capital uses, and all
# capitals in at least NAME_ACRONYM_MIN_SHARE of the word's uses in any case ("US" stays "us" where it is a pronoun).
# Names are built from lower-case terms, so this restores the capitals.
corpus_acronyms <- function(texts){
  tok <- unlist(stringr::str_extract_all(texts, "\\b\\p{L}{2,6}\\b"), use.names = FALSE)
  tok <- tok[!is.na(tok)]
  if(length(tok) == 0) return(character(0))
  low <- tolower(tok)
  caps <- tapply(tok == toupper(tok), low, sum)
  n <- tapply(rep(1L, length(low)), low, sum)
  names(caps)[caps >= NAME_ACRONYM_MIN_USES & caps / n[names(caps)] >= NAME_ACRONYM_MIN_SHARE]
}

# Capitalises the acronyms in a display name or subtheme ("Ai's Capabilities" becomes "AI's Capabilities").
restore_acronyms <- function(x, acronyms){
  if(length(x) == 0 || length(acronyms) == 0) return(x)
  stringr::str_replace_all(x, "\\p{L}+", function(m) ifelse(tolower(m) %in% acronyms, toupper(m), m))
}

# Stage 3: the name and subthemes of one cluster. `p` is the cluster's scored table (stage 2).
# Returns list(name, source, name_terms, subs, ratio): source is "phrase" or "words"; ratio is the
# best phrase's pooled score over the best word's.
pick_theme_names <- function(p, emb, params, margin = NAME_PHRASE_MARGIN, wide = NULL, cl = NULL){
  empty <- list(name = NA_character_, source = NA_character_, name_terms = character(0), subs = character(0), ratio = NA_real_)
  if(nrow(p) == 0) return(empty)
  p <- p[pooled >= NAME_ELIGIBLE_FLOOR * max(pooled)]
  if(nrow(p) == 0) return(empty)
  ph <- p[list == "phrase"]; wd <- p[list == "word"]
  ratio <- if(nrow(ph) && nrow(wd)) ph$pooled[1] / wd$pooled[1] else NA_real_
  alt <- if(!(nrow(ph) && (nrow(wd) == 0 || ratio >= margin)) && !is.null(wide)) fallback_phrase_name(p, wide, cl, params) else NULL
  if(nrow(ph) && (nrow(wd) == 0 || ratio >= margin)){
    name_terms <- ph$term[1]; src <- "phrase"
  } else if(!is.null(alt)){
    name_terms <- alt$term; src <- alt$source
  } else {
    u <- utils::head(wd, NAME_MMR_POOL_NAME)
    chosen <- character(0)
    while(length(chosen) < NAME_WORDS && nrow(u) > 0){
      red <- if(length(chosen)) apply(cosine_similarity_matrix(emb[u$term, , drop = FALSE], emb[chosen, , drop = FALSE]), 1, max) else 0
      m <- NAME_MMR_LAMBDA * u$score / max(u$score) - (1 - NAME_MMR_LAMBDA) * red
      pick <- u$term[which.max(m)]
      chosen <- drop_repeated_roots(c(chosen, pick), params$scout_stem_rules)
      u <- u[term != pick]
    }
    name_terms <- chosen; src <- "words"
  }
  if(length(name_terms) == 0) return(empty)
  nm <- paste(name_terms, collapse = ", ")
  used <- stringr::str_split(stringr::str_remove_all(nm, ","), " +")[[1]]
  subs <- character(0)
  # A subtheme that is a name written capitalised wherever it occurs ("Notre Dame") is skipped, as for names.
  is_name <- function(tm) !is.null(wide) && !is.na(i <- match(tm, wide$terms)) && wide$pair_cap[i] >= NAME_CAP_DROP_SHARE
  for(lst in list(ph, wd)){
    lst <- lst[!vapply(term, is_name, logical(1))]
    r <- utils::head(lst[!name_root_clash(term, c(used, unlist(stringr::str_split(subs, " "))), params)], NAME_MMR_POOL_SUBTHEME)
    while(length(subs) < params$scout_subthemes_per_theme && nrow(r) > 0){
      red <- if(length(subs)) apply(cosine_similarity_matrix(emb[r$term, , drop = FALSE], emb[subs, , drop = FALSE]), 1, max) else 0
      m <- NAME_MMR_LAMBDA * r$score / max(r$score) - (1 - NAME_MMR_LAMBDA) * red
      pick <- r$term[which.max(m)]
      subs <- c(subs, pick)
      r <- r[!name_root_clash(r$term, stringr::str_split(pick, " ")[[1]], params)]
    }
  }
  acr <- wide$acronyms
  list(name = restore_acronyms(title_case(nm), acr), source = src, name_terms = name_terms,
       subs = restore_acronyms(tools::toTitleCase(subs), acr), ratio = ratio)
}

# All three stages. `chunks` has file_name, chunk_text and cluster. Returns:
#   names       cluster, label, source ("phrase", "similarity", "words" or NA)
#   subthemes   cluster, subtheme
#   candidates  the scored candidates that were eligible (top NAME_AUDIT_ROWS per list), with the
#               role each took in the outline
#   edge_audit  phrases the cover-page guard removed that would otherwise have been eligible
name_themes <- function(chunks, chunk_embeddings, centers, proper_words, edge_doc_texts, model, params, margin = NAME_PHRASE_MARGIN){
  f <- timed("name_candidates_and_embedding", naming_candidates(chunks, chunk_embeddings, centers, proper_words, model, params))
  sc <- timed("name_scoring", score_name_candidates(f, chunks, edge_doc_texts, params))
  timed("name_picking", assemble_name_tables(sc, f$emb, params, margin))
}

# Stage 3 over every cluster, as the tables the outline reads.
assemble_name_tables <- function(sc, emb, params, margin = NAME_PHRASE_MARGIN){
  clusters <- as.integer(names(sc$scored))
  picks <- Map(function(p, cl) pick_theme_names(p, emb, params, margin, wide = sc$wide, cl = cl), sc$scored, clusters)
  names_df <- tibble::tibble(cluster = clusters, label = vapply(picks, `[[`, character(1), "name"),
                             source = vapply(picks, `[[`, character(1), "source"))
  subs <- unlist(lapply(picks, `[[`, "subs"), use.names = FALSE)
  subthemes_df <- tibble::tibble(
    cluster = rep(clusters, vapply(picks, function(p) length(p$subs), integer(1))),
    subtheme = if(is.null(subs)) character(0) else subs)
  candidates <- purrr::map_dfr(seq_along(clusters), function(g){
    p <- sc$scored[[g]]
    if(nrow(p) == 0) return(NULL)
    p <- p[pooled >= NAME_ELIGIBLE_FLOOR * max(pooled)]
    top <- rbind(utils::head(p[list == "phrase"], NAME_AUDIT_ROWS), utils::head(p[list == "word"], NAME_AUDIT_ROWS))
    pk <- picks[[g]]
    role <- ifelse(top$term %in% pk$name_terms, "name", ifelse(restore_acronyms(tools::toTitleCase(top$term), sc$wide$acronyms) %in% pk$subs, "subtheme", ""))
    tibble::tibble(cluster = clusters[g], list = top$list, term = top$term, documents = top$docs,
                   similarity = round(top$sim, 3), contrast = round(top$contrast, 3), own_coverage = round(top$own, 3),
                   literal_coverage = round(top$cover, 3), end_factor = round(top$end_factor, 3),
                   name_factor = round(top$name_factor, 3), verb_factor = top$verb_factor,
                   pooled = round(top$pooled, 3), score = round(top$score, 3), role = role)
  })
  er <- sc$edge_rejected
  edge_audit <- if(nrow(er) == 0) NULL else {
    best <- vapply(sc$scored, function(p) if(nrow(p)) max(p$pooled) else NA_real_, numeric(1))
    keep <- er$pooled >= NAME_ELIGIBLE_FLOOR * best[as.character(er$cluster)]
    keep[is.na(keep)] <- FALSE
    if(!any(keep)) NULL else tibble::tibble(
      cluster = er$cluster[keep], phrase = er$term[keep], source = "candidate", score = er$score[keep],
      occurrences = er$edge_occurrences[keep], docs = er$edge_docs[keep], edge_share = round(er$edge_share[keep], 3))
  }
  list(names = names_df, subthemes = subthemes_df, candidates = candidates, edge_audit = edge_audit, picks = picks)
}
