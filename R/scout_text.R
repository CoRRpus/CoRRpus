# Step 01 (scout): text helpers, keyphrase scoring and theme naming.
#
# Every function takes the resolved settings as `params` (resolve_scout_params()).
# Runtime state (the embedding `model`, the document and chunk tables) is passed as
# arguments. The functions assume tidyverse, tidytext and stringr are attached.

# ============================================================
# HELPER FUNCTIONS: TEXT, KEYPHRASES, AND DOCUMENT SCORING
# ============================================================

#' Wrap line
#'
#' @keywords internal
#' @noRd
wrap_line <- function(x, width = 110){
  paste(strwrap(x, width = width), collapse = "\n")
}

#' Scout extract text with ocr
#'
#' Returns list(text, used_ocr, from_cache) through the run's shared text cache
#' (extract_text_cached in R/utils.R; step 07 reads the same cache/text).
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
scout_extract_text_with_ocr <- function(pdf_path, params){
  extract_text_cached(pdf_path, "01", params$scout_on_pdf_text_error, params$ocr_threshold)
}

#' Chunk text words
#'
#' Word windows for the embedder (split_text_windows in R/utils.R).
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
chunk_text_words <- function(text, params){
  split_text_windows(text, params$scout_chunk_words, params$scout_chunk_overlap)
}

#' Embed texts on CPU
#'
#' @param texts Character vector.
#' @param batch_size Encoding batch size.
#' @param params Resolved settings.
#' @param model Loaded sbert model.
#' @return One row per text (a 0-row matrix for no texts).
#' @keywords internal
#' @noRd
scout_encode_texts <- function(texts, batch_size = params$embedding_batch_size, params, model){
  if(length(texts) == 0){
    return(matrix(numeric(0), nrow = 0))
  }
  sbert::encode(texts, model = model, batch_size = as.integer(batch_size))
}

#' Embed texts through the project-level embedding cache
#'
#' Wraps scout_encode_texts() with `encode_with_embedding_cache()` (R/utils.R).
#'
#' @inheritParams scout_encode_texts
#' @return One row per text.
#' @keywords internal
#' @noRd
encode_texts_cached <- function(texts, batch_size = params$embedding_batch_size, params, model){
  encode_with_embedding_cache(
    texts, batch_size, params$embedding_model, paste("sbert", as.character(utils::packageVersion("sbert"))),
    params$scout_embedding_cache_dir, "scout_chunk_embeddings",
    function(x, bs) scout_encode_texts(x, bs, params = params, model = model)
  )
}

#' Is bad candidate term
#'
#' TRUE for each phrase that matches an organization, publisher, title-page, or
#' method pattern (e.g. "Department of the Army"), so it cannot become a label.
#' Works on a whole vector.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
is_bad_candidate_term <- function(term, params){
  term <- stringr::str_to_lower(term) %>% stringr::str_squish()
  # TUNING: reject list (regex, scout_bad_candidate_patterns); any match rejects the phrase.
  out <- rep(FALSE, length(term))
  for(pattern in params$scout_bad_candidate_patterns){
    out <- out | stringr::str_detect(term, pattern)
  }
  out
}

#' Normalize concept phrase
#'
#' @keywords internal
#' @noRd
normalize_concept_phrase <- function(x){
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "[\u2018\u2019\u02BC\u2032]", "'")
  x <- stringr::str_replace_all(x, "[\u2010\u2011\u2012\u2013\u2014]", "-")
  x <- stringr::str_to_lower(x)
  x <- stringr::str_squish(x)
  x
}

#' Is low value concept
#'
#' TRUE for each phrase that is empty, a bad candidate term, or contains a
#' scout_artifact_stoplist entry. Always FALSE when
#' scout_use_quality_gates is off. Works on a whole vector.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
is_low_value_concept <- function(term, params){
  term_l <- normalize_concept_phrase(term)
  if(!isTRUE(params$scout_use_quality_gates)){ return(rep(FALSE, length(term_l))) }
  out <- is.na(term_l) | !nzchar(term_l)
  todo <- which(!out)
  bad <- is_bad_candidate_term(term_l[todo], params = params)
  out[todo[bad]] <- TRUE
  todo <- todo[!bad]
  for(pattern in params$scout_artifact_stoplist){
    if(length(todo) == 0){ break }
    hit <- stringr::str_detect(term_l[todo], stringr::fixed(pattern))
    out[todo[hit]] <- TRUE
    todo <- todo[!hit]
  }
  out
}

#' Is generic singleton theme
#'
#' TRUE for a one-word label in scout_generic_main_theme_patterns (e.g. "Leadership").
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
is_generic_singleton_theme <- function(term, params){
  term_l <- normalize_concept_phrase(term)
  wc <- stringr::str_count(term_l, "\\S+")
  wc <= 1 && term_l %in% params$scout_generic_main_theme_patterns
}

#' Find protected phrases
#'
#' Counts each protected phrase in the texts; returns term, total count, and
#' number of texts containing it (found phrases only).
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
find_protected_phrases <- function(text_vec, params){
  if(length(params$scout_protected_domain_phrases) == 0){ return(tibble::tibble(term = character(), count = integer(), doc_support = integer())) }
  phrases <- normalize_concept_phrase(params$scout_protected_domain_phrases)
  phrases <- unique(phrases[nzchar(phrases)])
  text_tbl <- tibble::tibble(
    doc_id = seq_along(text_vec),
    text = normalize_concept_phrase(text_vec)
  )
  purrr::map_dfr(phrases, function(ph){
    hits <- stringr::str_count(text_tbl$text, stringr::fixed(ph))
    tibble::tibble(
      term = ph,
      count = sum(hits, na.rm = TRUE),
      doc_support = sum(hits > 0, na.rm = TRUE)
    )
  }) %>%
    dplyr::filter(count > 0) %>%
    dplyr::arrange(desc(doc_support), desc(count))
}

# Share of each phrase's non-stop words that are filler words; 0 when it has no non-stop word. One
# %in% over the words of all phrases: %in% hashes its table on every call, which made one call per
# phrase the slowest part of extract_candidate_terms().
phrase_filler_share <- function(terms, stop_words, filler_words){
  w <- stringr::str_split(terms, " ")
  group <- rep.int(seq_along(w), lengths(w))
  word <- unlist(w, use.names = FALSE)
  content <- !word %in% stop_words
  n_content <- tabulate(group[content], nbins = length(w))
  n_filler <- tabulate(group[content & word %in% filler_words], nbins = length(w))
  out <- numeric(length(w))
  has_content <- n_content > 0
  out[has_content] <- n_filler[has_content] / n_content[has_content]
  out
}

#' Extract candidate terms
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
extract_candidate_terms <- function(df,
                                    id_col,
                                    text_col,
                                    top_n = 25,
                                    max_ngram = 5, params){
  # Extracts 1-to-max_ngram word phrases per group (e.g. cluster) and returns
  # the top_n by score. Score = length weight x log(1 + capped count) x coverage,
  # with a penalty for 4+ word phrases found in only one PDF. The capped count adds
  # the square root of each PDF's count, so no one PDF dominates. Coverage is the
  # share of the group's PDFs that contain the phrase.
  # Phrases below scout_min_theme_doc_support PDFs are dropped (unless there
  # is only one group).
  stop_words_vec <- params$scout_stop_words
  id_sym <- rlang::ensym(id_col)
  text_sym <- rlang::ensym(text_col)
  id_name <- rlang::as_string(id_sym)
  text_name <- rlang::as_string(text_sym)
  df[[text_name]] <- strip_web_and_transcriber(df[[text_name]])
  
  # The checks below depend only on the phrase text, so they run once per
  # unique phrase and the result is matched back to every occurrence.
  build_ngram_df <- function(k){
    if(k == 1){
      out <- df %>%
        dplyr::select(dplyr::all_of(c(id_name, "file_name", text_name))) %>%
        tidytext::unnest_tokens(term, !!rlang::sym(text_name), token = "words") %>%
        dplyr::mutate(term = stringr::str_to_lower(term))
      keep_terms <- tibble::tibble(term = unique(out$term)) %>%
        dplyr::filter(
          stringr::str_detect(term, "\\p{L}"),
          nchar(term) > 2,
          !(term %in% stop_words_vec)
        ) %>%
        dplyr::pull(term)
    } else {
      out <- df %>%
        dplyr::select(dplyr::all_of(c(id_name, "file_name", text_name))) %>%
        tidytext::unnest_tokens(term, !!rlang::sym(text_name), token = "ngrams", n = k) %>%
        dplyr::mutate(
          term = stringr::str_to_lower(term),
          term = stringr::str_squish(term)
        )
      # Keep phrases of exactly k all-letter words with at least two non-stop
      # words and no stop word first or last. The words of all phrases go into
      # one matrix so each test is a single vectorised call.
      cand <- unique(out$term)
      cand_words <- stringr::str_split(cand, "\\s+")
      is_k_words <- !is.na(cand) & lengths(cand_words) == k
      cand <- cand[is_k_words]
      if(length(cand) == 0){
        keep_terms <- character(0)
        funnel$stop_end_only <- c(funnel$stop_end_only, list(character(0)))
      } else {
        word_mat <- matrix(unlist(cand_words[is_k_words]), ncol = k, byrow = TRUE)
        is_stop <- word_mat %in% stop_words_vec
        dim(is_stop) <- dim(word_mat)
        has_letter <- stringr::str_detect(word_mat, "\\p{L}")
        dim(has_letter) <- dim(word_mat)
        all_letters <- rowSums(has_letter) == k & stringr::str_detect(cand, "\\p{L}")
        enough_content <- rowSums(!is_stop) >= 2
        stop_at_end <- is_stop[, 1] | is_stop[, k]
        keep_terms <- cand[all_letters & enough_content & !stop_at_end]
        # Funnel diagnostics: phrases with enough content words that were
        # dropped only because a stop word sits at an end.
        funnel$stop_end_only <- c(funnel$stop_end_only, list(cand[all_letters & enough_content & stop_at_end]))
      }
    }
    funnel$raw <- c(funnel$raw, list(dplyr::distinct(out, !!id_sym, term) %>% dplyr::mutate(k = k)))
    funnel$kept <- c(funnel$kept, list(dplyr::distinct(out, !!id_sym, term) %>% dplyr::filter(term %in% keep_terms) %>% dplyr::mutate(k = k)))
    if(k >= 2 && length(funnel$stop_end_only) >= k - 1){
      se <- funnel$stop_end_only[[k - 1]]
      funnel$stop_end_docs <- c(funnel$stop_end_docs, list(
        out %>% dplyr::filter(term %in% se) %>%
          dplyr::group_by(!!id_sym, term) %>%
          dplyr::summarise(count = dplyr::n(), doc_support = dplyr::n_distinct(file_name), .groups = "drop") %>%
          dplyr::mutate(k = k)))
    }
    out <- out %>% dplyr::filter(term %in% keep_terms)
    
    out %>%
      dplyr::mutate(
        term_n_words = k,
        # TUNING: weight by phrase length; longer phrases score higher.
        phrase_weight = dplyr::case_when(
          k == 1 ~ 0.75,
          k == 2 ~ 1.50,
          k == 3 ~ 2.25,
          k == 4 ~ 2.70,
          k >= 5 ~ 2.90,
          TRUE ~ 1.00
        ),
        term_type = paste0("ngram_", k)
      ) %>%
      dplyr::select(dplyr::all_of(c(id_name, "file_name")), term, term_n_words, term_type, phrase_weight)
  }
  
  funnel <- new.env()
  ngram_terms <- purrr::map_dfr(seq_len(max_ngram), build_ngram_df)
  unique_terms <- unique(ngram_terms$term)
  # Narrative idioms ("shook his head", "twenty four hours"): half or more of a
  # phrase's non-stop words are generic filler words (scout_filler_words).
  filler_share <- phrase_filler_share(unique_terms, stop_words_vec, params$scout_filler_words)
  drop_term <- is_bad_candidate_term(unique_terms, params = params) | is_low_value_concept(unique_terms, params = params) | filler_share >= FILLER_SHARE_CUTOFF
  ngram_terms <- ngram_terms %>% dplyr::filter(!drop_term[match(term, unique_terms)])
  
  if(nrow(ngram_terms) == 0){
    return(tibble::tibble(
      !!id_name := integer(),
      term = character(),
      score = numeric(),
      count = integer(),
      doc_support = integer(),
      term_n_words = integer(),
      term_type = character()
    ))
  }
  
  group_docs <- df %>%
    dplyr::group_by(!!id_sym) %>%
    dplyr::summarise(group_docs = dplyr::n_distinct(file_name), .groups = "drop")

  # A phrase spread over many of the group's PDFs should beat a phrase repeated
  # in one PDF.
  # TUNING: SCOUT_ONE_OFF_LONG_PHRASE_FACTOR (one PDF, 4 or more words).
  ngram_terms %>%
    dplyr::count(!!id_sym, file_name, term, term_n_words, term_type, phrase_weight, name = "count") %>%
    dplyr::group_by(!!id_sym, term, term_n_words, term_type, phrase_weight) %>%
    dplyr::summarise(capped_count = sum(sqrt(count)), count = sum(count), doc_support = dplyr::n(), .groups = "drop") %>%
    dplyr::left_join(group_docs, by = id_name) %>%
    dplyr::mutate(
      coverage = doc_support / group_docs,
      one_off_long_penalty = dplyr::if_else(doc_support <= 1 & term_n_words >= 4, SCOUT_ONE_OFF_LONG_PHRASE_FACTOR, 1.00),
      score = phrase_weight * coverage * log1p(capped_count) * one_off_long_penalty
    ) %>%
    # data.table does this group-and-summarise over ~170,000 groups much faster
    # than dplyr; keyby sorts by (id, term) like group_by + summarise did.
    data.table::as.data.table() %>%
    .[, list(
      score = max(score, na.rm = TRUE),
      count = sum(count, na.rm = TRUE),
      doc_support = max(doc_support, na.rm = TRUE),
      term_n_words = max(term_n_words, na.rm = TRUE),
      term_type = term_type[1]
    ), keyby = c(id_name, "term")] %>%
    tibble::as_tibble() %>%
    dplyr::filter(doc_support >= params$scout_min_theme_doc_support | dplyr::n_distinct(!!id_sym) == 1) -> supported
  result <- supported %>%
    dplyr::group_by(!!id_sym) %>%
    dplyr::arrange(dplyr::desc(score), dplyr::desc(doc_support), dplyr::desc(term_n_words), .by_group = TRUE) %>%
    dplyr::slice_head(n = top_n) %>%
    dplyr::ungroup()
  attr(result, "funnel") <- mining_funnel(funnel, kept_filtered = ngram_terms, supported = supported, result = result, id_name = id_name)
  attr(result, "stop_end_rejected") <- mining_stop_end_rejected(funnel, params, id_name)
  result
}

# Distinct phrases per cluster and word count at each mining stage.
mining_funnel <- function(funnel, kept_filtered, supported, result, id_name){
  count_stage <- function(x, stage){
    x %>% dplyr::rename(cluster = dplyr::all_of(id_name)) %>%
      dplyr::distinct(cluster, term, k) %>%
      dplyr::count(cluster, k, name = "n") %>% dplyr::mutate(stage = stage)
  }
  as_k <- function(x) x %>% dplyr::mutate(k = term_n_words)
  dplyr::bind_rows(
    count_stage(dplyr::bind_rows(funnel$raw), "1_raw"),
    count_stage(dplyr::bind_rows(funnel$kept), "2_after_stop_end_gate"),
    count_stage(as_k(kept_filtered), "3_after_bad_and_filler_gates"),
    count_stage(as_k(supported), "4_after_doc_support"),
    count_stage(as_k(result), "5_after_top_n")
  ) %>%
    tidyr::pivot_wider(names_from = stage, values_from = n, values_fill = 0L) %>%
    dplyr::arrange(cluster, k)
}

# Phrases dropped only because a stop word sits at an end, strongest by PDFs.
mining_stop_end_rejected <- function(funnel, params, id_name){
  dplyr::bind_rows(funnel$stop_end_docs) %>%
    dplyr::rename(cluster = dplyr::all_of(id_name)) %>%
    dplyr::filter(doc_support >= params$scout_min_theme_doc_support) %>%
    dplyr::group_by(cluster) %>%
    dplyr::arrange(dplyr::desc(doc_support), dplyr::desc(count), .by_group = TRUE) %>%
    dplyr::slice_head(n = 60) %>%
    dplyr::ungroup()
}

#' Pretty theme label
#'
#' Keyphrase-based theme label: first acceptable term, in Title Case; "Candidate Theme" if none survive.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
pretty_theme_label <- function(terms, params){
  terms <- terms[!is.na(terms) & nzchar(terms)]
  terms <- terms[!purrr::map_lgl(terms, is_bad_candidate_term, params = params)]
  terms <- terms[!purrr::map_lgl(terms, is_low_value_concept, params = params)]
  terms <- terms[!purrr::map_lgl(terms, is_generic_singleton_theme, params = params)]
  if(length(terms) == 0){
    return("Candidate Theme")
  }
  term_words <- stringr::str_count(terms, "\\S+")
  # Prefer conceptual phrases, not single words and not long copied titles.
  preferred <- terms[term_words >= LABEL_MIN_WORDS & term_words <= params$scout_max_theme_label_words]
  label <- ifelse(length(preferred) > 0, preferred[1], terms[1])
  label %>%
    str_replace_all("_", " ") %>%
    str_squish() %>%
    tools::toTitleCase()
}


# Weighted log-odds terms per cluster, the chunks nearest each cluster centre, and the proper-noun
# table (the names that must not name a theme). Weighted log-odds with an informative Dirichlet
# prior (Monroe, Colaresi and Quinn 2008), one cluster against the rest. Words must occur in at
# least 2 PDFs and 5 times; names (see proper_noun_table in R/term_filters.R) are dropped.
# Word pairs (4+ occurrences in 3+ PDFs) are ranked the same way. The terms feed the cluster
# profiles; theme names and subthemes come from R/scout_naming.R.
# TUNING: hard-coded prior size (500), 8 representative chunks.

#' Log-odds terms per cluster
#'
#' @keywords internal
#' @noRd
cluster_log_odds <- function(chunks_df, chunk_embeddings, stop_words, filler_words = character(0),
                             transcript_files = character(0), transcript_filler = character(0),
                             known_names = character(0)){
  tok <- stringr::str_extract_all(strip_web_and_transcriber(chunks_df$chunk_text), "\\p{L}[\\p{L}']*|[.!?]")
  tokens <- tibble::tibble(chunk = rep(seq_along(tok), lengths(tok)), tok = unlist(tok))
  prev <- c(NA_character_, utils::head(tokens$tok, -1))
  prev_chunk <- c(NA_integer_, utils::head(tokens$chunk, -1))
  tokens$sentence_start <- is.na(prev) | prev %in% c(".", "!", "?") | prev_chunk != tokens$chunk
  tokens <- tokens[!tokens$tok %in% c(".", "!", "?"), ]
  tokens$word <- stringr::str_remove(stringr::str_to_lower(tokens$tok), "'s$")
  tokens$capitalised <- stringr::str_detect(tokens$tok, "^\\p{Lu}")

  tokens$file_name <- chunks_df$file_name[tokens$chunk]
  proper_table <- add_known_names(proper_noun_table(tokens), known_names)
  proper_words <- proper_table$word[proper_table$is_name]

  tokens$pos <- seq_len(nrow(tokens))
  tokens <- tokens %>%
    filter(nchar(word) >= 3, !word %in% stop_words, !word %in% filler_words, !word %in% proper_words) %>%
    # Format words of transcripts ("thanks for talking") are ignored in transcript PDFs only.
    filter(!(word %in% transcript_filler & file_name %in% transcript_files)) %>%
    mutate(
      cluster = chunks_df$cluster[chunk],
      file_name = chunks_df$file_name[chunk]
    )

  # Adjacent word pairs (no word dropped between them) for subtheme candidates.
  nxt <- c(tokens$word[-1], NA_character_)
  bigrams <- tokens %>%
    mutate(
      next_word = nxt,
      adjacent = c(tokens$pos[-1], NA_integer_) == pos + 1L & c(tokens$chunk[-1], NA_integer_) == chunk
    ) %>%
    filter(adjacent, word != next_word) %>%
    mutate(word = paste(word, next_word))

  # Weighted log-odds of each term in each cluster against the rest.
  # Each PDF counts as the square root of its use of a term, so no one PDF dominates.
  # The ranking score is z x coverage (the share of the cluster's PDFs that use the term).
  cluster_docs <- chunks_df %>% distinct(cluster, file_name) %>% count(cluster, name = "cluster_docs")
  log_odds_terms <- function(tk, min_total, min_docs){
    word_totals <- tk %>%
      group_by(word) %>%
      summarise(n_raw = n(), n_docs = n_distinct(file_name), .groups = "drop") %>%
      filter(n_raw >= min_total, n_docs >= min_docs)
    counts <- tk %>%
      inner_join(word_totals, by = "word") %>%
      count(cluster, word, file_name) %>%
      group_by(cluster, word) %>%
      summarise(n_cluster = sum(sqrt(n)), cluster_word_docs = n(), .groups = "drop")
    word_totals <- word_totals %>%
      left_join(counts %>% group_by(word) %>% summarise(n_total = sum(n_cluster), .groups = "drop"), by = "word")
    cluster_sizes <- counts %>% group_by(cluster) %>% summarise(n_all = sum(n_cluster), .groups = "drop")
    total_all <- sum(cluster_sizes$n_all)
    tidyr::expand_grid(cluster = cluster_sizes$cluster, word = word_totals$word) %>%
      left_join(counts, by = c("cluster", "word")) %>%
      mutate(n_cluster = coalesce(n_cluster, 0), cluster_word_docs = coalesce(cluster_word_docs, 0L)) %>%
      left_join(word_totals, by = "word") %>%
      left_join(cluster_sizes, by = "cluster") %>%
      left_join(cluster_docs, by = "cluster") %>%
      mutate(
        prior = LOG_ODDS_PRIOR_SIZE * n_total / total_all,
        n_rest = n_total - n_cluster,
        rest_all = total_all - n_all,
        log_odds = log((n_cluster + prior) / (n_all + LOG_ODDS_PRIOR_SIZE - n_cluster - prior)) -
          log((n_rest + prior) / (rest_all + LOG_ODDS_PRIOR_SIZE - n_rest - prior)),
        z = log_odds / sqrt(1 / (n_cluster + prior) + 1 / (n_rest + prior))
      ) %>%
      mutate(coverage = cluster_word_docs / cluster_docs, rank_score = z * coverage) %>%
      arrange(cluster, desc(rank_score)) %>%
      select(cluster, term = word, n_cluster, n_docs, coverage, z, rank_score)
  }
  terms <- log_odds_terms(tokens, LOG_ODDS_WORD_MIN_TOTAL, LOG_ODDS_WORD_MIN_DOCS)
  bigram_terms <- log_odds_terms(bigrams, LOG_ODDS_PAIR_MIN_TOTAL, LOG_ODDS_PAIR_MIN_DOCS)

  representative <- purrr::map_dfr(sort(unique(chunks_df$cluster)), function(cl){
    idx <- which(chunks_df$cluster == cl)
    centre <- matrix(colMeans(chunk_embeddings[idx, , drop = FALSE]), nrow = 1)
    sim <- as.numeric(cosine_similarity_matrix(chunk_embeddings[idx, , drop = FALSE], centre)[, 1])
    tibble::tibble(cluster = cl, chunk_index = idx, file_name = chunks_df$file_name[idx], similarity = sim) %>%
      arrange(desc(similarity)) %>%
      distinct(file_name, .keep_all = TRUE) %>%
      slice_head(n = REPRESENTATIVE_CHUNKS_PER_CLUSTER)
  })
  representative$chunk_text <- chunks_df$chunk_text[representative$chunk_index]

  list(terms = terms, bigram_terms = bigram_terms, proper_words = proper_table, representative = representative)
}

# TUNING: document-type keywords (scout_document_type_lexicon: type name -> keywords).
# Also written as reading_types in the draft YAML. Empty means every document is "General".

#' Classify doc type
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
classify_doc_type <- function(text, params){
  # Picks the type whose keywords occur most often; "General" if none occur.
  # Uses SCOUT_DOCUMENT_TYPE_LEXICON, not config$reading_types.
  text_l <- str_to_lower(text)
  scores <- purrr::map_dbl(names(params$scout_document_type_lexicon), function(type_name){
    terms <- params$scout_document_type_lexicon[[type_name]]
    sum(map_dbl(terms, ~ str_count(text_l, fixed(str_to_lower(.x)))))
  })
  if(all(scores == 0)){
    return(tibble(document_type = "General", document_type_score = 0))
  }
  tibble(
    document_type = names(params$scout_document_type_lexicon)[which.max(scores)],
    document_type_score = max(scores)
  )
}

#' Classify tone
#'
#' Tone = the category below with the most keyword hits; "Neutral" if none.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
classify_tone <- function(text, params){
  # Tone keyword lists come from scout_tone_keywords (course-specific; list order breaks ties).
  tone_dictionary <- params$scout_tone_keywords
  text_l <- str_to_lower(text)
  scores <- purrr::map_dbl(names(tone_dictionary), function(tone){
    sum(map_dbl(tone_dictionary[[tone]], ~ str_count(text_l, fixed(str_to_lower(.x)))))
  })
  if(all(scores == 0)){
    return("Neutral")
  }
  names(tone_dictionary)[which.max(scores)]
}


#' Everything that depends on the cluster of each document
#'
#' Computes the unit cluster centres, `chunk_lean`, the log-odds terms and the theme names and subthemes (R/scout_naming.R). Kept in one place so a trial merge can repeat it. The keyphrases and protected phrases are added later by `add_report_terms()`.
#'
#' @param cluster_of_doc Cluster id per document, named by file; ids are renumbered 1..k.
#' @param doc_emb Document embeddings, rows named by file.
#' @param chunks_df Chunk table (`file_name`, `chunk_text`, ...).
#' @param chunk_embeddings Chunk embedding matrix, one row per chunk.
#' @param transcript_files File names treated as transcripts.
#' @param edge_doc_texts Normalised front-matter texts (or NULL).
#' @param model Loaded sbert model.
#' @param params Resolved settings.
#' @param proper_words `NULL` to compute the log-odds terms (and the proper-noun words) here, or the
#'   proper-noun words of an earlier call on the same chunk texts, which skips the log-odds terms
#'   (a merge trial reads only the names); `add_log_odds()` computes them afterwards. The words
#'   depend on the chunk texts only, not on the clustering.
#' @return A list with `cluster_of_doc`, `centers`, `chunks_df` and `naming` (without the log-odds
#'   elements `terms`, `bigram_terms`, `proper_words` and `representative` when `proper_words` is given).
#' @keywords internal
#' @noRd
name_all_themes <- function(cluster_of_doc, doc_emb, chunks_df, chunk_embeddings, transcript_files, edge_doc_texts, model, params, proper_words = NULL){
  t_all <- proc.time()[["elapsed"]]
  ids <- sort(unique(cluster_of_doc))
  cluster_of_doc <- stats::setNames(match(cluster_of_doc, ids), names(cluster_of_doc))
  centers_and_lean <- timed("centres_and_lean", {
    centers <- t(vapply(seq_along(ids), function(g){
      m <- colMeans(doc_emb[names(cluster_of_doc)[cluster_of_doc == g], , drop = FALSE])
      m / sqrt(sum(m^2))
    }, numeric(ncol(doc_emb))))
    chunks <- chunks_df %>%
      mutate(
        cluster = unname(cluster_of_doc[file_name]),
        chunk_lean = as.integer(nearest_centre(chunk_embeddings, centers))
      )
    list(centers = centers, chunks = chunks)
  })
  centers <- centers_and_lean$centers
  chunks <- centers_and_lean$chunks
  # Log-odds terms per cluster feed the profiles; the names and subthemes come from the naming scorer.
  naming <- list()
  if(is.null(proper_words)){
    naming <- timed("log_odds", theme_log_odds(chunks, chunk_embeddings, transcript_files, params))
    proper_words <- naming$proper_words$word[naming$proper_words$is_name]
  }
  named <- name_themes(chunks, chunk_embeddings, centers, proper_words, edge_doc_texts, model, params)
  naming <- c(naming, named)
  timing_add("name_all_themes_total", proc.time()[["elapsed"]] - t_all)
  list(cluster_of_doc = cluster_of_doc, centers = centers, chunks_df = chunks, naming = naming)
}

# cluster_log_odds() with the run's settings.
theme_log_odds <- function(chunks, chunk_embeddings, transcript_files, params){
  cluster_log_odds(
    chunks, chunk_embeddings,
    stop_words = params$scout_stop_words,
    filler_words = params$scout_filler_words,
    transcript_files = transcript_files,
    transcript_filler = params$scout_transcript_filler_words,
    known_names = params$intake_author_words
  )
}

#' Log-odds terms for a result of `name_all_themes(proper_words = )`
#'
#' Puts the elements `cluster_log_odds()` returns in front of `themes$naming`, as `name_all_themes()` does when it computes them itself.
#'
#' @param themes Result of `name_all_themes()` called with `proper_words`.
#' @param proper_words The words that call was given; it is an error if the log-odds pass finds others.
#' @return `themes` with the log-odds elements added to `naming`.
#' @keywords internal
#' @noRd
add_log_odds <- function(themes, chunk_embeddings, transcript_files, params, proper_words){
  stopifnot(is.null(themes$naming$terms))
  lo <- timed("log_odds", theme_log_odds(themes$chunks_df, chunk_embeddings, transcript_files, params))
  if(!identical(lo$proper_words$word[lo$proper_words$is_name], proper_words)){
    stop("The proper-noun words changed between the initial naming and a merge trial.", call. = FALSE)
  }
  themes$naming <- c(lo, themes$naming)
  themes
}

#' Keyphrases and protected domain phrases of the final grouping
#'
#' Report-only: the theme names do not read them, so they are computed once, for the final grouping, not on every trial merge.
#'
#' @param themes Result of `name_all_themes()` (its `chunks_df` carries `cluster`).
#' @param params Resolved settings.
#' @return `themes` with `cluster_terms` and `protected` added.
#' @keywords internal
#' @noRd
add_report_terms <- function(themes, params){
  chunks <- themes$chunks_df
  themes$cluster_terms <- timed("term_extraction", extract_candidate_terms(
    chunks,
    id_col = cluster,
    text_col = chunk_text,
    top_n = 50,
    max_ngram = params$scout_max_ngram, params = params
  ))
  # Find protected domain phrases in each cluster so frequent generic labels do not crowd them out.
  # TUNING: hard-coded protected-phrase weight (4.0).
  themes$protected <- timed("protected_phrases", chunks %>%
    group_by(cluster) %>%
    summarise(cluster_text = paste(chunk_text, collapse = " "), .groups = "drop") %>%
    mutate(protected_hits = purrr::map(cluster_text, find_protected_phrases, params = params)) %>%
    select(cluster, protected_hits) %>%
    tidyr::unnest(protected_hits) %>%
    mutate(
      term_n_words = stringr::str_count(term, "\\S+"),
      term_type = "protected_domain_phrase",
      phrase_weight = 4.0,
      score = (count * phrase_weight) + (doc_support * params$scout_protected_phrase_bonus)
    ) %>%
    arrange(cluster, desc(score)))
  themes
}
