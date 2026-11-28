# Step 01 (scout): method validation of the theme outline.
#
# The label checks read the keyphrase tables through `term_tables`
# (scout_term_tables()), not through global variables.

# ============================================================
# METHOD VALIDATION LAYER
# ============================================================
# Scores whether a candidate label behaves like a qualitative concept rather
# than a named entity, source artifact, placeholder, or one-document anomaly.

#' Artifact risk score
#'
#' Weights: SCOUT_ARTIFACT_WEIGHTS. is_artifact_risk_label() uses
#' SCOUT_ARTIFACT_CUTOFF, which is separate from SCOUT_ARTIFACT_RISK_MAX.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
artifact_risk_score <- function(label, params){
  if(!isTRUE(params$scout_entity_artifact_gate)){ return(0) }
  raw <- normalize_concept_phrase(label)
  if(is.na(raw) || !nzchar(raw)){ return(1) }
  w <- SCOUT_ARTIFACT_WEIGHTS
  score <- 0
  if(any(stringr::str_detect(raw, stringr::fixed(params$scout_artifact_stoplist)))){ score <- score + w$stoplist }
  if(any(purrr::map_lgl(params$scout_org_entity_patterns, ~ stringr::str_detect(raw, .x)))){ score <- score + w$org_entity }
  if(stringr::str_detect(raw, "\\b(et al|copyright|permission|publisher|press|journal|review)\\b")){ score <- score + w$publisher_cue }
  if(stringr::str_detect(raw, "\\b(distinct theme|candidate theme|researcher review needed)\\b")){ score <- score + w$placeholder }
  wc <- stringr::str_count(raw, "\\S+")
  if(wc <= ARTIFACT_ONE_WORD_LABEL_WORDS){ score <- score + w$one_word }
  if(wc >= ARTIFACT_LONG_LABEL_WORDS){ score <- score + w$long_label }
  min(1, score)
}

#' Is artifact risk label
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
is_artifact_risk_label <- function(label, params){
  artifact_risk_score(label, params = params) >= SCOUT_ARTIFACT_CUTOFF
}

#' Bundle the keyphrase tables the label checks read
#'
#' @param cluster_terms Keyphrase table (`cluster`, `term`, `score`, ...), or NULL.
#' @param protected Protected domain phrase table, or NULL.
#' @param log_odds Log-odds term table (`term_type` log_odds_pair / log_odds_word), or NULL.
#' @return A list with the three tables and a per-cluster cache for get_cluster_term_metrics(). Build a new bundle whenever a table changes.
#' @keywords internal
#' @noRd
scout_term_tables <- function(cluster_terms = NULL, protected = NULL, log_odds = NULL){
  list(cluster_terms = cluster_terms, protected = protected, log_odds = log_odds,
       metrics_cache = new.env(hash = TRUE, parent = emptyenv()))
}

#' Get cluster term metrics
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
get_cluster_term_metrics <- function(cluster_id, params, term_tables){
  cache <- term_tables$metrics_cache
  key <- as.character(cluster_id)
  if(!is.null(cache) && length(key) == 1L && !is.na(key)){
    hit <- cache[[paste0("c_", key)]]
    if(is.null(hit)){
      hit <- list(get_cluster_term_metrics_uncached(cluster_id, params = params, term_tables = term_tables))
      assign(paste0("c_", key), hit, envir = cache)
    }
    return(hit[[1]])
  }
  get_cluster_term_metrics_uncached(cluster_id, params = params, term_tables = term_tables)
}

#' Get cluster term metrics uncached
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
get_cluster_term_metrics_uncached <- function(cluster_id, params, term_tables){
  out <- tibble::tibble(term = character(), score = numeric(), count = integer(), doc_support = integer(), term_type = character())
  ct <- term_tables$cluster_terms
  if(!is.null(ct)){
    if("cluster" %in% names(ct)){
      out <- dplyr::bind_rows(out, ct %>% dplyr::filter(cluster == cluster_id) %>% dplyr::select(dplyr::any_of(c("term", "score", "count", "doc_support", "term_type"))))
    }
  }
  pct <- term_tables$protected
  if(!is.null(pct)){
    if("cluster" %in% names(pct)){
      out <- dplyr::bind_rows(out, pct %>% dplyr::filter(cluster == cluster_id) %>% dplyr::select(dplyr::any_of(c("term", "score", "count", "doc_support", "term_type"))))
    }
  }
  if(nrow(out) == 0){ return(out) }
  out %>%
    dplyr::mutate(term_norm = normalize_subtheme_key(term, params = params)) %>%
    dplyr::group_by(term_norm) %>%
    dplyr::summarise(
      term = dplyr::first(term),
      score = max(score, na.rm = TRUE),
      count = sum(count, na.rm = TRUE),
      doc_support = max(doc_support, na.rm = TRUE),
      term_type = dplyr::first(term_type),
      .groups = "drop"
    )
}

#' Label doc support
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
label_doc_support <- function(label, cluster_id, keyphrases = character(0), params, term_tables){
  key <- normalize_subtheme_key(label, params = params)
  metrics <- get_cluster_term_metrics(cluster_id, params = params, term_tables = term_tables)
  if(nrow(metrics) > 0){
    exact <- metrics %>% dplyr::filter(term_norm == key)
    if(nrow(exact) > 0){ return(max(exact$doc_support, na.rm = TRUE)) }
    fuzzy <- metrics %>%
      dplyr::filter(stringr::str_detect(term_norm, stringr::fixed(key)) | stringr::str_detect(key, stringr::fixed(term_norm)))
    if(nrow(fuzzy) > 0){ return(max(fuzzy$doc_support, na.rm = TRUE)) }
  }
  kp_key <- normalize_subtheme_key(keyphrases, params = params)
  if(length(kp_key) > 0 && key %in% kp_key){ return(params$scout_min_subtheme_doc_support) }
  0L
}

#' Concept cue score
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: hard-coded concept-likeness weights (here and in concept_likeness_score).
concept_cue_score <- function(label, params){
  raw <- normalize_concept_phrase(label)
  if(is.na(raw) || !nzchar(raw)){ return(0) }
  cue_hits <- sum(purrr::map_lgl(params$scout_concept_cue_patterns, ~ stringr::str_detect(raw, stringr::fixed(.x))))
  min(0.30, cue_hits * 0.08)
}

#' Concept likeness score
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
concept_likeness_score <- function(label, cluster_id = NA_integer_, keyphrases = character(0), params, term_tables){
  raw <- normalize_concept_phrase(label)
  if(is.na(raw) || !nzchar(raw)){ return(0) }
  wc <- stringr::str_count(raw, "\\S+")
  doc_support <- if(!is.na(cluster_id)) label_doc_support(label, cluster_id, keyphrases, params = params, term_tables = term_tables) else 0
  score <- 0.25
  if(wc >= 2 && wc <= 5){ score <- score + 0.18 }
  if(wc == 3 || wc == 4){ score <- score + 0.05 }
  score <- score + concept_cue_score(label, params = params)
  if(doc_support >= params$scout_min_subtheme_doc_support){ score <- score + 0.20 }
  if(doc_support >= max(3, params$scout_min_subtheme_doc_support + 1)){ score <- score + 0.07 }
  score <- score - (artifact_risk_score(label, params = params) * SCOUT_CONCEPT_RISK_WEIGHT)
  if(is_low_value_concept(raw, params = params)){ score <- score - 0.25 }
  max(0, min(1, score))
}

#' Token set
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
token_set <- function(x, params){
  x <- normalize_subtheme_key(x, params = params)
  toks <- unique(unlist(stringr::str_split(x, "\\s+")))
  toks[!is.na(toks) & nzchar(toks)]
}

#' Jaccard
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
jaccard <- function(a, b, params){
  ta <- token_set(a, params = params); tb <- token_set(b, params = params)
  if(length(ta) == 0 || length(tb) == 0){ return(0) }
  length(intersect(ta, tb)) / length(union(ta, tb))
}

#' Parent theme text
#'
#' Theme name and subthemes as separate strings, so that each is normalised on its own
#' (normalising the joined string lets a key-collapse rule discard the other words).
#'
#' @keywords internal
#' @noRd
parent_theme_text <- function(outline, row_id){
  c(outline$theme[row_id], as.character(unlist(outline$subthemes[[row_id]])))
}

#' Subtheme fit to theme text
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
subtheme_fit_to_theme_text <- function(subtheme, theme_text, params){
  # Token-set Jaccard overlap with the union of the tokens of the theme name and its
  # subthemes (no embeddings).
  ta <- token_set(subtheme, params = params)
  tb <- unique(unlist(lapply(theme_text, token_set, params = params)))
  if(length(ta) == 0 || length(tb) == 0){ return(0) }
  length(intersect(ta, tb)) / length(union(ta, tb))
}

#' Subtheme distinctiveness
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
subtheme_distinctiveness <- function(subtheme, parent_row, outline, params){
  parent_text <- parent_theme_text(outline, parent_row)
  parent_fit <- subtheme_fit_to_theme_text(subtheme, parent_text, params = params)
  other_rows <- setdiff(seq_len(nrow(outline)), parent_row)
  if(length(other_rows) == 0){
    return(list(parent_fit = parent_fit, competing_theme = NA_character_, competing_fit = 0, margin = parent_fit))
  }
  other_fits <- purrr::map_dbl(other_rows, ~ subtheme_fit_to_theme_text(subtheme, parent_theme_text(outline, .x), params = params))
  best_i <- which.max(other_fits)
  list(
    parent_fit = parent_fit,
    competing_theme = outline$theme[other_rows[best_i]],
    competing_fit = other_fits[best_i],
    margin = parent_fit - other_fits[best_i]
  )
}

#' Is log odds label
#'
#' TRUE for a word pair the cluster's log-odds ranking produced. Those pairs already
#' passed the cross-PDF and distinctiveness rules, so the cue-word concept-likeness
#' check and the keyphrase doc-support lookup do not apply to them.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
is_log_odds_label <- function(label, cluster_id, params, term_tables){
  tbl <- term_tables$log_odds
  if(is.null(tbl)){ return(FALSE) }
  tbl <- tbl[tbl$cluster == cluster_id & tbl$term_type == "log_odds_pair", ]
  normalize_subtheme_key(label, params = params) %in% normalize_subtheme_key(tbl$term, params = params)
}

#' Make method validation audit
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
make_method_validation_audit <- function(outline, cluster_profiles, params, term_tables){
  rows <- purrr::map_dfr(seq_len(nrow(outline)), function(i){
    cl <- outline$cluster[i]
    kp <- cluster_profiles$keyphrases[[match(cl, cluster_profiles$cluster)]]
    st <- as.character(unlist(outline$subthemes[[i]]))
    purrr::map_dfr(st, function(label){
      ds <- label_doc_support(label, cl, kp, params = params, term_tables = term_tables)
      concept <- concept_likeness_score(label, cl, kp, params = params, term_tables = term_tables)
      dist <- subtheme_distinctiveness(label, i, outline, params = params)
      artifact <- is_artifact_risk_label(label, params = params)
      from_log_odds <- is_log_odds_label(label, cl, params = params, term_tables = term_tables)
      low_support <- ds < params$scout_min_subtheme_doc_support && !from_log_odds
      low_concept <- concept < params$scout_min_concept_likeness && !from_log_odds
      low_margin <- !is.na(dist$margin) && dist$margin < params$scout_min_distinctiveness_margin && dist$competing_fit > dist$parent_fit
      tibble::tibble(
        cluster = cl,
        theme = outline$theme[i],
        subtheme = label,
        normalized_subtheme = normalize_subtheme_key(label, params = params),
        doc_support = as.integer(ds),
        concept_likeness = round(concept, 3),
        artifact_risk = round(artifact_risk_score(label, params = params), 3),
        entity_artifact_flag = artifact,
        low_support_flag = low_support,
        low_concept_likeness_flag = low_concept,
        parent_fit = round(dist$parent_fit, 3),
        nearest_competing_theme = dist$competing_theme,
        competing_fit = round(dist$competing_fit, 3),
        distinctiveness_margin = round(dist$margin, 3),
        low_distinctiveness_flag = low_margin,
        method_repair_needed = artifact | low_support | low_concept | low_margin
      )
    })
  })
  rows
}

#' Candidate pool validated
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
candidate_pool_validated <- function(parent_theme, cluster_id, keyphrases, outline, current_subthemes = character(0), used_global_keys = character(0), params, term_tables){
  evidence <- character(0)
  metrics <- get_cluster_term_metrics(cluster_id, params = params, term_tables = term_tables)
  if(nrow(metrics) > 0){ evidence <- metrics %>% dplyr::arrange(dplyr::desc(score), dplyr::desc(doc_support)) %>% dplyr::pull(term) }
  kp <- as.character(unlist(keyphrases))
  kp <- kp[!is.na(kp) & nzchar(kp)]
  # Pool = cluster evidence terms, keyphrases, and current subthemes. The final
  # sort below ignores this order. An empty pool leaves the label unreplaced.
  # TUNING: hard-coded distinctiveness floor (-0.01) and final_score weights.
  pool <- unique(c(evidence, kp, current_subthemes))
  pool <- purrr::map_chr(pool, sanitize_label, fallback = "", params = params)
  pool <- pool[nzchar(pool)]
  pool <- pool[stringr::str_count(pool, "\\S+") >= SUBTHEME_MIN_WORDS & stringr::str_count(pool, "\\S+") <= SUBTHEME_MAX_WORDS]
  pool <- pool[!purrr::map_lgl(pool, is_weak_label, extended = TRUE, params = params)]
  pool <- pool[!purrr::map_lgl(pool, is_artifact_risk_label, params = params)]
  current_keys <- normalize_subtheme_key(current_subthemes, params = params)
  pool <- pool[!normalize_subtheme_key(pool, params = params) %in% c(current_keys, used_global_keys)]
  pool <- unique(pool)
  if(isTRUE(params$scout_replacement_block_shared_words) && length(pool) > 0){
    # Content words of the kept subthemes, excluding words of the parent theme's name
    content_words <- function(x){
      w <- unique(unlist(stringr::str_split(normalize_subtheme_key(x, params = params), "\\s+")))
      w[nchar(w) >= REPLACEMENT_SHARED_WORD_MIN_CHARS]
    }
    kept_words <- setdiff(content_words(current_subthemes), content_words(parent_theme))
    if(length(kept_words) > 0){
      pool <- pool[purrr::map_lgl(pool, ~ length(intersect(content_words(.x), kept_words)) == 0)]
    }
  }
  if(length(pool) == 0){ return(character(0)) }
  parent_row <- which(outline$theme == parent_theme)[1]
  scored <- tibble::tibble(candidate = pool) %>%
    dplyr::mutate(
      doc_support = purrr::map_int(candidate, ~ label_doc_support(.x, cluster_id, keyphrases, params = params, term_tables = term_tables)),
      concept_likeness = purrr::map_dbl(candidate, ~ concept_likeness_score(.x, cluster_id, keyphrases, params = params, term_tables = term_tables)),
      artifact_risk = purrr::map_dbl(candidate, artifact_risk_score, params = params),
      distinctiveness_margin = purrr::map_dbl(candidate, function(x){
        if(is.na(parent_row)){ return(0) }
        subtheme_distinctiveness(x, parent_row, outline, params = params)$margin
      }),
      from_log_odds = purrr::map_lgl(candidate, is_log_odds_label, cluster_id = cluster_id, params = params, term_tables = term_tables),
      valid_support = doc_support >= params$scout_min_subtheme_doc_support | from_log_odds,
      valid_concept = concept_likeness >= params$scout_min_concept_likeness | from_log_odds,
      valid_distinct = distinctiveness_margin >= -0.01,
      # Log-odds pairs are the primary evidence, so they rank first (SCOUT_SUBTHEME_LOG_ODDS_BONUS).
      final_score = concept_likeness + pmin(SCOUT_SUBTHEME_SUPPORT_BONUS_CAP, log1p(doc_support) / 5) + pmax(-SCOUT_SUBTHEME_MARGIN_FLOOR, distinctiveness_margin) - artifact_risk + SCOUT_SUBTHEME_LOG_ODDS_BONUS * from_log_odds
    ) %>%
    dplyr::filter(valid_support, valid_concept, valid_distinct) %>%
    dplyr::arrange(dplyr::desc(final_score), dplyr::desc(doc_support), candidate)
  scored$candidate
}

#' Apply method validation
#'
#' Replaces subthemes flagged by make_method_validation_audit() with the best
#' validated candidate. TUNING: hard-coded maximum of 2 passes.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
apply_method_validation <- function(outline, cluster_profiles, params, term_tables){
  if(!isTRUE(params$scout_method_validation)){ return(list(outline = outline, repair_log = tibble::tibble())) }
  before <- make_method_validation_audit(outline, cluster_profiles, params = params, term_tables = term_tables)
  repair_log <- tibble::tibble()
  if(!isTRUE(params$scout_replace_low_validity_labels) || nrow(before) == 0){
    return(list(outline = outline, repair_log = repair_log))
  }
  for(pass in seq_len(2)){
    changed <- FALSE
    audit <- make_method_validation_audit(outline, cluster_profiles, params = params, term_tables = term_tables)
    problem_rows <- audit %>% dplyr::filter(method_repair_needed)
    if(nrow(problem_rows) == 0){ break }
    for(pr in seq_len(nrow(problem_rows))){
      row <- problem_rows[pr, ]
      i <- which(outline$cluster == row$cluster & outline$theme == row$theme)[1]
      if(is.na(i)){ next }
      current <- as.character(unlist(outline$subthemes[[i]]))
      idx <- match(row$normalized_subtheme, normalize_subtheme_key(current, params = params))
      if(is.na(idx)){ next }
      kp <- cluster_profiles$keyphrases[[match(outline$cluster[i], cluster_profiles$cluster)]]
      used_elsewhere <- normalize_subtheme_key(unlist(outline$subthemes[-i]), params = params)
      pool <- candidate_pool_validated(outline$theme[i], outline$cluster[i], kp, outline, current_subthemes = current[-idx], used_global_keys = used_elsewhere, params = params, term_tables = term_tables)
      if(length(pool) == 0){ next }
      replacement <- pool[1]
      if(!nzchar(replacement)){ next }
      old <- current[idx]
      current[idx] <- replacement
      current <- current[!duplicated(normalize_subtheme_key(current, params = params))]
      outline$subthemes[[i]] <- head(current, params$scout_subthemes_per_theme)
      repair_log <- dplyr::bind_rows(repair_log, tibble::tibble(
        pass = pass,
        cluster = outline$cluster[i],
        theme = outline$theme[i],
        old_subtheme = old,
        new_subtheme = replacement,
        repair_reason = paste(c(
          if(row$entity_artifact_flag) "entity/artifact risk" else NULL,
          if(row$low_support_flag) "low cross-document support" else NULL,
          if(row$low_concept_likeness_flag) "low concept-likeness" else NULL,
          if(row$low_distinctiveness_flag) "better fit to competing theme" else NULL
        ), collapse = "; ")
      ))
      changed <- TRUE
    }
    if(!changed){ break }
  }
  list(outline = outline, repair_log = repair_log)
}
