# Step 01 (scout): label cleaning, outline repair and consolidation.
#
# `params` is the resolved settings list. Subtheme keys are cached in
# `params$subtheme_key_cache` when the caller sets one (scout_subtheme_key_cache()).

# ============================================================
# LABEL CLEANING
# ============================================================

#' Sanitize label
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
sanitize_label <- function(x, fallback = "Candidate Theme", params){
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "[\\r\\n]+", " ")
  x <- stringr::str_replace_all(x, "\\s+", " ")
  x <- stringr::str_squish(x)
  x <- stringr::str_replace_all(x, "(?i)\\bet\\s+al\\.?", "")
  x <- stringr::str_replace_all(x, "(?i)\\bcluster\\s*\\d+\\b", "")
  x <- stringr::str_replace_all(x, "\\s+", " ")
  x <- stringr::str_squish(x)
  if(is.na(x) || !nzchar(x) || is_bad_candidate_term(x, params = params) || is_low_value_concept(x, params = params) || is_generic_singleton_theme(x, params = params)){
    return(fallback)
  }
  tools::toTitleCase(x)
}

#' Sanitize subthemes
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
sanitize_subthemes <- function(x, fallback_terms = character(0), params){
  x <- as.character(unlist(x))
  x <- x[!is.na(x) & nzchar(x)]
  x <- purrr::map_chr(x, sanitize_label, fallback = "", params = params)
  x <- x[nzchar(x)]
  x <- x[!purrr::map_lgl(x, is_bad_candidate_term, params = params)]
  x <- x[!purrr::map_lgl(x, is_low_value_concept, params = params)]
  x <- x[!stringr::str_detect(stringr::str_to_lower(x), "et al|permission|copyright|department of|literature review|research method")]
  # Keep 2-6 word labels; top up from keyphrases if fewer than SCOUT_MIN_SUBTHEMES_AFTER_REPAIR remain.
  word_counts <- stringr::str_count(x, "\\S+")
  x <- x[word_counts >= SUBTHEME_MIN_WORDS & word_counts <= SUBTHEME_MAX_WORDS]
  if(length(x) < SCOUT_MIN_SUBTHEMES_AFTER_REPAIR){
    fallback <- fallback_terms[!is.na(fallback_terms) & nzchar(fallback_terms)]
    fallback <- fallback[!purrr::map_lgl(fallback, is_bad_candidate_term, params = params)]
    fallback <- fallback[!purrr::map_lgl(fallback, is_low_value_concept, params = params)]
    fallback <- tools::toTitleCase(fallback)
    fallback <- fallback[stringr::str_count(fallback, "\\S+") >= SUBTHEME_MIN_WORDS]
    x <- unique(c(x, fallback))
  }
  x <- unique(x)
  if(length(x) == 0){ x <- "Researcher Review Needed" }
  head(x, params$scout_subthemes_per_theme)
}


# ============================================================
# LABEL REFINEMENT HELPERS
# ============================================================

#' Normalize label key
#'
#' @keywords internal
#' @noRd
normalize_label_key <- function(x){
  x <- normalize_concept_phrase(x)
  x <- stringr::str_replace_all(x, "[^\\p{L}0-9\\s-]", " ")
  x <- stringr::str_replace_all(x, "\\b(the|a|an|and|of|to|for|in|on|with|across|within)\\b", " ")
  x <- stringr::str_replace_all(x, "\\s+", " ")
  stringr::str_squish(x)
}

#' Stem light
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
stem_light <- function(x, params){
  # TUNING: stem rules (scout_stem_rules) so e.g. Meta Leader and Meta Leadership count as related.
  x <- normalize_label_key(x)
  x <- apply_replacement_rules(x, params$scout_stem_rules)
  stringr::str_squish(x)
}

#' Label token overlap
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
label_token_overlap <- function(a, b, params){
  aa <- unlist(stringr::str_split(stem_light(a, params = params), "\\s+"))
  bb <- unlist(stringr::str_split(stem_light(b, params = params), "\\s+"))
  aa <- aa[nzchar(aa)]
  bb <- bb[nzchar(bb)]
  if(length(aa) == 0 || length(bb) == 0){ return(0) }
  length(intersect(aa, bb)) / min(length(aa), length(bb))
}

#' Is redundant subtheme
#'
#' TRUE if a subtheme is empty, low-value, or repeats its parent or another main theme.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: hard-coded token-overlap cutoffs (0.75, 0.85, 0.92).
is_redundant_subtheme <- function(subtheme, parent_theme, all_main_themes = character(0), params){
  # Hyphens count as spaces here, so "Civil Military Relations" matches "Civil-Military Relations".
  st <- stringr::str_squish(stringr::str_replace_all(normalize_label_key(subtheme), "-", " "))
  pt <- stringr::str_squish(stringr::str_replace_all(normalize_label_key(parent_theme), "-", " "))
  if(!nzchar(st)){ return(TRUE) }
  if(is_low_value_concept(st, params = params) || is_bad_candidate_term(st, params = params)){ return(TRUE) }
  if(st == pt){ return(TRUE) }
  if(stringr::str_detect(st, stringr::fixed(pt)) || stringr::str_detect(pt, stringr::fixed(st))){
    if(label_token_overlap(st, pt, params = params) >= 0.75){ return(TRUE) }
  }
  if(isTRUE(params$scout_suppress_parent_child_redundancy) && label_token_overlap(st, pt, params = params) >= 0.85){ return(TRUE) }
  if(isTRUE(params$scout_suppress_subtheme_main_theme_duplicates) && length(all_main_themes) > 0){
    mt <- stringr::str_squish(stringr::str_replace_all(normalize_label_key(all_main_themes), "-", " "))
    if(st %in% mt){ return(TRUE) }
    if(any(purrr::map_lgl(mt, ~ label_token_overlap(st, .x, params = params) >= 0.92))){ return(TRUE) }
  }
  FALSE
}

#' Sanitize subthemes contextual
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
sanitize_subthemes_contextual <- function(x,
                                          fallback_terms = character(0),
                                          parent_theme = "Candidate Theme",
                                          all_main_themes = character(0), params){
  raw <- as.character(unlist(x))
  raw <- raw[!is.na(raw) & nzchar(raw)]
  cleaned <- purrr::map_chr(raw, sanitize_label, fallback = "", params = params)
  cleaned <- cleaned[nzchar(cleaned)]
  cleaned <- cleaned[!purrr::map_lgl(cleaned, is_redundant_subtheme, parent_theme = parent_theme, all_main_themes = all_main_themes, params = params)]
  cleaned <- unique(cleaned)
  
  if(length(cleaned) < SCOUT_MIN_SUBTHEMES_AFTER_REPAIR){
    fb <- as.character(unlist(fallback_terms))
    fb <- fb[!is.na(fb) & nzchar(fb)]
    fb <- purrr::map_chr(fb, sanitize_label, fallback = "", params = params)
    fb <- fb[nzchar(fb)]
    fb <- fb[!purrr::map_lgl(fb, is_redundant_subtheme, parent_theme = parent_theme, all_main_themes = all_main_themes, params = params)]
    cleaned <- unique(c(cleaned, fb))
  }
  
  cleaned <- cleaned[stringr::str_count(cleaned, "\\S+") >= SUBTHEME_MIN_WORDS & stringr::str_count(cleaned, "\\S+") <= SUBTHEME_MAX_WORDS]
  cleaned <- unique(cleaned)
  if(length(cleaned) == 0){ cleaned <- "Researcher Review Needed" }
  head(cleaned, params$scout_subthemes_per_theme)
}

#' Refine theme outline
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
refine_theme_outline <- function(theme_outline_df, cluster_profiles, params){
  all_main <- theme_outline_df$theme
  
  refined <- theme_outline_df %>%
    dplyr::left_join(
      cluster_profiles %>% dplyr::select(cluster, repair_keyphrases = keyphrases),
      by = "cluster"
    ) %>%
    dplyr::mutate(
      subthemes = purrr::pmap(
        list(subthemes, repair_keyphrases, theme),
        function(st, kp, th){
          sanitize_subthemes_contextual(st, fallback_terms = kp, parent_theme = th, all_main_themes = all_main, params = params)
        }
      )
    )
  
  # Final fallback if still weak: do not invent; mark for review.
  refined <- refined %>%
    dplyr::mutate(
      subthemes = purrr::map2(subthemes, theme, function(st, th){
        st <- as.character(unlist(st))
        st <- st[!purrr::map_lgl(st, is_redundant_subtheme, parent_theme = th, all_main_themes = all_main, params = params)]
        st <- unique(st)
        if(length(st) < SCOUT_MIN_SUBTHEMES_AFTER_REPAIR){
          st <- unique(c(st, "Researcher Review Needed"))
        }
        head(st, params$scout_subthemes_per_theme)
      })
    ) %>%
    dplyr::select(-repair_keyphrases)
  
  refined
}

# ============================================================
# WHOLE-OUTLINE MAIN THEME REPAIR
# ============================================================

#' Has numbered theme suffix
#'
#' @keywords internal
#' @noRd
has_numbered_theme_suffix <- function(x){
  stringr::str_detect(stringr::str_trim(as.character(x)), "\\s+\\d+$")
}

#' Is weak main theme
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: weak main-theme names (placeholders plus scout_weak_main_theme_keys).
is_weak_main_theme <- function(x, params){
  key <- normalize_label_key(x)
  is.na(key) || !nzchar(key) ||
    key %in% c("candidate theme", "researcher review theme", params$scout_weak_main_theme_keys) ||
    (isTRUE(params$scout_forbid_numbered_theme_suffixes) && has_numbered_theme_suffix(x))
}

#' Needs whole outline repair
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
needs_whole_outline_repair <- function(theme_outline_df, params){
  keys <- normalize_label_key(theme_outline_df$theme)
  any(duplicated(keys)) ||
    any(purrr::map_lgl(theme_outline_df$theme, is_weak_main_theme, params = params)) ||
    nrow(theme_outline_df) != params$scout_num_themes
}

#' Fallback repair duplicate main themes
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
fallback_repair_duplicate_main_themes <- function(theme_outline_df, cluster_profiles, params){
  # Replaces only duplicate or weak main themes with the first unused 2-5 word keyphrase, or
  # "Distinct Theme <i>" if none is left.
  used <- character(0)
  for(i in seq_len(nrow(theme_outline_df))){
    current <- sanitize_label(theme_outline_df$theme[i], fallback = "Researcher Review Theme", params = params)
    current_key <- normalize_label_key(current)
    if(current_key %in% used || is_weak_main_theme(current, params = params)){
      kp <- cluster_profiles$keyphrases[[match(theme_outline_df$cluster[i], cluster_profiles$cluster)]]
      candidates <- unique(purrr::map_chr(as.character(unlist(kp)), sanitize_label, fallback = "", params = params))
      candidates <- candidates[nzchar(candidates)]
      candidates <- candidates[!purrr::map_lgl(candidates, is_bad_candidate_term, params = params)]
      candidates <- candidates[!purrr::map_lgl(candidates, is_low_value_concept, params = params)]
      candidates <- candidates[stringr::str_count(candidates, "\\S+") >= SUBTHEME_MIN_WORDS & stringr::str_count(candidates, "\\S+") <= MAIN_THEME_REPLACEMENT_MAX_WORDS]
      candidates <- candidates[!normalize_label_key(candidates) %in% used]
      replacement <- if(length(candidates) > 0) candidates[1] else paste("Distinct Theme", i)
      theme_outline_df$theme[i] <- replacement
      current_key <- normalize_label_key(replacement)
    } else {
      theme_outline_df$theme[i] <- current
    }
    used <- c(used, current_key)
  }
  theme_outline_df
}

#' Repair whole outline
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
repair_whole_outline <- function(theme_outline_df, cluster_profiles, params){
  if(!needs_whole_outline_repair(theme_outline_df, params = params)){
    return(theme_outline_df)
  }
  
  fallback_repair_duplicate_main_themes(theme_outline_df, cluster_profiles, params = params)
}

# ============================================================
# FINAL OUTLINE GOVERNANCE
# ============================================================

#' Normalize subtheme key simple
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
normalize_subtheme_key_simple <- function(x, params){
  purrr::map_chr(as.character(x), function(one){
    one <- normalize_concept_phrase(one)
    one <- stringr::str_replace_all(one, "[\u2019\u2018`\u00b4]", "'")
    one <- apply_replacement_rules(one, params$scout_subtheme_key_simple_replacements)
    one <- stringr::str_replace_all(one, "[-_/]", " ")
    one <- stringr::str_replace_all(one, "[^\\p{L}0-9\\s]", " ")
    one <- stringr::str_replace_all(one, "\\b(the|a|an|and|of|to|for|in|on|with|across|within|under)\\b", " ")
    # Light singularization only. This catches common label variants without
    # trying to become a full linguistic stemmer.
    toks <- unlist(stringr::str_split(stringr::str_squish(one), "\\s+"))
    toks <- toks[!is.na(toks) & nzchar(toks)]
    if(length(toks) == 0){ return("") }
    toks <- ifelse(nchar(toks) > 4, stringr::str_replace(toks, "s$", ""), toks)
    stringr::str_squish(paste(toks, collapse = " "))
  })
}

#' Subtheme parent fit score
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: hard-coded weights (token overlap x4, exact keyphrase 3, partial keyphrase 1.5).
subtheme_parent_fit_score <- function(subtheme, parent_theme, keyphrases = character(0), params){
  st <- normalize_concept_phrase(subtheme)
  kp <- normalize_concept_phrase(as.character(unlist(keyphrases)))
  kp <- kp[!is.na(kp) & nzchar(kp)]
  key <- normalize_subtheme_key_simple(subtheme, params = params)
  kp_keys <- normalize_subtheme_key_simple(kp, params = params)
  exact_kp <- if(length(kp_keys) > 0 && key %in% kp_keys) 3 else 0
  fuzzy_kp <- if(length(kp_keys) > 0 && any(stringr::str_detect(kp_keys, stringr::fixed(key)) | purrr::map_lgl(kp_keys, ~ stringr::str_detect(key, stringr::fixed(.x))))) 1.5 else 0
  (label_token_overlap(subtheme, parent_theme, params = params) * 4) + exact_kp + fuzzy_kp
}

# Deterministic outline cleanup helpers.

#' New cache for normalize_subtheme_key()
#'
#' Set it as `params$subtheme_key_cache`; without it keys are computed each time.
#'
#' @return An empty environment.
#' @keywords internal
#' @noRd
scout_subtheme_key_cache <- function(){
  new.env(hash = TRUE, parent = emptyenv())
}

#' Normalised comparison key of subtheme labels
#'
#' @param x Character vector of labels.
#' @param params Resolved settings; `params$subtheme_key_cache` is used when set.
#' @return A character vector of keys.
#' @keywords internal
#' @noRd
normalize_subtheme_key <- function(x, params){
  x <- as.character(x)
  cache <- params$subtheme_key_cache
  vapply(x, function(one){
    if(is.na(one) || !nzchar(one) || is.null(cache)){ return(normalize_subtheme_key_uncached(one, params = params)) }
    hit <- cache[[one]]
    if(is.null(hit)){
      hit <- normalize_subtheme_key_uncached(one, params = params)
      assign(one, hit, envir = cache)
    }
    hit
  }, character(1), USE.NAMES = FALSE)
}

#' Normalize subtheme key uncached
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
normalize_subtheme_key_uncached <- function(x, params){
  purrr::map_chr(as.character(x), function(one){
    one <- normalize_concept_phrase(one)
    one <- stringr::str_replace_all(one, "[\u2019\u2018`\u00b4]", "'")
    one <- apply_replacement_rules(one, params$scout_subtheme_key_replacements)
    one <- stringr::str_replace_all(one, "[-_/]", " ")
    one <- stringr::str_replace_all(one, "[^\\p{L}0-9\\s]", " ")
    one <- stringr::str_replace_all(one, "\\b(the|a|an|and|of|to|for|in|on|with|across|within|under)\\b", " ")
    one <- stringr::str_squish(one)
    
    toks <- unlist(stringr::str_split(one, "\\s+"))
    toks <- toks[!is.na(toks) & nzchar(toks)]
    if(length(toks) == 0){ return("") }
    toks <- ifelse(nchar(toks) > 4, stringr::str_replace(toks, "s$", ""), toks)
    stringr::str_squish(paste(toks, collapse = " "))
  })
}

#' Is weak label core
#'
#' match the placeholder text or the course's source-name patterns (scout_weak_label_source_patterns).
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: weak-label rules. Rejects labels that are one word, in the weak-label list, or
is_weak_label_core <- function(x, params){
  key <- normalize_subtheme_key(x, params = params)
  raw <- normalize_concept_phrase(x)
  if(is.na(key) || !nzchar(key)){ return(TRUE) }
  if(is_bad_candidate_term(raw, params = params) || is_low_value_concept(raw, params = params)){ return(TRUE) }
  if(key %in% normalize_subtheme_key(params$scout_artifact_stoplist, params = params)){ return(TRUE) }
  wc <- stringr::str_count(key, "\\S+")
  if(wc <= WEAK_LABEL_MAX_WORDS){ return(TRUE) }
  stringr::str_detect(raw, paste0("(?i)", paste(c("candidate theme", "researcher review needed", params$scout_weak_label_source_patterns), collapse = "|")))
}

#' Candidate pool
#'
#' The functions below build, rank, pick and clean subtheme labels.
#' extended = TRUE adds the source-artifact check.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
candidate_pool <- function(parent_theme, keyphrases, extended = FALSE, params){
  kp <- as.character(unlist(keyphrases))
  kp <- kp[!is.na(kp) & nzchar(kp)]
  kp <- purrr::map_chr(kp, sanitize_label, fallback = "", params = params)
  kp <- kp[nzchar(kp)]
  kp <- kp[stringr::str_count(kp, "\\S+") >= SUBTHEME_MIN_WORDS & stringr::str_count(kp, "\\S+") <= SUBTHEME_MAX_WORDS]
  pool <- unique(kp)
  pool <- pool[!purrr::map_lgl(pool, is_weak_label, extended = extended, params = params)]
  pool <- pool[!purrr::map_lgl(pool, is_redundant_subtheme, parent_theme = parent_theme, all_main_themes = character(0), params = params)]
  pool
}

#' Rank candidate pool
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
rank_candidate_pool <- function(parent_theme, keyphrases, extended = FALSE, params){
  pool <- candidate_pool(parent_theme, keyphrases, extended = extended, params = params)
  if(length(pool) == 0){ return(character(0)) }
  scores <- purrr::map_dbl(pool, function(x) subtheme_parent_fit_score(x, parent_theme, keyphrases, params = params))
  pool[order(scores, decreasing = TRUE)]
}

#' First available subtheme
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
first_available_subtheme <- function(parent_theme,
                                     keyphrases,
                                     current_subthemes = character(0),
                                     used_global_keys = character(0),
                                     all_main_themes = character(0),
                                     extended = FALSE, params){
  pool <- rank_candidate_pool(parent_theme, keyphrases, extended = extended, params = params)
  if(length(pool) == 0){ return(NA_character_) }
  current_keys <- normalize_subtheme_key(current_subthemes, params = params)
  for(cand in pool){
    key <- normalize_subtheme_key(cand, params = params)
    if(!nzchar(key)){ next }
    if(key %in% c(current_keys, used_global_keys)){ next }
    if(is_weak_label(cand, extended = extended, params = params)){ next }
    if(is_redundant_subtheme(cand, parent_theme, all_main_themes = all_main_themes, params = params)){ next }
    return(cand)
  }
  NA_character_
}

#' Clean subthemes
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
clean_subthemes <- function(subthemes,
                            parent_theme,
                            keyphrases,
                            all_main_themes,
                            used_global_keys = character(0),
                            extended = FALSE, params){
  st <- as.character(unlist(subthemes))
  st <- st[!is.na(st) & nzchar(st)]
  st <- purrr::map_chr(st, sanitize_label, fallback = "", params = params)
  st <- st[nzchar(st)]
  st <- st[stringr::str_count(st, "\\S+") >= SUBTHEME_MIN_WORDS & stringr::str_count(st, "\\S+") <= SUBTHEME_MAX_WORDS]
  st <- st[!purrr::map_lgl(st, is_weak_label, extended = extended, params = params)]
  st <- st[!purrr::map_lgl(st, is_redundant_subtheme, parent_theme = parent_theme, all_main_themes = all_main_themes, params = params)]
  
  # Keep one label per normalized concept key within a theme (e.g. treats
  # "Commander's Intent" and "Commanders Intent" as the same).
  if(length(st) > 0){
    keys <- normalize_subtheme_key(st, params = params)
    st <- st[!duplicated(keys)]
  }
  
  while(length(st) < SCOUT_MIN_SUBTHEMES_AFTER_REPAIR){
    repl <- first_available_subtheme(parent_theme, keyphrases, st, used_global_keys, all_main_themes, extended = extended, params = params)
    if(is.na(repl) || !nzchar(repl)){ break }
    st <- c(st, repl)
  }
  
  if(length(st) == 0){
    repl <- first_available_subtheme(parent_theme, keyphrases, character(0), used_global_keys, all_main_themes, extended = extended, params = params)
    st <- if(!is.na(repl) && nzchar(repl)) repl else "Researcher Review Needed"
  }
  head(st, params$scout_subthemes_per_theme)
}

#' Make outline quality audit
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
make_outline_quality_audit <- function(theme_outline_df, original_outline_df = NULL, params){
  flat <- theme_outline_df %>%
    dplyr::select(cluster, theme, subthemes) %>%
    tidyr::unnest_longer(subthemes, values_to = "subtheme") %>%
    dplyr::mutate(
      normalized_subtheme = normalize_subtheme_key(subtheme, params = params),
      duplicate_flag = duplicated(normalized_subtheme) | duplicated(normalized_subtheme, fromLast = TRUE),
      parent_child_redundancy_flag = purrr::map2_lgl(subtheme, theme, ~ is_redundant_subtheme(.x, .y, theme_outline_df$theme, params = params)),
      weak_label_flag = purrr::map_lgl(subtheme, is_weak_label, params = params),
      repaired_flag = FALSE,
      repair_reason = ""
    )
  
  if(!is.null(original_outline_df)){
    before <- original_outline_df %>%
      dplyr::select(cluster, original_theme = theme, original_subthemes = subthemes) %>%
      tidyr::unnest_longer(original_subthemes, values_to = "original_subtheme") %>%
      dplyr::mutate(original_normalized_subtheme = normalize_subtheme_key(original_subtheme, params = params))
    flat <- flat %>%
      dplyr::left_join(
        before %>% dplyr::select(cluster, original_normalized_subtheme) %>% dplyr::distinct() %>% dplyr::mutate(existed_before = TRUE),
        by = c("cluster", "normalized_subtheme" = "original_normalized_subtheme")
      ) %>%
      dplyr::mutate(
        existed_before = tidyr::replace_na(existed_before, FALSE),
        repaired_flag = !existed_before,
        repair_reason = dplyr::case_when(
          repaired_flag ~ "Added or changed during strict deterministic governance",
          duplicate_flag ~ "Still duplicated after final governance",
          parent_child_redundancy_flag ~ "Still redundant with parent/main theme",
          weak_label_flag ~ "Still weak or low-value after final governance",
          TRUE ~ ""
        )
      ) %>%
      dplyr::select(-existed_before)
  }
  
  flat
}

#' Global uniqueness pass
#'
#' Keeps each repeated subtheme under its best-fitting theme and backfills the
#' others. TUNING: hard-coded maximum of 4 passes.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
global_uniqueness_pass <- function(outline, cluster_profiles, params){
  if(!isTRUE(params$scout_global_subtheme_uniqueness)){ return(outline) }
  
  for(pass in seq_len(4)){
    flat <- outline %>%
      dplyr::mutate(row_id = dplyr::row_number()) %>%
      dplyr::select(row_id, cluster, theme, subthemes) %>%
      tidyr::unnest_longer(subthemes, values_to = "subtheme") %>%
      dplyr::mutate(normalized_subtheme = normalize_subtheme_key(subtheme, params = params))
    
    dup_keys <- flat %>%
      dplyr::count(normalized_subtheme, name = "n") %>%
      dplyr::filter(n > 1, nzchar(normalized_subtheme)) %>%
      dplyr::pull(normalized_subtheme)
    
    if(length(dup_keys) == 0){ break }
    changed <- FALSE
    
    for(dk in dup_keys){
      rows <- flat %>% dplyr::filter(normalized_subtheme == dk)
      fit_scores <- purrr::pmap_dbl(
        list(rows$subtheme, rows$theme, rows$cluster),
        function(st, th, cl){
          kp <- cluster_profiles$keyphrases[[match(cl, cluster_profiles$cluster)]]
          subtheme_parent_fit_score(st, th, kp, params = params)
        }
      )
      keep_row_id <- rows$row_id[which.max(fit_scores)]
      replace_row_ids <- setdiff(rows$row_id, keep_row_id)
      
      for(rid in replace_row_ids){
        current <- outline$subthemes[[rid]]
        keys <- normalize_subtheme_key(current, params = params)
        idx <- match(dk, keys)
        if(is.na(idx)){ next }
        kp <- cluster_profiles$keyphrases[[match(outline$cluster[rid], cluster_profiles$cluster)]]
        current_without <- current[-idx]
        used_global <- normalize_subtheme_key(unlist(outline$subthemes), params = params)
        repl <- first_available_subtheme(outline$theme[rid], kp, current_without, used_global, outline$theme, params = params)
        if(!is.na(repl) && nzchar(repl)){
          current[idx] <- repl
        } else {
          current <- current_without
        }
        outline$subthemes[[rid]] <- clean_subthemes(current, outline$theme[rid], kp, outline$theme, normalize_subtheme_key(unlist(outline$subthemes), params = params), params = params)
        changed <- TRUE
      }
    }
    if(!changed){ break }
  }
  outline
}

#' Is source artifact label
#'
#' rejected as subthemes when extended = TRUE.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: course-specific source/role artifacts (scout_source_artifact_patterns);
is_source_artifact_label <- function(x, params){
  if(length(params$scout_source_artifact_patterns) == 0){ return(FALSE) }
  raw <- normalize_concept_phrase(x)
  stringr::str_detect(raw, paste(params$scout_source_artifact_patterns, collapse = "|"))
}

#' Is weak label
#'
#' extended = TRUE also rejects source/entity artifacts.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
is_weak_label <- function(x, extended = FALSE, params){
  if(extended){
    is_weak_label_core(x, params = params) || is_source_artifact_label(x, params = params)
  } else {
    is_weak_label_core(x, params = params)
  }
}

#' Consolidate outline
#'
#' Deterministic consolidation: merges themes that share a name and re-cleans every subtheme list.
#' Runs only when scout_strict_theme_governance is TRUE.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: hard-coded maximum of 3 duplicate-sweep passes.
consolidate_outline <- function(outline, cluster_profiles, params){
  if(!isTRUE(params$scout_strict_theme_governance)){ return(outline) }
  
  outline <- outline %>%
    dplyr::mutate(theme = purrr::map_chr(theme, sanitize_label, fallback = "Researcher Review Theme", params = params))
  
  # Merge themes that still share an exact name.
  outline <- outline %>%
    dplyr::group_by(theme) %>%
    dplyr::summarise(
      cluster = dplyr::first(cluster),
      label_source = dplyr::first(label_source),
      subthemes = list(unique(as.character(unlist(subthemes)))),
      rationale = paste(unique(na.omit(as.character(rationale))), collapse = " | "),
      .groups = "drop"
    )
  
  # Clean every child list.
  for(i in seq_len(nrow(outline))){
    kp <- cluster_profiles$keyphrases[[match(outline$cluster[i], cluster_profiles$cluster)]]
    if(is.null(kp)){ kp <- character(0) }
    used_elsewhere <- normalize_subtheme_key(unlist(outline$subthemes[-i]), params = params)
    outline$subthemes[[i]] <- clean_subthemes(outline$subthemes[[i]], outline$theme[i], kp, outline$theme, used_elsewhere, extended = TRUE, params = params)
  }
  
  # Final in-outline duplicate sweep using replacement pools.
  for(pass in seq_len(3)){
    flat <- outline %>%
      dplyr::mutate(row_id = dplyr::row_number()) %>%
      dplyr::select(row_id, cluster, theme, subthemes) %>%
      tidyr::unnest_longer(subthemes, values_to = "subtheme") %>%
      dplyr::mutate(normalized_subtheme = normalize_subtheme_key(subtheme, params = params))
    dup_keys <- flat %>% dplyr::count(normalized_subtheme, name = "n") %>% dplyr::filter(n > 1, nzchar(normalized_subtheme)) %>% dplyr::pull(normalized_subtheme)
    if(length(dup_keys) == 0){ break }
    for(dk in dup_keys){
      rows <- flat %>% dplyr::filter(normalized_subtheme == dk)
      scores <- purrr::pmap_dbl(list(rows$subtheme, rows$theme, rows$cluster), function(st, th, cl){
        kp <- cluster_profiles$keyphrases[[match(cl, cluster_profiles$cluster)]]
        subtheme_parent_fit_score(st, th, kp, params = params)
      })
      keep <- rows$row_id[which.max(scores)]
      for(rid in setdiff(rows$row_id, keep)){
        current <- outline$subthemes[[rid]]
        keys <- normalize_subtheme_key(current, params = params)
        idx <- match(dk, keys)
        if(is.na(idx)){ next }
        kp <- cluster_profiles$keyphrases[[match(outline$cluster[rid], cluster_profiles$cluster)]]
        repl <- first_available_subtheme(outline$theme[rid], kp, current[-idx], normalize_subtheme_key(unlist(outline$subthemes), params = params), outline$theme, extended = TRUE, params = params)
        if(!is.na(repl) && nzchar(repl)){ current[idx] <- repl } else { current <- current[-idx] }
        outline$subthemes[[rid]] <- clean_subthemes(current, outline$theme[rid], kp, outline$theme, normalize_subtheme_key(unlist(outline$subthemes[-rid]), params = params), extended = TRUE, params = params)
      }
    }
  }
  
  outline %>% dplyr::mutate(theme_number = dplyr::row_number())
}

