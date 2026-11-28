# Step 01 (scout): reconnaissance and audit layer, final outline governance and
# the two-page PDF report. The audit exports write under <run folder>/01_scout/
# (scout_out_path()).

# ============================================================
# RECONNAISSANCE AND AUDIT LAYER
# ============================================================

#' Proper noun density
#'
#' @keywords internal
#' @noRd
proper_noun_density <- function(label){
  words <- unlist(stringr::str_split(as.character(label), "\\s+"))
  words <- words[nzchar(words)]
  if(length(words) == 0){ return(0) }
  mean(stringr::str_detect(words, "^\\p{Lu}\\p{Ll}+$"), na.rm = TRUE)
}

#' Acronym density
#'
#' @keywords internal
#' @noRd
acronym_density <- function(label){
  words <- unlist(stringr::str_split(as.character(label), "\\s+"))
  words <- words[nzchar(words)]
  if(length(words) == 0){ return(0) }
  mean(stringr::str_detect(words, "^\\p{Lu}{2,}$"), na.rm = TRUE)
}

#' Phrase document frequency
#'
#' Occurrences and PDF count of each term in the chunk text.
#'
#' @keywords internal
#' @noRd
phrase_document_frequency <- function(terms_df, chunks_df){
  terms <- unique(as.character(terms_df$term))
  terms <- terms[!is.na(terms) & nzchar(terms)]
  chunk_text_norm <- normalize_concept_phrase(chunks_df$chunk_text)
  purrr::map_dfr(terms, function(term){
    hits <- stringr::str_count(chunk_text_norm, stringr::fixed(normalize_concept_phrase(term)))
    tibble::tibble(
      term = term,
      total_occurrences = as.integer(sum(hits, na.rm = TRUE)),
      document_frequency = as.integer(dplyr::n_distinct(chunks_df$file_name[hits > 0]))
    )
  })
}

#' Artifact risk score with support
#'
#' SCOUT_CONCEPT_SUPPORT_RISK_WEIGHT.
#' The artifact-risk weights here are SCOUT_ARTIFACT_WEIGHTS.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: concept_likeness_score_with_support uses SCOUT_CONCEPT_SUPPORT_BONUS and
artifact_risk_score_with_support <- function(label, document_frequency = NA_integer_, params){
  score <- artifact_risk_score(label, params = params)
  w <- SCOUT_ARTIFACT_WEIGHTS
  if(!is.na(document_frequency) && document_frequency <= 1){ score <- score + w$single_document }
  score <- score + min(w$proper_noun, proper_noun_density(label) * w$proper_noun)
  score <- score + min(w$acronym, acronym_density(label) * w$acronym)
  max(0, min(1, score))
}

#' Concept likeness score with support
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
concept_likeness_score_with_support <- function(label, cluster_id = NA_integer_, keyphrases = character(0), document_frequency = NA_integer_, params, term_tables){
  score <- concept_likeness_score(label, cluster_id, keyphrases, params = params, term_tables = term_tables)
  if(!is.na(document_frequency) && document_frequency >= params$scout_min_subtheme_doc_support){ score <- score + SCOUT_CONCEPT_SUPPORT_BONUS }
  score <- score - (artifact_risk_score_with_support(label, document_frequency, params = params) * SCOUT_CONCEPT_SUPPORT_RISK_WEIGHT)
  max(0, min(1, score))
}

#' Build first cycle codes
#'
#' First-cycle codes: every cluster keyphrase and protected phrase with PDF support,
#' sorted into the "concept" channel (concept_likeness >= scout_min_concept_likeness
#' and artifact_risk <= SCOUT_ARTIFACT_RISK_MAX) or "entity_source_artifact".
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
build_first_cycle_codes <- function(cluster_terms, protected_cluster_terms = NULL, chunks_df = NULL, params){
  term_tables <- scout_term_tables(cluster_terms, protected_cluster_terms)
  x <- cluster_terms %>% dplyr::mutate(candidate_source = "keyphrase_ngram")
  if(!is.null(protected_cluster_terms) && nrow(protected_cluster_terms) > 0){
    p <- protected_cluster_terms %>% dplyr::mutate(candidate_source = "protected_phrase")
    x <- dplyr::bind_rows(x, p %>% dplyr::select(dplyr::any_of(names(x))))
  }
  if(nrow(x) == 0){ return(x) }
  x %>%
    dplyr::left_join(phrase_document_frequency(x, chunks_df), by = "term") %>%
    dplyr::mutate(
      normalized_term = normalize_subtheme_key(term, params = params),
      proper_noun_density = purrr::map_dbl(term, proper_noun_density),
      acronym_density = purrr::map_dbl(term, acronym_density),
      artifact_risk = purrr::map2_dbl(term, document_frequency, artifact_risk_score_with_support, params = params),
      concept_likeness = purrr::pmap_dbl(list(term, cluster, document_frequency), function(term, cluster, document_frequency){
        concept_likeness_score_with_support(term, cluster, character(0), document_frequency, params = params, term_tables = term_tables)
      }),
      channel = dplyr::if_else(concept_likeness >= params$scout_min_concept_likeness & artifact_risk <= SCOUT_ARTIFACT_RISK_MAX, "concept", "entity_source_artifact"),
      first_cycle_code = term
    ) %>%
    dplyr::arrange(cluster, dplyr::desc(channel == "concept"), dplyr::desc(concept_likeness), dplyr::desc(score))
}

#' Make theme overlap matrix
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
# TUNING: hard-coded high-overlap flag cutoff (Jaccard 0.50).
make_theme_overlap_matrix <- function(outline, params){
  if(nrow(outline) == 0){ return(tibble::tibble()) }
  theme_text <- purrr::map2_chr(outline$theme, outline$subthemes, ~ paste(.x, paste(as.character(unlist(.y)), collapse = " ")))
  out <- expand.grid(theme_a = outline$theme, theme_b = outline$theme, stringsAsFactors = FALSE) %>% tibble::as_tibble()
  out %>%
    dplyr::mutate(
      theme_a_index = match(theme_a, outline$theme),
      theme_b_index = match(theme_b, outline$theme),
      token_overlap_jaccard = purrr::map2_dbl(theme_a_index, theme_b_index, ~ jaccard(theme_text[.x], theme_text[.y], params = params)),
      duplicate_or_high_overlap_flag = theme_a != theme_b & token_overlap_jaccard >= 0.50
    ) %>%
    dplyr::select(theme_a, theme_b, token_overlap_jaccard, duplicate_or_high_overlap_flag)
}

#' Make distinctiveness audit
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @keywords internal
#' @noRd
make_distinctiveness_audit <- function(outline, params){
  purrr::map_dfr(seq_len(nrow(outline)), function(i){
    st <- as.character(unlist(outline$subthemes[[i]]))
    purrr::map_dfr(st, function(label){
      dist <- subtheme_distinctiveness(label, i, outline, params = params)
      tibble::tibble(
        theme = outline$theme[i],
        subtheme = label,
        parent_fit = round(dist$parent_fit, 3),
        nearest_competing_theme = dist$competing_theme,
        competing_fit = round(dist$competing_fit, 3),
        distinctiveness_margin = round(dist$margin, 3),
        low_distinctiveness_flag = dist$margin < params$scout_min_distinctiveness_margin && dist$competing_fit > dist$parent_fit
      )
    })
  })
}

#' Make theme saturation audit
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
make_theme_saturation_audit <- function(outline, cluster_profiles, total_documents, params, term_tables){
  purrr::map_dfr(seq_len(nrow(outline)), function(i){
    cl <- outline$cluster[i]
    kp <- cluster_profiles$keyphrases[[match(cl, cluster_profiles$cluster)]]
    st <- as.character(unlist(outline$subthemes[[i]]))
    supports <- purrr::map_int(st, ~ label_doc_support(.x, cl, kp, params = params, term_tables = term_tables))
    supporting_docs <- suppressWarnings(max(supports, na.rm = TRUE))
    if(!is.finite(supporting_docs)){ supporting_docs <- 0 }
    coverage <- ifelse(total_documents > 0, supporting_docs / total_documents, 0)
    depth <- ifelse(length(supports) > 0, mean(pmax(0, supports), na.rm = TRUE), 0)
    tibble::tibble(
      cluster = cl,
      theme = outline$theme[i],
      supporting_documents = as.integer(supporting_docs),
      total_documents = as.integer(total_documents),
      theme_coverage = round(coverage, 3),
      theme_depth = round(depth, 3),
      theme_saturation = round(coverage * depth, 3),
      fragile_theme_flag = coverage < params$scout_min_theme_document_ratio
    )
  })
}

#' Export method audits
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
export_method_audits <- function(outline, cluster_profiles, first_cycle_codes, total_documents, params, term_tables){
  if(!isTRUE(params$scout_export_method_audits)){ return(invisible(NULL)) }
  second_cycle <- outline %>%
    dplyr::mutate(subthemes_text = purrr::map_chr(subthemes, ~ paste(as.character(unlist(.x)), collapse = "; "))) %>%
    dplyr::select(dplyr::any_of(c("cluster", "theme_number", "theme", "subthemes_text", "label_source", "rationale")))
  if(!"channel" %in% names(first_cycle_codes)){ first_cycle_codes$channel <- character(nrow(first_cycle_codes)) }
  readr::write_csv(second_cycle, scout_out_path("csv/SCOUT_Second_Cycle_Themes.csv"))
  readr::write_csv(first_cycle_codes, scout_out_path("csv/SCOUT_First_Cycle_Codes.csv"))
  readr::write_csv(make_theme_overlap_matrix(outline, params = params), scout_out_path("csv/SCOUT_Theme_Overlap_Matrix.csv"))
  readr::write_csv(make_distinctiveness_audit(outline, params = params), scout_out_path("csv/SCOUT_Distinctiveness_Audit.csv"))
  readr::write_csv(make_theme_saturation_audit(outline, cluster_profiles, total_documents, params = params, term_tables = term_tables), scout_out_path("csv/SCOUT_Theme_Saturation_Audit.csv"))
  invisible(NULL)
}



#' Final outline governance
#'
#' Page 1 outline cleanup: parent renames, consolidation, domain placement, global
#' uniqueness, and method validation; writes the audit CSVs.
#'
#' @param params Resolved settings (see resolve_scout_params()).
#' @param term_tables Keyphrase tables from scout_term_tables().
#' @keywords internal
#' @noRd
final_outline_governance <- function(theme_outline_df, cluster_profiles, params, term_tables){
  if(!isTRUE(params$scout_final_outline_governance)){
    return(list(outline = theme_outline_df, audit = make_outline_quality_audit(theme_outline_df, params = params)))
  }
  
  original <- theme_outline_df
  all_main <- theme_outline_df$theme
  
  outline <- theme_outline_df %>%
    dplyr::left_join(cluster_profiles %>% dplyr::select(cluster, cluster_keyphrases = keyphrases), by = "cluster") %>%
    dplyr::mutate(
      theme = purrr::map_chr(theme, tools::toTitleCase),
      theme = purrr::map_chr(theme, sanitize_label, fallback = "Researcher Review Theme", params = params),
      subthemes = purrr::pmap(list(subthemes, cluster_keyphrases, theme), function(st, kp, th){
        clean_subthemes(st, th, kp, all_main, used_global_keys = character(0), params = params)
      })
    ) %>%
    dplyr::select(-cluster_keyphrases)
  
  outline <- consolidate_outline(outline, cluster_profiles, params = params)
  outline <- global_uniqueness_pass(outline, cluster_profiles, params = params)
  outline <- consolidate_outline(outline, cluster_profiles, params = params)
  
  # Last cleanup before validation and Page 2 scoring: no duplicate or weak labels.
  for(i in seq_len(nrow(outline))){
    kp <- cluster_profiles$keyphrases[[match(outline$cluster[i], cluster_profiles$cluster)]]
    used_elsewhere <- normalize_subtheme_key(unlist(outline$subthemes[-i]), params = params)
    outline$subthemes[[i]] <- clean_subthemes(outline$subthemes[[i]], outline$theme[i], kp, outline$theme, used_elsewhere, extended = TRUE, params = params)
  }
  outline <- global_uniqueness_pass(outline, cluster_profiles, params = params)
  outline <- consolidate_outline(outline, cluster_profiles, params = params)
  
  # Validity gates: reject entity/source artifacts, labels below
  # scout_min_subtheme_doc_support PDFs, low concept-likeness, and labels that
  # fit another theme better than their parent.
  method_validation_before <- NULL
  method_repair_log <- tibble::tibble()
  if(isTRUE(params$scout_method_validation)){
    method_validation_before <- make_method_validation_audit(outline, cluster_profiles, params = params, term_tables = term_tables)
    if(isTRUE(params$scout_export_method_audit)){
      readr::write_csv(method_validation_before, scout_out_path("csv/SCOUT_Method_Validation_Audit_Before.csv"))
    }
    method_result <- apply_method_validation(outline, cluster_profiles, params = params, term_tables = term_tables)
    outline <- method_result$outline
    method_repair_log <- method_result$repair_log
    outline <- global_uniqueness_pass(outline, cluster_profiles, params = params)
    outline <- consolidate_outline(outline, cluster_profiles, params = params)
  }
  
  outline <- consolidate_outline(outline, cluster_profiles, params = params)
  if(isTRUE(params$scout_method_validation)){
    # Re-run validation after consolidation so it cannot reintroduce low-validity labels.
    method_final_result <- apply_method_validation(outline, cluster_profiles, params = params, term_tables = term_tables)
    if(nrow(method_final_result$repair_log) > 0){
      method_repair_log <- dplyr::bind_rows(method_repair_log, method_final_result$repair_log)
    }
    outline <- method_final_result$outline
    outline <- global_uniqueness_pass(outline, cluster_profiles, params = params)
    outline <- consolidate_outline(outline, cluster_profiles, params = params)
    method_validation_after <- make_method_validation_audit(outline, cluster_profiles, params = params, term_tables = term_tables)
    if(isTRUE(params$scout_export_method_audit)){
      readr::write_csv(method_validation_after, scout_out_path("csv/SCOUT_Method_Validation_Audit.csv"))
      readr::write_csv(method_repair_log, scout_out_path("csv/SCOUT_Method_Repair_Log.csv"))
    }
  }
  outline <- outline %>% dplyr::mutate(theme_number = dplyr::row_number())
  audit <- make_outline_quality_audit(outline, original, params = params)
  
  method_flags_remaining <- NA_character_
  if(isTRUE(params$scout_method_validation) && exists("method_validation_after", inherits = FALSE)){
    method_flags_remaining <- as.character(sum(method_validation_after$method_repair_needed, na.rm = TRUE))
  }
  governance_summary <- tibble::tibble(
    setting = c("method_validation_enabled", "quality_flags_remaining", "method_flags_remaining"),
    value = c(as.character(params$scout_method_validation),
              as.character(sum(audit$duplicate_flag | audit$parent_child_redundancy_flag | audit$weak_label_flag)),
              method_flags_remaining)
  )
  readr::write_csv(governance_summary, scout_out_path("csv/SCOUT_Final_Outline_Governance_Summary.csv"))
  
  list(outline = outline, audit = audit)
}

#' Render scout pdf
#'
#' @param params Resolved scout parameters (`project_name` goes in the footer).
#' @keywords internal
#' @noRd
render_scout_pdf <- function(theme_outline_df,
                             doc_type_df,
                             doc_results_df,
                             output_file,
                             flag_lines = character(),
                             params){
  grDevices::cairo_pdf(output_file, width = 8.5, height = 11, onefile = TRUE)
  # ---------------- Page 1 ----------------
  grid.newpage()
  y <- 0.965
  grid.text(
    "SCOUT Corpus Orientation Outline",
    x = 0.5, y = y,
    gp = gpar(fontsize = 15.5, fontface = "bold")
  )
  y <- y - 0.032
  grid.text(
    glue("{params$project_name} | PDFs: {nrow(doc_results_df)} | {format(Sys.time(), '%Y-%m-%d %H:%M')}") ,
    x = 0.5, y = y,
    gp = gpar(fontsize = 8, col = "grey35")
  )
  y <- y - 0.032
  for(ln in flag_lines){
    wrapped <- wrap_line(ln, width = 150)
    grid.text(wrapped, x = 0.055, y = y, just = c("left", "top"), gp = gpar(fontsize = 6.8, col = "grey25"))
    y <- y - 0.0125 * max(1, length(strsplit(wrapped, "\\n")[[1]]))
  }
  y <- y - 0.02
  roman <- as.character(utils::as.roman(seq_len(nrow(theme_outline_df))))
  letters_vec <- letters[1:26]
  for(i in seq_len(nrow(theme_outline_df))){
    theme_line <- glue("{roman[i]}. {theme_outline_df$theme[i]}",
                       "{if(identical(theme_outline_df$name_confidence[i], 'low')) '  (low-confidence name: built from words, read the evidence)' else ''}")
    grid.text(
      theme_line,
      x = 0.055, y = y, just = "left",
      gp = gpar(fontsize = 9.8, fontface = "bold")
    )
    y <- y - 0.022
    subs <- unlist(theme_outline_df$subthemes[[i]])
    sub_line <- paste0(
      purrr::map2_chr(letters_vec[seq_along(subs)], subs, ~ glue("({.x}) {.y}")),
      collapse = "; "
    )
    sub_line <- wrap_line(sub_line, width = 112)
    n_lines <- max(1, length(strsplit(sub_line, "\\n")[[1]]))
    grid.text(
      sub_line,
      x = 0.075, y = y, just = c("left", "top"),
      gp = gpar(fontsize = 7.8)
    )
    y <- y - (0.021 * n_lines) - 0.012
  }
  y <- y - 0.005
  grid.lines(x = c(0.05, 0.95), y = c(y, y), gp = gpar(col = "grey55", lwd = 0.8))
  y <- y - 0.027
  grid.text(
    "Document Type Map",
    x = 0.055, y = y, just = "left",
    gp = gpar(fontsize = 10.2, fontface = "bold")
  )
  y <- y - 0.024
  # Compact two-column layout so document types do not get cut off visually.
  if(nrow(doc_type_df) > 0){
    half <- ceiling(nrow(doc_type_df) / 2)
    left_df <- doc_type_df[seq_len(half), , drop = FALSE]
    if(nrow(doc_type_df) > half){
      right_df <- doc_type_df[(half + 1):nrow(doc_type_df), , drop = FALSE]
    } else {
      right_df <- doc_type_df[0, , drop = FALSE]
    }
    y0 <- y
    for(i in seq_len(nrow(left_df))){
      grid.text(
        glue("{i}. {left_df$document_type[i]} ({left_df$n_documents[i]})"),
        x = 0.075, y = y0 - (i - 1) * 0.022, just = "left",
        gp = gpar(fontsize = 8.2)
      )
    }
    for(i in seq_len(nrow(right_df))){
      grid.text(
        glue("{i + half}. {right_df$document_type[i]} ({right_df$n_documents[i]})"),
        x = 0.535, y = y0 - (i - 1) * 0.022, just = "left",
        gp = gpar(fontsize = 8.2)
      )
    }
  }
  grid.text(
    "Candidate codebook for human review; generated without prior themes or document-type YAML inputs.",
    x = 0.05, y = 0.035, just = "left",
    gp = gpar(fontsize = 7.5, col = "grey35")
  )
  # ---------------- Page 2 ----------------
  grid.newpage()
  y <- 0.965
  grid.text(
    "SCOUT Document Reconnaissance List",
    x = 0.5, y = y,
    gp = gpar(fontsize = 15.2, fontface = "bold")
  )
  y <- y - 0.035
  grid.text(
    "Format: File \u2014 Tone \u2014 Main Theme (Chunk Share)",
    x = 0.5, y = y,
    gp = gpar(fontsize = 8.5, col = "grey35")
  )
  y <- y - 0.025
  grid.lines(x = c(0.05, 0.95), y = c(y, y), gp = gpar(col = "grey55", lwd = 0.8))
  y <- y - 0.023
  doc_display <- doc_results_df %>%
    arrange(file_name) %>%
    slice_head(n = SCOUT_PDF_DOC_LIST_LIMIT)
  for(i in seq_len(nrow(doc_display))){
    line <- glue(
      "{doc_display$file_name[i]}: {doc_display$tone[i]}, {doc_display$main_theme[i]} ({doc_display$theme_strength_percent[i]}%)"
    )
    grid.text(
      wrap_line(line, width = 125),
      x = 0.055, y = y, just = c("left", "top"),
      gp = gpar(fontsize = 7.2)
    )
    y <- y - 0.016
    if(y < 0.075){
      break
    }
  }
  if(nrow(doc_results_df) > SCOUT_PDF_DOC_LIST_LIMIT){
    grid.text(
      glue("PDF list truncated at {SCOUT_PDF_DOC_LIST_LIMIT} items. Full document-level reconnaissance is in csv/SCOUT_Document_Reconnaissance.csv."),
      x = 0.05, y = 0.04, just = "left",
      gp = gpar(fontsize = 7.5, col = "grey35")
    )
  } else {
    grid.text(
      "Full document-level reconnaissance is also exported as CSV.",
      x = 0.05, y = 0.04, just = "left",
      gp = gpar(fontsize = 7.5, col = "grey35")
    )
  }
  dev.off()
}
