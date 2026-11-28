# Step 01 main flow, split into table builders (build_scout_*) and the runner
# run_scout_corpus_orientation(), which owns file access and writes. The order of
# writes, alerts and random draws is the order of the former script.

#' One row per PDF: text, analysed body, segmentation fields
#'
#' @param pdf_files Paths of the PDFs.
#' @param extractions List from `scout_extract_text_with_ocr()`, one per PDF.
#' @param params Resolved scout parameters.
#' @return List: `metadata_all` (every PDF), `metadata_df` (PDFs with at least
#'   `scout_min_chars` characters) and `boilerplate_audit` (removed runs).
#' @noRd
build_scout_metadata <- function(pdf_files, extractions, params){
  metadata_df <- purrr::map2_dfr(pdf_files, extractions, function(pdf_path, extraction){
    seg <- analysis_body(pdf_path, extraction$text)
    file_name <- basename(pdf_path)
    tibble(
      file_path = as.character(pdf_path),
      file_name = file_name,
      short_name = tools::file_path_sans_ext(file_name),
      label = file_name,
      text = extraction$text,
      phrase_text = if (params$segment_body) clean_text(seg$body) else clean_text(extraction$text),
      body_start = seg$body_start,
      body_end = seg$body_end,
      start_detector = seg$start_detector,
      end_detector = seg$end_detector,
      header_chars_removed = seg$header_chars,
      speaker_chars_removed = seg$speaker_chars,
      phrase_chars_removed = seg$phrase_chars,
      boilerplate_chars_removed = seg$boilerplate_chars,
      boilerplate_spans = list(seg$boilerplate_spans),
      is_transcript = seg$is_transcript,
      used_ocr = extraction$used_ocr,
      from_cache = extraction$from_cache,
      n_chars = nchar(extraction$text),
      metadata_confidence = 1.0
    )
  })
  # Removed boilerplate runs, one row per run (kept out of the metadata tables).
  boilerplate_audit <- purrr::map2_dfr(metadata_df$file_name, metadata_df$boilerplate_spans, function(f, sp){
    if(is.null(sp) || nrow(sp) == 0L) return(NULL)
    tibble::tibble(file_name = f, where = sp$where, first_token = sp$from, n_words = sp$n_words,
                   n_chars = sp$n_chars, text = sp$text, docs_with_sequence = sp$docs_with_sequence)
  })
  metadata_df$boilerplate_spans <- NULL
  metadata_all <- metadata_df
  metadata_df <- metadata_df %>% filter(n_chars >= params$scout_min_chars)
  list(metadata_all = metadata_all, metadata_df = metadata_df, boilerplate_audit = boilerplate_audit)
}

#' Overlapping word chunks of each analysed body, minus dropped chunks
#'
#' @param metadata_df Retained documents from `build_scout_metadata()`.
#' @param params Resolved scout parameters.
#' @return List: `chunks_df` (kept chunks with `document_chunk_count`) and
#'   `dropped` (chunks removed, with the reason).
#' @noRd
build_scout_chunks <- function(metadata_df, params){
  chunks_df <- metadata_df %>%
    mutate(chunks = map(phrase_text, chunk_text_words, params = params)) %>%
    select(file_name, label, chunks) %>%
    unnest_longer(chunks, values_to = "chunk_text", indices_to = "chunk_id") %>%
    mutate(
      chunk_global_id = row_number(),
      chunk_chars = nchar(chunk_text)
    ) %>%
    filter(chunk_chars >= params$scout_min_chars) %>%
    mutate(drop_reason = chunk_drop_reason(chunk_text))

  dropped <- chunks_df %>% filter(nzchar(drop_reason)) %>%
    transmute(file_name, chunk_id, chunk_global_id, drop_reason, chunk_start = substr(chunk_text, 1, 200))
  chunks_df <- chunks_df %>% filter(!nzchar(drop_reason)) %>% select(-drop_reason)

  chunks_df <- chunks_df %>%
    group_by(file_name) %>%
    mutate(document_chunk_count = n()) %>%
    ungroup()
  list(chunks_df = chunks_df, dropped = dropped)
}

#' Trial-merge themes whose name fell back to words into their nearest neighbour
#'
#' Smallest theme first, one merge at a time; a merge is kept only if the merged
#' theme earns a phrase name the absorbed PDFs use. Every trial is recorded.
#'
#' @param themes Result of `name_all_themes()` for the initial clusters.
#' @param accept_rule `NULL` for the rule above, or (to test the accept path) a function of the merged
#'   theme's name row and the absorbed PDFs' share that returns whether to keep the merge.
#' @return List: `themes` (after accepted merges), `merge_log` (list of one-row tibbles) and `trial_timings` (list, one entry per trial).
#' @noRd
merge_diffuse_themes <- function(themes, doc_emb, chunks_df, chunk_embeddings, transcript_files, edge_doc_texts, model, params, accept_rule = NULL){
  merge_log <- list()
  trial_timings <- list()
  tried <- character(0)
  # A trial reads only the theme names, so it skips the log-odds terms (they are computed for the
  # accepted trial); the proper-noun words depend on the chunk texts alone.
  proper_words <- themes$naming$proper_words$word[themes$naming$proper_words$is_name]
  while(isTRUE(params$scout_merge_diffuse_themes) && length(unique(themes$cluster_of_doc)) > MIN_THEMES_AFTER_MERGE){
    nm <- themes$naming$names
    docs_n <- table(themes$cluster_of_doc)
    diffuse <- nm$cluster[is.na(nm$source) | nm$source != "phrase"]
    diffuse <- diffuse[order(docs_n[as.character(diffuse)])]
    key_of <- function(g) paste(sort(names(themes$cluster_of_doc)[themes$cluster_of_doc == g]), collapse = "|")
    diffuse <- diffuse[!vapply(diffuse, key_of, character(1)) %in% tried]
    if(length(diffuse) == 0){ break }
    d <- diffuse[1]
    tried <- c(tried, key_of(d))
    sim <- as.numeric(cosine_similarity_matrix(themes$centers[d, , drop = FALSE], themes$centers)[1, ])
    sim[d] <- -Inf
    absorbed_files <- names(themes$cluster_of_doc)[themes$cluster_of_doc == d]
    for(target in utils::head(order(sim, decreasing = TRUE), params$scout_merge_neighbours)){
      trial_map <- themes$cluster_of_doc
      trial_map[trial_map == d] <- target
      timing_take()
      t_trial <- proc.time()[["elapsed"]]
      trial <- name_all_themes(trial_map, doc_emb = doc_emb, chunks_df = chunks_df, chunk_embeddings = chunk_embeddings, transcript_files = transcript_files, edge_doc_texts = edge_doc_texts, model = model, params = params, proper_words = proper_words)
      naming_seconds <- proc.time()[["elapsed"]] - t_trial
      naming_parts <- timing_take()
      t_cover <- proc.time()[["elapsed"]]
      merged_id <- trial$cluster_of_doc[names(themes$cluster_of_doc)[themes$cluster_of_doc == target][1]]
      merged <- trial$naming$names[trial$naming$names$cluster == merged_id, ]
      # The phrase must be used by the absorbed PDFs too, or the target theme's own phrase
      # would pass the test on its own.
      absorbed_share <- NA_real_
      if(identical(merged$source, "phrase") && params$scout_phrase_semantic_coverage){
        # Semantic coverage of the absorbed PDFs, against the PDFs outside them.
        sc <- phrase_doc_scores(chunk_embeddings, scout_encode_texts(stringr::str_to_lower(merged$label), params = params, model = model),
                                chunks_df$file_name, params$scout_phrase_semantic_top_chunks)
        absorbed_share <- unname(semantic_coverage(sc, rownames(sc) %in% absorbed_files, SCOUT_PHRASE_SEMANTIC_QUANTILE)["TRUE", 1])
      } else if(identical(merged$source, "phrase")){
        txt <- chunks_df %>% filter(file_name %in% absorbed_files) %>%
          group_by(file_name) %>%
          summarise(text = stringr::str_squish(stringr::str_replace_all(stringr::str_to_lower(paste(strip_web_and_transcriber(chunk_text), collapse = " ")), "[^\\p{L}0-9' ]", " ")), .groups = "drop")
        absorbed_share <- mean(stringr::str_detect(txt$text, stringr::fixed(stringr::str_to_lower(merged$label))))
      }
      coverage_seconds <- proc.time()[["elapsed"]] - t_cover
      accepted <- if(is.null(accept_rule)) identical(merged$source, "phrase") && absorbed_share >= params$scout_theme_name_min_coverage else isTRUE(accept_rule(merged, absorbed_share))
      trial_timings[[length(trial_timings) + 1L]] <- list(
        absorbed_documents = as.integer(docs_n[as.character(d)]), accepted = accepted,
        naming_seconds = round(naming_seconds, 2), coverage_seconds = round(coverage_seconds, 2),
        total_seconds = round(naming_seconds + coverage_seconds, 2), naming_parts = naming_parts)
      merge_log[[length(merge_log) + 1L]] <- tibble::tibble(
        absorbed_theme = nm$label[nm$cluster == d], into_theme = nm$label[nm$cluster == target],
        absorbed_documents = as.integer(docs_n[as.character(d)]), into_documents = as.integer(docs_n[as.character(target)]),
        centre_similarity = round(sim[target], 3), merged_name = merged$label,
        absorbed_share_using_name = round(absorbed_share, 3), accepted = accepted,
        reason = if(accepted) "merged theme earns a phrase name the absorbed PDFs use" else if(is.na(absorbed_share)) "merged theme still has no phrase name" else "the phrase is not used by enough of the absorbed PDFs"
      )
      if(accepted){
        themes <- add_log_odds(trial, chunk_embeddings, transcript_files, params, proper_words)
        tried <- character(0)
        break
      }
    }
  }
  list(themes = themes, merge_log = merge_log, trial_timings = trial_timings)
}

#' Review flags on the final grouping
#'
#' They check how reproducible the grouping is and whether the run fell back; they
#' do not show that a theme is valid.
#'
#' @return List: `flags` (tibble of flag, detail) and `lines` (summary lines for the report).
#' @noRd
build_scout_run_flags <- function(stability, themes, num_themes_tier, num_themes_requested, merges_accepted){
  resample_ari <- stability$summary$mean_ari[stability$summary$kind == "resample"]
  theme_cohesion <- stability$documents %>%
    group_by(cluster) %>% summarise(n_documents = n(), mean_cohesion = round(mean(cohesion, na.rm = TRUE), 3), .groups = "drop")
  theme_cohesion$label <- themes$naming$names$label[match(theme_cohesion$cluster, themes$naming$names$cluster)]
  run_flags <- bind_rows(
    if(num_themes_tier %in% c("selection_failed", "no_coherent_k")) tibble::tibble(
      flag = "default_k_used", detail = paste0("The number of themes fell back to the default (", num_themes_requested,
        "): no k reached the coherence and stability floors, so the themes were not confirmed by the selection rule.")),
    if(merges_accepted > 0) tibble::tibble(
      flag = "themes_merged", detail = paste0(num_themes_requested, " clusters were requested and ", length(unique(themes$cluster_of_doc)),
        " themes remain after ", merges_accepted, " accepted merge(s); the pre-merge clusters are in SCOUT_Pre_Merge_Clusters.csv.")),
    if(length(resample_ari) && !is.na(resample_ari) && resample_ari < SCOUT_STABILITY_FLAG_FLOOR) tibble::tibble(
      flag = "low_resample_stability", detail = paste0("Mean adjusted Rand index over resamples of the final grouping is ", resample_ari,
        ", below ", SCOUT_STABILITY_FLAG_FLOOR, " (uncalibrated floor); the grouping changes when some PDFs are left out.")),
    theme_cohesion %>% filter(!is.na(mean_cohesion), mean_cohesion < SCOUT_STABILITY_FLAG_FLOOR) %>%
      transmute(flag = "low_theme_cohesion", detail = paste0("Theme \"", label, "\" (", n_documents,
        " PDFs): its PDFs stay together in ", round(100 * mean_cohesion), "% of resamples."))
  )
  if(is.null(run_flags) || nrow(run_flags) == 0) run_flags <- tibble::tibble(flag = character(), detail = character())
  run_flag_lines <- c(
    paste0("Stability of the final themes: resample ARI ", resample_ari, ", seed ARI ",
           stability$summary$mean_ari[stability$summary$kind == "seed"], " (mean; 1 = identical)."),
    if(nrow(run_flags)) paste0("Flag - ", run_flags$flag, ": ", run_flags$detail) else "Flags: none.",
    "Flags and ARI show reproducibility and rule compliance, not that a theme is valid; read the evidence."
  )
  list(flags = run_flags, lines = run_flag_lines)
}

#' Per-cluster keyphrase lists used by the labels and every repair step
#'
#' Order: protected phrases, log-odds pairs and words, concept-channel codes, then
#' ordinary keyphrases.
#' @noRd
build_scout_cluster_profiles <- function(cluster_order, protected_cluster_terms, first_cycle_codes_tbl, cluster_terms, log_odds_cluster_terms, params){
  cluster_profiles <- purrr::map_dfr(cluster_order, function(cl){
    protected_terms <- protected_cluster_terms %>%
      filter(cluster == cl) %>%
      arrange(desc(score)) %>%
      slice_head(n = params$scout_protected_phrases_per_cluster) %>%
      pull(term)
    concept_terms <- {
      first_cycle_codes_tbl %>%
        filter(cluster == cl, channel == "concept") %>%
        arrange(desc(concept_likeness), desc(score)) %>%
        slice_head(n = 18) %>%
        pull(term)
    }
    ordinary_terms <- cluster_terms %>%
      filter(cluster == cl) %>%
      arrange(desc(score)) %>%
      slice_head(n = 18) %>%
      pull(term)
    log_odds_terms <- log_odds_cluster_terms %>%
      filter(cluster == cl) %>%
      arrange(factor(term_type, c("log_odds_pair", "log_odds_word")), desc(score)) %>%
      pull(term)
    keyphrases <- unique(c(protected_terms, log_odds_terms, concept_terms, ordinary_terms))
    tibble::tibble(
      cluster = cl,
      keyphrases = list(keyphrases)
    )
  })
  cluster_profiles
}

#' Replace the review placeholder with the cluster's own scored subthemes
#'
#' The sanitiser drops one-word and weak labels; when nothing else is left a theme would carry only
#' "Researcher Review Needed". The scorer's subthemes (words included) stand in, skipping any that
#' repeat the theme's name, until the minimum number is reached. The placeholder stays only when the
#' scorer found nothing either.
#' @return `outline` with the placeholder replaced where scored subthemes exist.
#' @noRd
fill_placeholder_subthemes <- function(outline, scorer_subthemes, params){
  placeholder <- "Researcher Review Needed"
  outline$subthemes <- purrr::map2(outline$subthemes, outline$cluster, function(st, cl){
    real <- setdiff(as.character(unlist(st)), placeholder)
    if(length(real) >= SCOUT_MIN_SUBTHEMES_AFTER_REPAIR) return(head(real, params$scout_subthemes_per_theme))
    theme <- outline$theme[outline$cluster == cl][1]
    extra <- scorer_subthemes$subtheme[scorer_subthemes$cluster == cl]
    extra <- extra[!name_root_clash(extra, stringr::str_split(stringr::str_remove_all(c(theme, real), ","), " +") |> unlist(), params)]
    out <- unique(c(real, extra))
    if(length(out) == 0) return(placeholder)
    head(out, params$scout_subthemes_per_theme)
  })
  outline
}

#' First-pass outline: one theme per cluster with its kept subthemes
#'
#' The label is the cluster's scored phrase or word name (keyphrases if none) and the
#' subthemes are its scored subthemes, topped up to the minimum number.
#' @return Tibble with `theme_number`.
#' @noRd
build_scout_fallback_outline <- function(cluster_order, protected_cluster_terms, cluster_terms, cluster_naming, params){
  fallback_outline_list <- purrr::map(cluster_order, function(cl){
    protected_terms <- protected_cluster_terms %>%
      filter(cluster == cl) %>%
      arrange(desc(score)) %>%
      pull(term)
    terms <- cluster_terms %>%
      filter(cluster == cl) %>%
      arrange(desc(score)) %>%
      pull(term)
    terms <- unique(c(protected_terms, terms))
    theme_label <- cluster_naming$names$label[match(cl, cluster_naming$names$cluster)]
    label_source <- cluster_naming$names$source[match(cl, cluster_naming$names$cluster)]
    if(is.na(theme_label)){
      theme_label <- pretty_theme_label(terms, params = params)
      label_source <- "deterministic_fallback"
    }
    subthemes <- cluster_naming$subthemes$subtheme[cluster_naming$subthemes$cluster == cl]
    if(length(subthemes) < SCOUT_MIN_SUBTHEMES_AFTER_REPAIR){
      # Too few scored subthemes: top up from the keyphrases.
      subthemes <- c(subthemes, terms %>%
        setdiff(str_to_lower(c(theme_label, subthemes))) %>%
        unique() %>%
        tools::toTitleCase())
      subthemes <- head(unique(subthemes), params$scout_subthemes_per_theme)
    }
    if(length(subthemes) < SCOUT_MIN_SUBTHEMES_AFTER_REPAIR){
      subthemes <- c(subthemes, rep("Researcher Review Needed", SCOUT_MIN_SUBTHEMES_AFTER_REPAIR - length(subthemes)))
    }
    tibble(
      cluster = cl,
      theme = theme_label,
      subthemes = list(subthemes),
      label_source = label_source,
      rationale = if(label_source == "phrase") "Label is the best-scoring keyphrase of the theme." else if(label_source == "words") "Label is the theme's best-scoring words (no phrase scored close enough)." else if(label_source == "thin_phrase") "Label is a keyphrase chosen when no phrase scored close enough, but few of the theme's PDFs use it." else if(label_source == "similarity") "Label is the phrase closest to the theme's centre among phrases its PDFs use (no phrase scored close enough on its own evidence)." else "Label generated from keyphrase scoring."
    )
  })

  theme_outline_df <- bind_rows(fallback_outline_list)

  theme_outline_df <- theme_outline_df %>%
    mutate(theme_number = row_number())
  theme_outline_df
}

#' Assign each PDF to the theme of its own document cluster
#'
#' Strength is the share of the PDF's chunks that lean toward the theme's centre.
#' @return List: `theme_cluster_df`, `doc_theme_shares`, `doc_theme_scores`.
#' @noRd
build_scout_doc_assignment <- function(chunks_df, theme_outline_df, params){
  theme_cluster_df <- theme_outline_df %>%
    distinct(cluster, .keep_all = TRUE) %>%
    select(cluster, theme)

  doc_theme_shares <- chunks_df %>%
    count(file_name, own_cluster = cluster, cluster = chunk_lean, name = "n_chunks") %>%
    group_by(file_name) %>%
    mutate(chunk_share = n_chunks / sum(n_chunks)) %>%
    ungroup() %>%
    inner_join(theme_cluster_df, by = "cluster")

  doc_theme_scores <- doc_theme_shares %>%
    arrange(file_name, desc(cluster == own_cluster), desc(chunk_share), cluster) %>%
    group_by(file_name) %>%
    summarise(
      main_theme = theme[1],
      best_cluster = cluster[1],
      theme_strength_percent = round(100 * chunk_share[1], 0),
      secondary_themes = paste(theme[-1][chunk_share[-1] >= params$scout_doc_secondary_theme_min_share], collapse = "; "),
      .groups = "drop"
    ) %>%
    mutate(score_method = "document_cluster")
  list(theme_cluster_df = theme_cluster_df, doc_theme_shares = doc_theme_shares, doc_theme_scores = doc_theme_scores)
}

#' One row per retained PDF with theme, tone and document type
#' @noRd
build_scout_doc_results <- function(metadata_df, doc_theme_scores, params){
  doc_results_df <- metadata_df %>%
    select(file_name, label, used_ocr, from_cache, n_chars, file_path, text) %>%
    left_join(doc_theme_scores, by = "file_name") %>%
    mutate(tone = map_chr(text, classify_tone, params = params))

  # Document type from the keyword lexicon (full text).
  doc_type_assignments <- purrr::map_dfr(doc_results_df$text, classify_doc_type, params = params)

  doc_results_df <- bind_cols(
    doc_results_df,
    doc_type_assignments
  ) %>%
    select(
      file_name,
      label,
      tone,
      main_theme,
      theme_strength_percent,
      secondary_themes,
      document_type,
      document_type_score,
      score_method,
      used_ocr,
      from_cache,
      n_chars,
      file_path,
      text
    )
  doc_results_df
}

#' Draft codebook list for review and step 04
#'
#' Built only from this run's discoveries, never from prior config themes or
#' reading_types.
#' @return List ready for `yaml::write_yaml()`.
#' @noRd
build_scout_draft_codebook <- function(theme_outline_df, doc_type_df, params){
  scout_themes <- list()
  for(i in seq_len(nrow(theme_outline_df))){
    theme_name <- theme_outline_df$theme[i]
    subtheme_terms <- theme_outline_df$subthemes[[i]]
  
    subtheme_terms <- subtheme_terms %>%
      as.character() %>%
      stringr::str_squish()
  
    subtheme_terms <- subtheme_terms[!is.na(subtheme_terms) & nzchar(subtheme_terms)]
  
    scout_themes[[theme_name]] <- unique(subtheme_terms)
  }

  # reading_types = the top document types, each with its lexicon keywords.
  scout_reading_types <- list()
  for(type_name in doc_type_df$document_type){
    if(type_name %in% names(params$scout_document_type_lexicon)){
      scout_reading_types[[type_name]] <- params$scout_document_type_lexicon[[type_name]]
    } else {
      scout_reading_types[[type_name]] <- c(str_to_lower(type_name))
    }
  }

  scout_config <- list(
    project_name = paste0(params$project_name, "_SCOUT_Draft"),
    seed = params$seed,
    pdf_root_dir = params$pdf_root,
    ocr_fallback_threshold = params$ocr_threshold,
    embedding_model = params$embedding_model,
    embedding_batch_size = params$embedding_batch_size,
    themes = scout_themes,
    reading_types = scout_reading_types,
    files = list(),
    scout_generated_at = as.character(Sys.time()),
    scout_note = "Candidate SCOUT codebook generated without using prior config themes or reading_types. Human review recommended. To use reviewed themes, put them under themes: in your settings file (the `config` argument of run_pipeline()) or pass them as `themes =`, and start a new run; step 01 then scores the readings against them."
  )
  scout_config
}

#' Run step 01: find PDFs, cluster them into themes, write the audits, the report
#' and the draft codebook
#'
#' Everything is written under `<run folder>/01_scout/`. In supplied-theme mode the
#' researcher's themes are scored instead and the function returns after that.
#'
#' @details Called by [run_pipeline()], which creates the run folder, writes the run's
#' config and runs each step in its own R process. It is not meant to be called directly: it
#' needs the run folder (see [run_dir()]) and the embedding model. See the package vignette
#' for an end-to-end run.
#'
#' @param settings Named list of the step 01 settings (`SCOUT_SETTINGS`).
#' @return `NULL`, invisibly.
#' @examples
#' \dontrun{
#' # Needs the embedding model; runs step 01 of a run folder.
#' run_pipeline(input = "pdfs", output_dir = "runs", steps = "01")
#' }
#' @export
run_scout_corpus_orientation <- function(settings){
  out_path <- scout_out_path
  report_file <- out_path("scout/02_scout_corpus_orientation_report.pdf")
  codebook_file <- out_path("yaml/02_scout_draft_codebook.yaml")
  params <- resolve_scout_params(check_scout_settings(settings))
  # Authors found by intake (step 00) never name a theme.
  params$intake_author_words <- intake_author_words(run_path("00_intake", "audit", "Pipeline_00_results.csv"))
  params$subtheme_key_cache <- scout_subtheme_key_cache()
  params$term_evidence_cache <- scout_term_evidence_cache()
  params$naming_text_cache <- scout_naming_text_cache()
  set.seed(params$seed)

  if(!requireNamespace("sbert", quietly = TRUE)){
    stop("Package sbert is required (install.packages(\"sbert\")); building its dependency tok needs a Rust toolchain.", call. = FALSE)
  }
  if(!onnxr::onnx_is_installed()){
    stop("ONNX Runtime is not installed. Run sbert::install_runtime(cuda = FALSE) once.", call. = FALSE)
  }

  dirs <- c(
    run_path("cache", "text"),
    run_path("cache", "metadata"),
    out_path("csv"),
    out_path("logs"),
    out_path("yaml"),
    out_path("scout")
  )

  walk(dirs, dir_create)

  pdf_files <- fs::dir_ls(
    path = params$pdf_root,
    recurse = TRUE,
    regexp = "\\.pdf$"
  ) |> drop_skipped_pdfs()

  cat("\n====================================\n")
  cat("SCOUT PDF FILES DISCOVERED:", length(pdf_files), "\n")
  cat("====================================\n")

  if(length(pdf_files) == 0){
    stop(glue("No PDFs found under pdf_root_dir: {params$pdf_root}"))
  }
  # Steps 06 and 08 need at least 3 documents; stop here, before the slow work.
  if(length(pdf_files) < MIN_DOCUMENTS){
    stop(glue("Found {length(pdf_files)} PDF(s) under pdf_root_dir ({params$pdf_root}); the pipeline needs at least {MIN_DOCUMENTS} documents."))
  }

  if (params$scout_theme_mode == "supplied" && anyDuplicated(basename(pdf_files)))
    stop("Supplied-theme analysis requires unique PDF basenames across lesson folders.")
  t_run <- proc.time()[["elapsed"]]
  .timing$run <- list()
  extractions <- timed("text_extraction", lapply(pdf_files, scout_extract_text_with_ocr, params = params), into = "run")

  # Repeated boilerplate: the flag set comes from every document's body as the existing cuts leave
  # it, and is saved so steps 06 and 08 cut the same text. Always written, empty when there is
  # nothing to flag, so a missing file in step 06 or 08 means step 01 did not run the detector.
  if(params$segment_body && params$detect_boilerplate){
    bp_flags <- bp_scan(vapply(extractions, function(x)
      segment_body_text(x$text, phrases = params$publisher_phrases)$body, character(1)))
    bp_write_flags(bp_flags, boilerplate_flags_path())
    if(length(extractions) < .BP_MIN_DOCS){
      alert_add("01", "note", "Boilerplate detector inactive", c(
        paste0("The corpus has ", length(extractions), " documents; the detector needs at least ", .BP_MIN_DOCS, "."),
        "Repeated cover and wrapper text is not cut. The theme-name guard still rejects phrases that sit at document edges."))
    }
  }
  meta <- build_scout_metadata(pdf_files, extractions, params)
  metadata_all <- meta$metadata_all
  metadata_df <- meta$metadata_df
  boilerplate_audit <- meta$boilerplate_audit

  cat("\nDocuments retained after minimum character filter:", nrow(metadata_df), "\n")

  # The theme-name guard reads the analysed bodies as the keyphrase tokenizer sees them.
  edge_doc_texts <- if(params$detect_boilerplate) bp_norm_letters(metadata_df$phrase_text) else NULL

  # Speaker-turn transcripts, found structurally by analysis_body().
  transcript_files <- metadata_df$file_name[metadata_df$is_transcript]

  if(nrow(metadata_df) == 0){
    stop("No documents retained after text extraction. Check OCR and SCOUT_MIN_CHARS.")
  }
  # Step 08 stops below 3 retained documents; stop here instead of after steps 06 and 07.
  if(nrow(metadata_df) < MIN_DOCUMENTS){
    stop(glue("Only {nrow(metadata_df)} document(s) kept at least {params$scout_min_chars} characters of text; the pipeline needs at least {MIN_DOCUMENTS}. Check the PDFs, OCR and scout_min_chars."))
  }

  write_csv(
    metadata_df %>% select(-text),
    out_path("csv/SCOUT_Metadata.csv")
  )

  # One row per PDF: where the body starts and ends in cache/text and which
  # detector decided.
  write_csv(
    metadata_all %>%
      transmute(file_name, n_chars, body_start, body_end, start_detector, end_detector,
                header_chars_removed, speaker_chars_removed, phrase_chars_removed, boilerplate_chars_removed, is_transcript, body_chars = nchar(phrase_text),
                removed_pct = round(100 * (1 - body_chars / n_chars), 1)),
    out_path("csv/SCOUT_Segmentation_Audit.csv")
  )

  if(params$segment_body && params$detect_boilerplate){
    write_csv(
      if(nrow(boilerplate_audit)) boilerplate_audit else tibble::tibble(
        file_name = character(), where = character(), first_token = integer(), n_words = integer(),
        n_chars = integer(), text = character(), docs_with_sequence = integer()),
      out_path("csv/SCOUT_Boilerplate_Audit.csv"))
    alert_add("01", "note", "Repeated boilerplate removed",
              bp_alert_details(boilerplate_audit, nrow(metadata_all), sum(nchar(metadata_all$phrase_text))))
  }

  built <- build_scout_chunks(metadata_df, params)
  chunks_df <- built$chunks_df
  write_csv(built$dropped, out_path("csv/SCOUT_Chunks_Dropped.csv"))
  cat("\nChunks created:", nrow(chunks_df), "\n")

  write_csv(
    chunks_df %>% select(file_name, label, chunk_id, chunk_global_id, chunk_chars, document_chunk_count),
    out_path("csv/SCOUT_Chunks_Metadata.csv")
  )

  cat("\n====================================\n")
  cat("LOADING SENTENCE MODEL FOR SCOUT:\n")
  cat(params$embedding_model, "\n")
  cat("====================================\n")

  # TUNING: hard-coded ONNX Runtime thread count ("auto" = performance cores).
  model <- sbert::load_model(params$embedding_model, threads = "auto")

  # ============================================================
  # EMBED CHUNKS AND DOCUMENTS
  # ============================================================

  cat("\n====================================\n")
  cat("EMBEDDING FULL-TEXT CHUNKS\n")
  cat("====================================\n")

  chunk_embeddings <- timed("chunk_embedding", encode_texts_cached(
    chunks_df$chunk_text,
    params$embedding_batch_size, params = params, model = model
  ), into = "run")

  # Separate branch: no k-means and no discovery-mode governance are applied
  # to researcher-supplied themes.
  if (params$scout_theme_mode == "supplied") {
    supplied_scored <- run_supplied_scout(metadata_all, chunks_df, chunk_embeddings, function(...) scout_encode_texts(..., params = params, model = model),
      params$supplied_themes, params$supplied_gates, out_path(), function(...) classify_doc_type(..., params = params), function(...) classify_tone(..., params = params),
      params$seed, params$scout_document_type_lexicon, params$embedding_model)
    dominant <- dominant_theme(supplied_scored$assignments)
    if (!is.null(dominant)) alert_add("01", "note", "One supplied theme holds most firm assignments", c(
      sprintf("\"%s\" has %d of %d firm assignments.", dominant$theme, dominant$n, dominant$of),
      "Either the corpus is mostly about it or its description is broad enough to attract readings that fit other themes.",
      "Write narrow, concrete descriptions and keywords (see README, supplied-theme mode), then rerun step 01 and read SCOUT_Supplied_Evidence.csv."))
    write_effective_config(out_path("logs/01_effective_config.yaml"), "01_scout_corpus_orientation.R")
    alert_add("01", "note", "Supplied-theme analysis completed", c(
      "Weak or ambiguous readings remain Unassigned; scores are not confidence probabilities.",
      "Inspect 01_scout/csv/SCOUT_Supplied_Evidence.csv and SCOUT_Supplied_Theme_Scores.csv."))
    return(invisible(NULL))
  }

  cat("\n====================================\n")
  cat("DISCOVERING BIG-ROCK THEMES\n")
  cat("====================================\n")

  # The document is the unit: PDFs are clustered on their mean chunk embedding and each
  # chunk takes its PDF's cluster. `chunk_lean` is the cluster centre the chunk itself is
  # closest to; it gives the secondary themes of a PDF.
  # A theme under scout_theme_min_documents PDFs is folded into its nearest neighbour.
  # TUNING: fixed k-means settings (KMEANS_NSTART, KMEANS_ITER_MAX in R/document_clusters.R) and
  # top 50 keyphrases per cluster.
  set.seed(params$seed)
  doc_emb <- document_embeddings(chunk_embeddings, chunks_df$file_name)

  # scout_num_themes: auto. Each k from scout_num_themes_min to scout_num_themes_max is
  # scored on the PDF clustering and one is chosen (R/choose_num_themes.R); the selection
  # file records every k tried and the tier used. The effective config records the chosen k.
  # TUNING: scout_num_themes_ari_floor (default 0.6, uncalibrated); the remaining selection
  # constants (silhouette margin, seeds, resamples, fallback k) are fixed conventions above.
  if(params$scout_num_themes_auto){
    # Coherence rule: words of each PDF's body text, in the row order of doc_emb.
    coherence_tokens <- if(params$scout_num_themes_coherence_on)
      document_tokens(metadata_df$phrase_text[match(rownames(doc_emb), metadata_df$file_name)]) else NULL
    num_themes_selection <- timed("num_themes_selection", choose_num_themes(
      doc_emb, k_min = params$scout_num_themes_min, k_max = params$scout_num_themes_max, default = SCOUT_NUM_THEMES_FALLBACK,
      min_docs = params$scout_theme_min_documents, ari_floor = params$scout_num_themes_ari_floor, sil_margin = SCOUT_NUM_THEMES_SIL_MARGIN, base_seed = params$seed,
      n_seeds = SCOUT_NUM_THEMES_SELECTION_SEEDS, n_resamples = SCOUT_NUM_THEMES_SELECTION_RESAMPLES,
      resample_fraction = SCOUT_NUM_THEMES_SELECTION_RESAMPLE_FRACTION,
      doc_tokens = coherence_tokens, stop_words = params$scout_stop_words,
      min_coherence = if(params$scout_num_themes_coherence_on) params$scout_num_themes_min_coherence else NULL
    ), into = "run")
    write_csv(
      cbind(num_themes_selection$scores, tier = num_themes_selection$tier),
      out_path("csv/SCOUT_Num_Themes_Selection.csv")
    )
    params$scout_num_themes <- as.integer(num_themes_selection$chosen)
    record_cfg("scout_num_themes", params$scout_num_themes, "auto_selection")
    cat("Number of themes chosen:", params$scout_num_themes, "(", num_themes_selection$tier, ")\n")
    if(num_themes_selection$tier %in% c("selection_failed", "no_coherent_k")){
      alert_add("01", "note", "Number of themes: selection did not confirm a k, default used",
                c(paste("Reason:", num_themes_selection$reason), paste("Themes requested:", params$scout_num_themes)))
    }
  }

  doc_clusters <- cluster_documents(
    doc_emb,
    k = params$scout_num_themes,
    min_docs = params$scout_theme_min_documents
  )
  write_csv(
    tibble::as_tibble(doc_clusters$folded) %>% rename(file_name = file, from_cluster = from, to_cluster = to),
    out_path("csv/SCOUT_Folded_Documents.csv")
  )

  # Stability of this partition: the same clustering under other seeds and on random subsets
  # of the PDFs (R/cluster_stability.R). Uses its own random streams, so nothing downstream moves.
  stability <- timed("stability_initial", cluster_stability(
    doc_emb, doc_clusters$cluster, k = params$scout_num_themes, min_docs = params$scout_theme_min_documents,
    base_seed = params$seed, n_seeds = params$scout_stability_seeds, n_resamples = params$scout_stability_resamples,
    resample_fraction = params$scout_stability_fraction
  ), into = "run")
  num_themes_tier <- if(params$scout_num_themes_auto) num_themes_selection$tier else "fixed"
  num_themes_requested <- params$scout_num_themes

  # Merging diffuse themes. A theme whose PDFs share no keyphrase that names it (its name
  # fell back to words) is tried inside its nearest neighbour (cosine of the centres). The
  # merge is kept only if the merged theme earns a phrase name (its subthemes are then scored
  # on the merged cluster). Smallest theme first, one merge at a time, until no trial succeeds.
  # Every trial is recorded.
  timing_take()
  themes <- timed("initial_naming", name_all_themes(doc_clusters$cluster, doc_emb = doc_emb, chunks_df = chunks_df, chunk_embeddings = chunk_embeddings, transcript_files = transcript_files, edge_doc_texts = edge_doc_texts, model = model, params = params), into = "run")
  initial_naming_parts <- timing_take()
  origin <- doc_clusters$cluster
  origin_names <- themes$naming$names
  merged <- timed("merge_trials", merge_diffuse_themes(themes, doc_emb, chunks_df, chunk_embeddings, transcript_files, edge_doc_texts, model, params), into = "run")
  # Only the naming passes read it, and the (file, term) table in it is large.
  params$naming_text_cache <- NULL
  themes <- timed("report_terms", add_report_terms(merged$themes, params), into = "run")
  merge_log <- merged$merge_log
  write_csv(
    if(length(merge_log)) dplyr::bind_rows(merge_log) else tibble::tibble(
      absorbed_theme = character(), into_theme = character(), absorbed_documents = integer(),
      into_documents = integer(), centre_similarity = numeric(), merged_name = character(),
      absorbed_share_using_name = numeric(), accepted = logical(), reason = character()),
    out_path("csv/SCOUT_Theme_Merges.csv")
  )

  # Stability of the final themes. Without an accepted merge the final themes are the clusters
  # measured above. With one, the pre-merge numbers are kept in their own file and the stability
  # files describe the final grouping: each re-made cluster takes the final theme most of its
  # PDFs belong to (R/cluster_stability.R).
  merges_accepted <- if(length(merge_log)) sum(vapply(merge_log, function(m) isTRUE(m$accepted), logical(1))) else 0L
  if(merges_accepted > 0){
    write_csv(stability$summary, out_path("csv/SCOUT_Cluster_Stability_Pre_Merge.csv"))
    stability <- timed("stability_final", cluster_stability(
      doc_emb, doc_clusters$cluster, k = num_themes_requested, min_docs = params$scout_theme_min_documents,
      base_seed = params$seed, n_seeds = params$scout_stability_seeds, n_resamples = params$scout_stability_resamples,
      resample_fraction = params$scout_stability_fraction, final = themes$cluster_of_doc
    ), into = "run")
    final_names <- themes$naming$names
    write_csv(
      tibble::tibble(
        origin_cluster = origin_names$cluster, origin_name = origin_names$label,
        label_source = origin_names$source,
        n_documents = as.integer(table(factor(origin, levels = origin_names$cluster))),
        final_theme = final_names$label[match(
          vapply(origin_names$cluster, function(g) themes$cluster_of_doc[names(origin)[origin == g][1]], numeric(1)),
          final_names$cluster)],
        documents = vapply(origin_names$cluster, function(g) paste(sort(names(origin)[origin == g]), collapse = "; "), character(1))
      ),
      out_path("csv/SCOUT_Pre_Merge_Clusters.csv")
    )
  }
  write_csv(stability$summary, out_path("csv/SCOUT_Cluster_Stability.csv"))
  write_csv(stability$documents, out_path("csv/SCOUT_Document_Stability.csv"))

  # Review flags. They check how reproducible the grouping is and whether the run fell back;
  # they do not show that a theme is valid.
  flagged <- build_scout_run_flags(stability, themes, num_themes_tier, num_themes_requested, merges_accepted)
  run_flags <- flagged$flags
  write_csv(run_flags, out_path("csv/SCOUT_Run_Flags.csv"))
  run_flag_lines <- flagged$lines
  if(nrow(run_flags)){
    alert_add("01", "note", "Review flags on the themes", paste0(run_flags$flag, ": ", run_flags$detail))
  }

  chunks_df <- themes$chunks_df
  cluster_terms <- themes$cluster_terms
  # Keyphrases that are person names (written capitalised wherever they occur) never become subthemes.
  cap_pairs <- capitalised_pair_table(chunks_df$chunk_text)
  is_cap_name <- phrase_capitalised_share(cluster_terms$term, cap_pairs) >= NAME_CAP_DROP_SHARE
  kept_attrs <- attributes(cluster_terms)[c("funnel", "stop_end_rejected")]
  cluster_terms <- cluster_terms[!is_cap_name, ]
  attributes(cluster_terms)[names(kept_attrs)] <- kept_attrs
  protected_cluster_terms <- themes$protected
  cluster_naming <- themes$naming
  write_csv(cluster_naming$candidates, out_path("csv/SCOUT_Name_Candidates.csv"))
  if(!is.null(cluster_naming$edge_audit)){
    write_csv(cluster_naming$edge_audit, out_path("csv/SCOUT_Phrase_Edge_Rejections.csv"))
    alert_add("01", "note", "Theme phrase rejected as cover or running text",
              edge_alert_details(cluster_naming$edge_audit))
  }
  doc_clusters$cluster <- themes$cluster_of_doc
  doc_clusters$centers <- themes$centers
  params$scout_num_themes <- length(unique(doc_clusters$cluster))
  write_csv(cluster_terms, out_path("csv/SCOUT_Candidate_Keyphrases.csv"))
  write_csv(attr(cluster_terms, "funnel"), out_path("csv/SCOUT_Mining_Funnel.csv"))
  write_csv(attr(cluster_terms, "stop_end_rejected"), out_path("csv/SCOUT_Mining_Stop_End_Rejected.csv"))
  readr::write_csv(protected_cluster_terms, out_path("csv/SCOUT_Protected_Domain_Phrases.csv"))

  write_csv(
    bind_rows(
      cluster_naming$terms %>% group_by(cluster) %>% slice_head(n = 20) %>% ungroup() %>% mutate(kind = "word"),
      cluster_naming$bigram_terms %>% group_by(cluster) %>% slice_head(n = 20) %>% ungroup() %>% mutate(kind = "word_pair")
    ),
    out_path("csv/SCOUT_Cluster_LogOdds_Terms.csv")
  )
  write_csv(cluster_naming$proper_words, out_path("csv/SCOUT_Proper_Noun_Words.csv"))
  write_csv(
    cluster_naming$representative %>%
      mutate(chunk_text = stringr::str_trunc(stringr::str_squish(chunk_text), 700)) %>%
      select(cluster, file_name, similarity, chunk_text),
    out_path("csv/SCOUT_Cluster_Representative_Chunks.csv")
  )

  # First-cycle codes (close to the evidence), kept separate from the second-cycle themes.
  first_cycle_codes_tbl <- build_first_cycle_codes(
    cluster_terms = cluster_terms,
    protected_cluster_terms = protected_cluster_terms,
    chunks_df = chunks_df, params = params
  )

  # Log-odds words and word pairs join the cluster term table, so the support and
  # repair checks that read it (label_doc_support) know them.
  log_odds_cluster_terms <- bind_rows(
    cluster_naming$bigram_terms %>% mutate(term_type = "log_odds_pair"),
    cluster_naming$terms %>% mutate(term_type = "log_odds_word")
  ) %>%
    filter(z > 0) %>%
    group_by(cluster, term_type) %>%
    slice_head(n = LOG_ODDS_TOP_TERMS) %>%
    ungroup() %>%
    transmute(cluster, term, score = rank_score, count = n_cluster, doc_support = n_docs, term_type)
  log_odds_cluster_terms <- log_odds_cluster_terms %>%
    filter(phrase_capitalised_share(term, cap_pairs) < NAME_CAP_DROP_SHARE)
  cluster_terms <- bind_rows(cluster_terms, log_odds_cluster_terms)
  term_tables <- scout_term_tables(cluster_terms, protected_cluster_terms, log_odds_cluster_terms)

  cluster_summary <- chunks_df %>%
    group_by(cluster) %>%
    summarise(
      n_chunks = n(),
      n_documents = n_distinct(file_name),
      .groups = "drop"
    ) %>%
    arrange(desc(n_documents), desc(n_chunks))

  cluster_order <- cluster_summary$cluster

  cluster_profiles <- build_scout_cluster_profiles(cluster_order, protected_cluster_terms, first_cycle_codes_tbl, cluster_terms, log_odds_cluster_terms, params)

  theme_outline_df <- build_scout_fallback_outline(cluster_order, protected_cluster_terms, cluster_terms, cluster_naming, params)

  # Repair duplicate, numbered, or weak main-theme labels before document assignment.
  theme_outline_df <- repair_whole_outline(theme_outline_df, cluster_profiles, params = params)

  theme_outline_df <- theme_outline_df %>%
    mutate(theme_number = row_number())

  # Remove weak or redundant subthemes, suppress duplicates of main themes,
  # and backfill from keyphrases.
  theme_outline_df <- theme_outline_df %>%
    left_join(cluster_profiles %>% select(cluster, quality_keyphrases = keyphrases), by = "cluster") %>%
    mutate(
      theme = purrr::map_chr(theme, sanitize_label, fallback = "Researcher Review Theme", params = params),
      subthemes = purrr::map2(subthemes, quality_keyphrases, sanitize_subthemes, params = params)
    ) %>%
    select(-quality_keyphrases)

  theme_outline_df <- refine_theme_outline(theme_outline_df, cluster_profiles, params = params)

  # Page 1 governance (deterministic); the
  # result is frozen as the codebook for Page 2 assignment.
  final_governance <- final_outline_governance(theme_outline_df, cluster_profiles, params = params, term_tables = term_tables)
  theme_outline_df <- final_governance$outline
  # The governance cleaning drops one-word subthemes; a theme left with the review placeholder gets its scored ones back.
  theme_outline_df <- fill_placeholder_subthemes(theme_outline_df, cluster_naming$subthemes, params)
  # A name built from log-odds words (or the deterministic fallback) is a weaker pointer than a keyphrase name.
  theme_outline_df <- theme_outline_df %>%
    mutate(name_confidence = ifelse(label_source %in% c("words", "similarity", "thin_phrase", "deterministic_fallback"), "low", "normal"))
  final_outline_quality_audit <- final_governance$audit

  write_csv(
    theme_outline_df %>% mutate(subthemes = map_chr(subthemes, ~ paste(.x, collapse = "; "))),
    out_path("csv/SCOUT_Theme_Outline.csv")
  )

  # Audit: check whether any subthemes still duplicate main themes or parent labels.
  subtheme_quality_audit <- theme_outline_df %>%
    tidyr::unnest_longer(subthemes, values_to = "subtheme") %>%
    mutate(
      redundant_with_parent = purrr::map2_lgl(subtheme, theme, ~ is_redundant_subtheme(.x, .y, theme_outline_df$theme, params = params)),
      low_value = purrr::map_lgl(subtheme, is_low_value_concept, params = params),
      bad_candidate = purrr::map_lgl(subtheme, is_bad_candidate_term, params = params)
    )
  write_csv(subtheme_quality_audit, out_path("csv/SCOUT_Subtheme_Quality_Audit.csv"))

  if(isTRUE(params$scout_export_final_outline_audit)){
    write_csv(final_outline_quality_audit, out_path("csv/SCOUT_Final_Outline_Quality_Audit.csv"))
  }

  # Audit exports tracing first-cycle codes -> second-cycle themes -> final governance.
  export_method_audits(
    outline = theme_outline_df,
    cluster_profiles = cluster_profiles,
    first_cycle_codes = first_cycle_codes_tbl,
    total_documents = nrow(metadata_df), params = params, term_tables = term_tables
  )

  cat("\n====================================\n")
  cat("ASSIGNING DOCUMENTS TO FINAL PAGE 1 THEMES\n")
  cat("====================================\n")

  # One theme row per cluster (a cluster can carry only one final theme).
  assigned <- build_scout_doc_assignment(chunks_df, theme_outline_df, params)
  theme_cluster_df <- assigned$theme_cluster_df
  doc_theme_shares <- assigned$doc_theme_shares
  doc_theme_scores <- assigned$doc_theme_scores

  # The centres step 07 ranks each PDF's quotes against: the PDF's theme centre (the
  # final cluster centre of its theme) and, for a PDF without a theme, its own centre.
  doc_centre_files <- sort(unique(chunks_df$file_name))
  theme_centres <- matrix(NA_real_, nrow = length(doc_centre_files), ncol = ncol(doc_emb),
                          dimnames = list(doc_centre_files, NULL))
  theme_centres[match(doc_theme_scores$file_name, doc_centre_files), ] <-
    doc_clusters$centers[doc_theme_scores$best_cluster, , drop = FALSE]
  write_document_centres(out_path("scout/document_centres.rds"), theme_centres,
                         doc_emb[doc_centre_files, , drop = FALSE])

  if(isTRUE(params$scout_export_doc_theme_score_matrix)){
    readr::write_csv(
      tidyr::expand_grid(file_name = metadata_df$file_name, theme = theme_cluster_df$theme) %>%
        left_join(
          doc_theme_shares %>% select(file_name, theme, chunk_share),
          by = c("file_name", "theme")
        ) %>%
        mutate(chunk_share = round(coalesce(chunk_share, 0), 3)),
      out_path("csv/SCOUT_Document_Theme_Share_Matrix.csv")
    )
  }

  doc_results_df <- build_scout_doc_results(metadata_df, doc_theme_scores, params)

  write_csv(
    doc_results_df %>% select(-text),
    out_path("csv/SCOUT_Document_Reconnaissance.csv")
  )

  # ============================================================
  # PREMISE PROBES (optional second view)
  # ============================================================

  if(params$scout_premise_probes_enabled){
    premise_probes <- read_premise_probes(shipped_path(params$scout_premise_probe_file))
    write_csv(
      score_premise_probes(
        chunks_df, chunk_embeddings, premise_probes,
        scout_encode_texts(premise_probes$text, params = params, model = model), top_k = params$scout_premise_probe_top_chunks
      ) %>% mutate(score = round(score, 4), z = round(z, 3)),
      out_path("csv/SCOUT_Premise_Probe_Scores.csv")
    )
  }

  # ============================================================
  # DOCUMENT TYPE MAP
  # ============================================================

  doc_type_df <- doc_results_df %>%
    count(document_type, sort = TRUE, name = "n_documents") %>%
    slice_head(n = params$scout_doc_type_top_n)

  write_csv(
    doc_type_df,
    out_path("csv/SCOUT_Document_Type_Map.csv")
  )

  scout_config <- build_scout_draft_codebook(theme_outline_df, doc_type_df, params)
  yaml::write_yaml(scout_config, codebook_file)

  render_scout_pdf(
    theme_outline_df = theme_outline_df,
    doc_type_df = doc_type_df,
    doc_results_df = doc_results_df,
    output_file = report_file,
    flag_lines = run_flag_lines,
    params = params
  )

  # ============================================================
  # CONSOLE SUMMARY
  # ============================================================

  cat("\n====================================\n")
  cat("SCOUT THEME OUTLINE\n")
  cat("====================================\n")
  print(
    theme_outline_df %>%
      mutate(subthemes = map_chr(subthemes, ~ paste(.x, collapse = "; "))) %>%
      select(theme_number, theme, name_confidence, subthemes)
  )

  cat("\n====================================\n")
  cat("SCOUT DOCUMENT TYPE MAP\n")
  cat("====================================\n")
  print(doc_type_df)

  cat("\n====================================\n")
  cat("SCOUT DOCUMENT RECONNAISSANCE SAMPLE\n")
  cat("====================================\n")
  print(
    doc_results_df %>%
      select(file_name, tone, main_theme, theme_strength_percent, document_type) %>%
      arrange(file_name) %>%
      slice_head(n = 20)
  )

  cat("\n====================================\n")
  cat("SCOUT DONE\n")
  cat("====================================\n")

  write_effective_config(out_path("logs/01_effective_config.yaml"), "01_scout_corpus_orientation.R")
  # run_pipeline() folds this file into run_info.yaml and removes it.
  run_seconds <- .timing$run
  trials <- merged$trial_timings
  yaml::write_yaml(list(
    stage_seconds = lapply(run_seconds, round, 2),
    total_seconds = round(proc.time()[["elapsed"]] - t_run, 2),
    initial_naming_parts = initial_naming_parts,
    merge_trials = list(
      n_trials = length(trials), n_accepted = merges_accepted,
      naming_seconds = round(sum(vapply(trials, function(x) x$naming_seconds, numeric(1))), 2),
      coverage_seconds = round(sum(vapply(trials, function(x) x$coverage_seconds, numeric(1))), 2),
      trials = trials)
  ), run_path("step_01_timings.yaml"))
  invisible(NULL)
}
