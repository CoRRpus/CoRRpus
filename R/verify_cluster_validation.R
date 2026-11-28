# ============================================================
# R/verify_cluster_validation.R
# Step 08 (independent cluster check): do the raw PDFs form meaningful topic
# clusters on their own, without themes or assignments from steps 01-07?
#
# One call does the work, run_verify_cluster_validation(); the script
# 08_verify_cluster_validation.R loads the config and calls it.
#
# Stages (in run order; one PDF = one document = one item):
#   1. Read text from each PDF (OCR if text is sparse), strip download and
#      copyright residue, drop very short documents.
#   2. Embed each document (average of overlapping word-window embeddings).
#   3. Build a PCA space for clustering and a separate 2-D UMAP for plots.
#   4. Run HDBSCAN at three resolutions (macro, meso, micro) and label each
#      cluster from its own most distinctive terms.
#   5. Name the plot axes only if the terms at each end clearly differ.
#   6. Write CSVs and plots, then (only afterwards) compare clusters to the
#      06 reading-map themes and write the independence log.
#
# Independence rule: themes, reading types, 06/07 assignments, quotes and
# earlier cluster labels never feed the clustering. This step takes no `themes`,
# `reading_types` or `files`; step 06's CSV is read only in stage 6.
#
# Layout:
#   settings               VERIFY_SETTINGS, check_verify_settings(),
#                          resolve_verify_params() (everything the functions
#                          below read is in one list, `params`), verify_paths()
#   run_verify_cluster_validation()   file access and the main flow
#   the rest               helpers that take tables and `params` (no globals
#                          other than the fixed conventions below)
# ============================================================

# Flattens a YAML value (list or vector) to trimmed, non-empty strings.
normalize_yaml_vector <- function(x){
  if(is.null(x)){
    return(character(0))
  }
  if(is.list(x) && is.null(names(x))){
    x <- unlist(x, use.names = FALSE)
  }
  if(is.list(x) && !is.null(names(x))){
    x <- unlist(x, use.names = FALSE)
  }
  x <- as.character(x)
  x <- x[!is.na(x)]
  x <- stringr::str_squish(x)
  x[nzchar(x)]
}

# ============================================================
# FIXED CONVENTIONS (not settings: nothing here is swept or exposed in the YAML)
# Values that shape labels, term rows or audit CSVs. The PCA dimensions also
# move cluster membership (6 and 25 against 12: ARI 0.41 to 0.58 on 4 corpora),
# and no criterion picks them, so they are fixed.
# ============================================================

# Documents with fewer analysis characters are dropped; also the floor for the
# bibliographic-strip fallback.
VERIFY_MIN_CHARS <- 300L
# Text cut per document for labeling (changes some labels, not clusters).
VERIFY_LABEL_MAX_CHARS_PER_DOC <- 12000L
# Longest term and terms kept per cluster (term rows and, rarely, a label).
VERIFY_MAX_NGRAM <- 4L
VERIFY_TOP_TERMS_PER_CLUSTER <- 30L
# PCA dimensions of the clustering space.
VERIFY_CLUSTER_PCA_DIMENSIONS <- 12L
# Dimensions of the UMAP plot space.
VERIFY_PLOT_UMAP_DIMENSIONS <- 2L
# Memory cap: step 08 embeds at most this many windows per batch (part of the
# embedding cache key).
VERIFY_MAX_EMBEDDING_BATCH <- 4L
# Micro clusters smaller than this need a strong term to get a label
# (changes some labels, not clusters).
VERIFY_MICRO_CLUSTER_LABEL_MIN_N <- 3L
# Terms shown in the top_terms column of cluster_summary.
CLUSTER_SUMMARY_TOP_TERMS <- 12L
# Prior-theme audit (audit CSVs only, no effect on clustering): themes kept per
# cluster, clusters kept per theme, decimals of the adjusted Rand index.
AUDIT_THEMES_PER_CLUSTER <- 5L
AUDIT_CLUSTERS_PER_THEME <- 3L
AUDIT_ARI_DIGITS <- 3L

# ============================================================
# SETTINGS
# ============================================================

# Top-level settings run_verify_cluster_validation() needs from the step-08
# config; each must be present. The stop-word file (stop_words_file) and the
# course's extra words (extra_stop_words) are settings like the rest. The artifact
# list and the org patterns are read through the `get` argument, by the keys step 01
# uses (scout_artifact_stoplist, scout_org_entity_patterns).
VERIFY_SETTINGS <- c(
  "project_name", "seed", "pdf_root_dir", "ocr_fallback_threshold",
  "stop_words_file", "extra_stop_words",
  "embedding_model", "embedding_batch_size", "embedding_chunk_words", "embedding_chunk_overlap",
  "verify_representative_docs_per_cluster", "verify_embedding_cache_dir",
  "verify_umap_n_neighbors", "verify_umap_min_dist", "verify_umap_metric",
  "verify_stability_enabled",
  "verify_macro_min_cluster_size", "verify_meso_min_cluster_size", "verify_micro_min_cluster_size",
  "verify_axis_pole_percent", "verify_axis_top_terms", "verify_axis_label_confidence_required",
  "verify_max_cluster_labels", "verify_max_label_chars", "verify_cluster_enclosure",
  "verify_micro_cluster_require_strong_label",
  "verify_compare_to_prior_assignments", "verify_prior_assignment_csv", "verify_primary_solution_id",
  "verify_figure_width", "verify_figure_height", "output_dpi",
  "on_missing_prior_assignments", "on_metric_error", "on_pdf_text_error"
)

#' Check the step-08 settings
#'
#' @param settings List with the keys in VERIFY_SETTINGS.
#' @return `settings`, with the three failover settings validated
#'   (`on_missing_prior_assignments` "skip"/"stop", `on_metric_error` "na"/"stop",
#'   `on_pdf_text_error` "ocr"/"stop").
#' @noRd
check_verify_settings <- function(settings){
  missing <- setdiff(VERIFY_SETTINGS, names(settings))
  if(length(missing) > 0){
    stop("Step 08 settings missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  settings$on_missing_prior_assignments <- check_failover_setting(
    "on_missing_prior_assignments", settings$on_missing_prior_assignments, c("skip", "stop"))
  settings$on_metric_error <- check_failover_setting(
    "on_metric_error", settings$on_metric_error, c("na", "stop"))
  settings$on_pdf_text_error <- check_failover_setting(
    "on_pdf_text_error", settings$on_pdf_text_error, c("ocr", "stop"))
  settings
}

#' Output paths of step 08
#'
#' Everything this step writes goes under `<run folder>/08_verify/`.
#'
#' @return A named list of paths (needs the run folder, see `run_path()`).
#' @noRd
verify_paths <- function(){
  out <- function(...) run_path("08_verify", ...)
  list(
    dirs = c(out("csv"), out("figures"), out("logs")),
    document_metadata = out("csv/08_verify_document_metadata.csv"),
    all_assignments = out("csv/08_verify_all_resolution_assignments.csv"),
    cluster_summary = out("csv/08_verify_cluster_summary.csv"),
    cluster_terms = out("csv/08_verify_cluster_terms.csv"),
    representatives = out("csv/08_verify_cluster_representatives.csv"),
    validation_metrics = out("csv/08_verify_validation_metrics.csv"),
    axis_audit = out("csv/08_verify_axis_interpretation_audit.csv"),
    prior_theme_audit = out("csv/08_verify_prior_theme_audit.csv"),
    prior_theme_summary = out("csv/08_verify_prior_theme_summary.csv"),
    prior_theme_agreement = out("csv/08_verify_prior_theme_agreement.csv"),
    prior_theme_validation_matrix = out("csv/08_verify_prior_theme_validation_matrix.csv"),
    resolution_ladder = out("csv/08_verify_resolution_ladder_summary.csv"),
    stability = out("csv/08_verify_stability_summary.csv"),
    independence_log = out("logs/08_verify_independence_audit.txt"),
    effective_config = out("logs/08_effective_config.yaml"),
    figure_pdf = out("figures/08_verify_independent_cluster_map.pdf"),
    figure_png = out("figures/08_verify_independent_cluster_map.png"),
    macro_figure_pdf = out("figures/08_verify_macro_cluster_map.pdf"),
    macro_figure_png = out("figures/08_verify_macro_cluster_map.png"),
    meso_figure_pdf = out("figures/08_verify_meso_cluster_map.pdf"),
    meso_figure_png = out("figures/08_verify_meso_cluster_map.png"),
    micro_figure_pdf = out("figures/08_verify_micro_cluster_map.pdf"),
    micro_figure_png = out("figures/08_verify_micro_cluster_map.png")
  )
}

#' Resolve the step-08 settings into one list
#'
#' Converts the types, builds the stop-word and artifact lists, and records the
#' resolved prior-assignment path in the effective config. The result, `params`,
#' is the only configuration the functions below read. `author_phrases` and
#' `author_tokens` start empty and are filled by `add_author_terms()` once the
#' documents are read; `embedding_lib_version` is set by the runner.
#'
#' @param settings Checked settings (see `check_verify_settings()`).
#' @param get Function that returns the value of a config key; used for the
#'   artifact and regex lists. Defaults to `get_cfg()` (the run's config).
#' @return A list of resolved parameters.
#' @noRd
resolve_verify_params <- function(settings, get = get_cfg){
  prior_csv <- settings$verify_prior_assignment_csv
  # "auto" means this run's step 06 assignments; the resolved path is what gets logged.
  if(identical(prior_csv, "auto")){
    prior_csv <- record_cfg("verify_prior_assignment_csv",
      run_path("06_map", "csv", "06_slrme_reading_map.csv"), "yaml")
  }

  imported_stoplist <- normalize_yaml_vector(get("scout_artifact_stoplist"))
  imported_regex <- normalize_yaml_vector(get("scout_org_entity_patterns"))
  stop_list <- load_stop_words(settings$stop_words_file, settings$extra_stop_words)

  list(
    project_name = settings$project_name,
    seed = as.integer(settings$seed),
    pdf_root = settings$pdf_root_dir,
    ocr_threshold = as.integer(settings$ocr_fallback_threshold),
    embedding_model = settings$embedding_model,
    embedding_batch_size = min(as.integer(settings$embedding_batch_size), VERIFY_MAX_EMBEDDING_BATCH),
    embedding_cache_dir = as.character(settings$verify_embedding_cache_dir),
    embedding_lib_version = NA_character_,
    window_words = as.integer(settings$embedding_chunk_words),
    window_overlap = as.integer(settings$embedding_chunk_overlap),
    representative_docs_per_cluster = as.integer(settings$verify_representative_docs_per_cluster),
    umap_n_neighbors = settings$verify_umap_n_neighbors,
    umap_min_dist = as.numeric(settings$verify_umap_min_dist),
    umap_metric = settings$verify_umap_metric,
    stability_enabled = isTRUE(settings$verify_stability_enabled),
    macro_min_cluster_size = settings$verify_macro_min_cluster_size,
    meso_min_cluster_size = settings$verify_meso_min_cluster_size,
    micro_min_cluster_size = settings$verify_micro_min_cluster_size,
    axis_pole_percent = as.numeric(settings$verify_axis_pole_percent),
    axis_top_terms = as.integer(settings$verify_axis_top_terms),
    axis_label_confidence_required = settings$verify_axis_label_confidence_required,
    max_cluster_labels = as.integer(settings$verify_max_cluster_labels),
    max_label_chars = as.integer(settings$verify_max_label_chars),
    cluster_enclosure = settings$verify_cluster_enclosure,
    micro_require_strong_label = isTRUE(settings$verify_micro_cluster_require_strong_label),
    compare_to_prior = isTRUE(settings$verify_compare_to_prior_assignments),
    prior_assignment_csv = prior_csv,
    primary_solution_id = settings$verify_primary_solution_id,
    figure_width = as.numeric(settings$verify_figure_width),
    figure_height = as.numeric(settings$verify_figure_height),
    output_dpi = as.integer(settings$output_dpi),
    on_missing_prior = settings$on_missing_prior_assignments,
    on_metric_error = settings$on_metric_error,
    on_pdf_text_error = settings$on_pdf_text_error,
    stop_words = stop_list,
    artifact_stoplist = make_artifact_stoplist(imported_stoplist),
    artifact_regex = imported_regex,
    author_phrases = character(0),
    author_tokens = character(0),
    config_file = run_path("config", "execution_config.yaml"),
    text_cache_dir = run_path("cache", "text"),
    paths = verify_paths()
  )
}

#' Add the author names found in file names to `params`
#'
#' Author names (tokens of 3+ letters, minus a few function words) raise a
#' term's artifact risk so they stay out of labels.
#'
#' @param params From `resolve_verify_params()`.
#' @param author_parts Author part of each document's file name.
#' @return `params` with `author_phrases` and `author_tokens` set.
#' @noRd
add_author_terms <- function(params, author_parts){
  phrases <- author_parts %>% normalize_phrase() %>% unique()
  phrases <- phrases[nzchar(phrases)]
  tokens <- phrases %>% stringr::str_split("\\s+") %>% unlist(use.names = FALSE) %>% unique()
  tokens <- setdiff(tokens[nchar(tokens) >= 3], c("and", "the", "for", "with", "from"))
  params$author_phrases <- phrases
  params$author_tokens <- tokens
  params
}

# Stops with a one-line install command when a needed package is missing.
check_verify_packages <- function(){
  required <- c(
    "tidyverse", "tidytext", "pdftools", "yaml", "sbert", "dbscan",
    "cluster", "uwot", "glue", "fs", "ggrepel", "scales"
  )
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if(length(missing) > 0){
    stop(
      paste0(
        "Missing R package(s): ", paste(missing, collapse = ", "),
        "\nInstall with: install.packages(c(", paste(sprintf('"%s"', missing), collapse = ", "), "))"
      )
    )
  }
  invisible(TRUE)
}

# Fields of one document taken from its file name (no file access).
file_name_fields <- function(file_name){
  year_label <- extract_year_label(clean_stem(file_name))
  tibble(
    short_name = tools::file_path_sans_ext(file_name),
    label = infer_short_cite_from_filename(file_name),
    author_part = infer_author_part_from_filename(file_name),
    year_label = year_label,
    year = parse_numeric_year(year_label),
    file_key = normalize_file_key(file_name)
  )
}

# ============================================================
# BASIC HELPERS
# ============================================================

normalize_phrase <- function(x){
  x %>%
    stringr::str_to_lower() %>%
    stringr::str_replace_all("[^a-z0-9 ]+", " ") %>%
    stringr::str_replace_all("\\s+", " ") %>%
    stringr::str_squish()
}

clean_stem <- function(file_path){
  file_path %>%
    basename() %>%
    tools::file_path_sans_ext() %>%
    stringr::str_replace_all("[_]+", " ") %>%
    stringr::str_replace_all("\\s+", " ") %>%
    stringr::str_squish()
}

extract_year_label <- function(text){
  if(is.null(text) || is.na(text) || !nzchar(text)){
    return("n.d.")
  }
  nd <- stringr::str_detect(text, regex("\\bn\\.?d\\.?\\b", ignore_case = TRUE))
  if(nd){
    return("n.d.")
  }
  year <- stringr::str_extract(text, "(?<![0-9])(1[5-9]|20)\\d{2}(?![0-9])")
  if(is.na(year)){ "n.d." } else { year }
}

# Author part of a file name (text before the year; else first three words).
# Used for short citations and to keep author names out of labels.
infer_author_part_from_filename <- function(file_name){
  stem <- clean_stem(file_name)
  year_label <- extract_year_label(stem)
  if(!is.na(year_label) && year_label != "n.d."){
    author_part <- stringr::str_split(stem, paste0("(?<![0-9])", year_label, "(?![0-9])"), n = 2)[[1]][1]
  } else {
    author_part <- stringr::str_replace(stem, regex("\\bn\\.?d\\.?\\b.*$", ignore_case = TRUE), "")
  }
  author_part <- author_part %>%
    stringr::str_replace_all("[^A-Za-z0-9& ]+", " ") %>%
    stringr::str_replace_all("\\s+", " ") %>%
    stringr::str_squish()
  if(is.na(author_part) || !nzchar(author_part)){
    author_part <- stem %>%
      stringr::str_split("\\s+") %>%
      unlist() %>%
      head(3) %>%
      paste(collapse = " ")
  }
  author_part
}

# "Author (Year)" built from the file name.
infer_short_cite_from_filename <- function(file_name){
  author_part <- infer_author_part_from_filename(file_name)
  year_label <- extract_year_label(clean_stem(file_name))
  if(year_label != "n.d."){
    suffix <- stringr::str_match(clean_stem(file_name), paste0("(?<![0-9])", year_label, "([a-z])(?![A-Za-z0-9])"))[, 2]
    if(!is.na(suffix)) year_label <- paste0(year_label, suffix)
  }
  author_part <- author_part %>%
    stringr::str_replace(regex("\\bet al\\b", ignore_case = TRUE), "et al.") %>%
    stringr::str_replace(regex("\\band\\b", ignore_case = TRUE), "and")
  paste0(author_part, " (", year_label, ")")
}

truncate_label <- function(x, max_chars){
  x <- as.character(x)
  ifelse(nchar(x) <= max_chars, x, paste0(substr(x, 1, max_chars - 1), "\u2026"))
}

normalize_matrix_rows <- function(mat){
  mat <- as.matrix(mat)
  row_norms <- sqrt(rowSums(mat^2))
  row_norms[row_norms == 0] <- 1
  mat / row_norms
}

cosine_to_centroid <- function(mat, centroid){
  mat <- normalize_matrix_rows(mat)
  centroid <- as.numeric(centroid)
  centroid_norm <- sqrt(sum(centroid^2))
  if(centroid_norm == 0){ centroid_norm <- 1 }
  centroid <- centroid / centroid_norm
  as.numeric(mat %*% centroid)
}



# ============================================================
# BODY-ZONE TEXT HYGIENE
# ============================================================

# Strips download/copyright residue and page/ISBN citations. The reference
# list is already cut by the shared body segmentation (analysis_body).
# Returns the original text if cleaning leaves < VERIFY_MIN_CHARS.
strip_bibliographic_zones <- function(text){
  text <- clean_text(text)
  if(!nzchar(text)){ return(text) }

  original <- text

  # TUNING: residue patterns removed (download notices, rights statements,
  # URLs, DOIs, database names).
  text <- text %>%
    stringr::str_replace_all(regex("this content downloaded from[^.]{0,250}", ignore_case = TRUE), " ") %>%
    stringr::str_replace_all(regex("all rights reserved[^.]{0,250}", ignore_case = TRUE), " ") %>%
    stringr::str_replace_all(regex("copyright[^.]{0,250}", ignore_case = TRUE), " ") %>%
    stringr::str_replace_all(regex("https?://\\S+", ignore_case = TRUE), " ") %>%
    stringr::str_replace_all(regex("www\\.\\S+", ignore_case = TRUE), " ") %>%
    stringr::str_replace_all(regex("doi[: ]\\s*\\S+", ignore_case = TRUE), " ") %>%
    stringr::str_replace_all(regex("jstor|proquest|umi dissertation|university microfilms", ignore_case = TRUE), " ")

  # TUNING: page/volume/issue numbers and ISBNs removed; ordinary years are kept.
  text <- text %>%
    stringr::str_replace_all("\\b(pp?\\.?|vol\\.?|no\\.?)\\s*\\d+([:-]\\d+)?", " ") %>%
    stringr::str_replace_all("\\bISBN\\s*[:0-9Xx -]+", " ") %>%
    clean_text()

  if(nchar(text) < VERIFY_MIN_CHARS){ original } else { text }
}

# ============================================================
# TEXT EXTRACTION AND DOCUMENT EMBEDDINGS
# ============================================================

# Text of one PDF through the run's shared text cache (extract_text_cached in
# R/utils.R); PDFs yielding fewer than params$ocr_threshold characters are re-read with OCR.
extract_text_with_ocr <- function(pdf_path, params){
  extract_text_cached(pdf_path, "08", params$on_pdf_text_error, params$ocr_threshold)
}

# Splits a document into overlapping word windows (short documents stay whole).
split_document_windows <- function(text, params){
  split_text_windows(text, params$window_words, params$window_overlap)
}

# Embeds texts in batches on the CPU; one row per text.
encode_texts <- function(model, texts, batch_size){
  if(length(texts) == 0){ return(matrix(numeric(0), nrow = 0)) }
  batches <- split(texts, ceiling(seq_along(texts) / batch_size))
  encoded <- purrr::map(seq_along(batches), function(b){
    if(b == 1 || b %% 10 == 0 || b == length(batches)){
      progress_item(b, length(batches), "embedding batch")
    }
    sbert::encode(batches[[b]], model = model, batch_size = as.integer(batch_size))
  })
  do.call(rbind, encoded)
}

# One row per embedding window of each document (the texts that get embedded).
make_window_table <- function(metadata_df, params){
  metadata_df %>%
    mutate(document_windows = purrr::map(analysis_text, split_document_windows, params = params)) %>%
    select(doc_id, file_name, document_windows) %>%
    tidyr::unnest_longer(document_windows, values_to = "window_text", indices_to = "window_id") %>%
    filter(!is.na(window_text), nchar(window_text) > 0)
}

verify_embedding_cache_file <- function(window_df, params){
  embedding_cache_file(
    window_df$window_text, params$embedding_batch_size, params$embedding_model,
    params$embedding_lib_version,
    params$embedding_cache_dir, "verify_window_embeddings"
  )
}

# True when the project-level cache already holds this corpus's embeddings.
verify_embeddings_cached <- function(metadata_df, params){
  f <- verify_embedding_cache_file(make_window_table(metadata_df, params = params), params = params)
  !is.na(f) && file.exists(f)
}

# One embedding per document: the average of its window embeddings, scaled to
# unit length. The window embeddings come through the project-level cache.
build_document_embeddings <- function(metadata_df, model, params){
  window_df <- make_window_table(metadata_df, params = params)

  if(nrow(window_df) == 0){
    stop("No embedding windows produced. Check text extraction and minimum character settings.")
  }

  cat("\n====================================\n")
  cat("BUILDING DOCUMENT-LEVEL EMBEDDINGS\n")
  cat("====================================\n")
  cat("Documents:", nrow(metadata_df), "\n")
  cat("Internal embedding windows:", nrow(window_df), "\n")
  cat("Analytic item count remains documents only:", nrow(metadata_df), "\n")

  window_embeddings <- encode_with_embedding_cache(
    window_df$window_text, params$embedding_batch_size, params$embedding_model,
    params$embedding_lib_version,
    params$embedding_cache_dir, "verify_window_embeddings",
    function(x, bs) encode_texts(model = model, texts = x, batch_size = bs)
  )

  document_embeddings <- purrr::map(metadata_df$doc_id, function(id){
    idx <- which(window_df$doc_id == id)
    if(length(idx) == 0){ rep(0, ncol(window_embeddings)) } else { colMeans(window_embeddings[idx, , drop = FALSE]) }
  }) %>% do.call(rbind, .)

  normalize_matrix_rows(document_embeddings)
}

# ============================================================
# TERM EXTRACTION AND LABELING
# ============================================================

# Normalized artifact stoplist: lower case, punctuation removed, no empty entries.
make_artifact_stoplist <- function(imported_stoplist){
  out <- unique(
    stringr::str_to_lower(as.character(imported_stoplist)) %>%
      stringr::str_replace_all("[^a-z0-9 ]+", " ") %>%
      stringr::str_replace_all("\\s+", " ") %>%
      stringr::str_squish()
  )
  out[nzchar(out)]
}
empty_terms_tbl <- function(){
  tibble(
    group = character(), term = character(), n_words = integer(), n = integer(), doc_support = integer(),
    tf = numeric(), idf = numeric(), tf_idf = numeric(), phrase_bonus = numeric(), support_bonus = numeric(),
    artifact_risk = numeric(),
    score = numeric(), term_source = character()
  )
}

# Normalizes an n-gram; drops "et al" and possessive "s".
clean_term <- function(x){
  x %>%
    normalize_phrase() %>%
    stringr::str_replace_all("\\b(et|al)\\b", " ") %>%
    stringr::str_replace_all("\\b([a-z]{3,})\\s+s\\b", "\\1") %>%
    stringr::str_replace_all("\\s+", " ") %>%
    stringr::str_squish()
}

# TUNING: words that raise a term's artifact risk (publisher/institution
# words, and generic words such as "study" or "chapter").
publisher_tokens <- c(
  "press", "publisher", "publishers", "publication", "association", "journal", "proquest", "umi", "jstor",
  "university", "college", "institute", "department", "library", "archive", "review", "quarterly", "monograph"
)

generic_lead_tokens <- c(
  "analysis", "study", "studies", "review", "article", "book", "chapter", "preface", "introduction", "abstract",
  "conclusion", "background", "method", "methods", "results", "discussion", "volume", "issue", "essay", "apology"
)

# Junk score from 0 (clean) to 1 for each term: digits, years, publisher or
# generic words, author names, very short words. Works on a whole vector; the weights are added in a fixed order.
# TUNING: fixed, not settings. Risk weight added for each warning sign. Sweeps at low and high values
# on the test corpora changed no cluster label; the digit, mostly_digits and generic_first weights
# changed one or two top terms.
VERIFY_TERM_RISK_WEIGHTS <- list(
  digit = 0.45,
  mostly_digits = 0.45,
  year = 0.60,
  publisher_token = 0.45,
  generic_first = 0.25,
  generic_last = 0.20,
  author_phrase = 0.75,
  author_only = 0.65,
  author_short = 0.35,
  short_single = 0.50
)
# Candidate phrase score: tf-idf score minus this weight x artifact risk.
VERIFY_PHRASE_RISK_WEIGHT <- 0.20
term_artifact_risk <- function(term, params){
  tn <- normalize_phrase(term)
  n <- length(tn)
  out <- rep(1, n)
  idx <- which(nzchar(tn))
  if(length(idx) == 0){ return(out) }
  t_i <- tn[idx]
  toks <- stringr::str_split(t_i, "\\s+")
  tok_all <- unlist(toks, use.names = FALSE)
  tok_id <- rep(seq_along(toks), lengths(toks))
  keep <- nzchar(tok_all)
  tok_all <- tok_all[keep]; tok_id <- tok_id[keep]
  m <- length(t_i)
  n_tok <- tabulate(tok_id, nbins = m)
  first_pos <- match(seq_len(m), tok_id)
  last_pos <- length(tok_id) + 1L - match(seq_len(m), rev(tok_id))
  first_tok <- tok_all[first_pos]
  last_tok <- tok_all[last_pos]
  any_in <- function(set) seq_len(m) %in% tok_id[tok_all %in% set]
  n_in <- function(set) tabulate(tok_id[tok_all %in% set], nbins = m)

  w <- VERIFY_TERM_RISK_WEIGHTS
  risk <- numeric(m)
  digit_chars <- stringr::str_count(t_i, "\\d")
  alpha_chars <- stringr::str_count(t_i, "[a-z]")
  risk <- risk + w$digit * (digit_chars > 0)
  risk <- risk + w$mostly_digits * (digit_chars >= alpha_chars & digit_chars > 0)
  risk <- risk + w$year * stringr::str_detect(t_i, "\\b(19|20)\\d{2}\\b")
  risk <- risk + w$publisher_token * any_in(publisher_tokens)
  risk <- risk + w$generic_first * (first_tok %in% generic_lead_tokens)
  risk <- risk + w$generic_last * (n_tok > 1 & last_tok %in% generic_lead_tokens)
  if(length(params$author_phrases) > 0){ risk <- risk + w$author_phrase * (t_i %in% params$author_phrases) }
  if(length(params$author_tokens) > 0){
    k <- n_in(params$author_tokens)
    risk <- risk + w$author_only * (k == n_tok)
    risk <- risk + w$author_short * (k > 0 & n_tok <= 2)
  }
  risk <- risk + w$short_single * (n_tok == 1 & nchar(first_tok) <= 2)
  out[idx] <- ifelse(n_tok == 0, 1, pmin(1, risk))
  out
}

# TRUE for terms allowed as label candidates. Stop/artifact-list hits, numbers, years, one-letter tokens, and phrases that
# start or end with a stop word are rejected.
# TUNING: terms with artifact risk >= 0.95 are rejected.
is_valid_term_vector <- function(terms, params){
  terms <- as.character(terms)
  u <- unique(terms)
  res <- rep(NA, length(u))
  res[is.na(u) | !nzchar(u)] <- FALSE
  und <- function() which(is.na(res))
  i <- und(); res[i[u[i] %in% params$artifact_stoplist]] <- FALSE
  for(p in params$artifact_regex){
    i <- und()
    res[i[stringr::str_detect(u[i], stringr::regex(p, ignore_case = TRUE))]] <- FALSE
  }
  i <- und(); res[i[stringr::str_detect(u[i], "^\\d+$")]] <- FALSE
  i <- und(); res[i[stringr::str_detect(u[i], "\\b(19|20)\\d{2}\\b")]] <- FALSE
  i <- und(); res[i[term_artifact_risk(u[i], params = params) >= 0.95]] <- FALSE
  i <- und()
  if(length(i) > 0){
    toks <- stringr::str_split(u[i], "\\s+")
    tok_all <- unlist(toks, use.names = FALSE)
    tok_id <- rep(seq_along(toks), lengths(toks))
    keep <- nzchar(tok_all); tok_all <- tok_all[keep]; tok_id <- tok_id[keep]
    m <- length(i)
    n_tok <- tabulate(tok_id, nbins = m)
    first_pos <- match(seq_len(m), tok_id)
    last_pos <- length(tok_id) + 1L - match(seq_len(m), rev(tok_id))
    first_tok <- tok_all[first_pos]; last_tok <- tok_all[last_pos]
    is_stop <- tok_all %in% params$stop_words
    short_n <- tabulate(tok_id[nchar(tok_all) < 2], nbins = m)
    stop_n <- tabulate(tok_id[is_stop], nbins = m)
    non_stop <- n_tok - stop_n
    v <- rep(TRUE, m)
    v[n_tok == 0] <- FALSE
    v[short_n > 0] <- FALSE
    v[n_tok > 0 & stop_n == n_tok] <- FALSE
    one <- n_tok == 1 & v
    v[one] <- !(first_tok[one] %in% params$stop_words) & nchar(first_tok[one]) >= 2
    multi <- n_tok > 1 & v
    v[multi & (first_tok %in% params$stop_words | last_tok %in% params$stop_words)] <- FALSE
    v[multi & v] <- non_stop[multi & v] > 0
    res[i] <- v
  }
  res[match(terms, u)]
}

# Top terms per group (a cluster or an axis end): 1- to max_ngram-word
# phrases ranked by TF-IDF across groups.
extract_terms_by_group <- function(df, group_col, text_col, top_n = 30, max_ngram = 4, params){
  if(nrow(df) == 0 || !group_col %in% names(df) || !text_col %in% names(df)){ return(empty_terms_tbl()) }

  work <- df %>%
    transmute(group = as.character(.data[[group_col]]), file_name = .data$file_name, text = as.character(.data[[text_col]])) %>%
    filter(!is.na(group), nzchar(group), !is.na(text), nzchar(text))

  if(nrow(work) == 0){ return(empty_terms_tbl()) }

  all_terms <- purrr::map_dfr(seq_len(max_ngram), function(n_gram){
    terms_n <- work %>%
      tidytext::unnest_tokens(term, text, token = "ngrams", n = n_gram) %>%
      mutate(term = clean_term(term), n_words = stringr::str_count(term, "\\S+")) %>%
      filter(is_valid_term_vector(term, params = params)) %>%
      group_by(group, term, n_words) %>%
      summarise(n = n(), doc_support = n_distinct(file_name), .groups = "drop")
    progress_tick(n_gram, max_ngram, "term extraction, n-gram order")
    terms_n
  })

  if(nrow(all_terms) == 0){ return(empty_terms_tbl()) }

  grouped_terms <- all_terms %>%
    group_by(group, term, n_words) %>%
    summarise(n = sum(n), doc_support = sum(doc_support), .groups = "drop")

  if(dplyr::n_distinct(grouped_terms$group) > 1){
    grouped_terms <- grouped_terms %>% tidytext::bind_tf_idf(term, group, n)
  } else {
    grouped_terms <- grouped_terms %>% group_by(group) %>% mutate(tf = n / sum(n), idf = 1, tf_idf = tf) %>% ungroup()
  }

  # TUNING: score = (TF-IDF x phrase-length bonus + 0.03 x log1p(doc support))
  # - VERIFY_PHRASE_RISK_WEIGHT x artifact risk.
  grouped_terms %>%
    mutate(
      phrase_bonus = case_when(n_words >= 3 ~ 1.35, n_words == 2 ~ 1.18, TRUE ~ 1.00),
      support_bonus = log1p(doc_support),
      artifact_risk = term_artifact_risk(term, params = params),
      score = (as.numeric(tf_idf) * phrase_bonus + 0.03 * support_bonus) - VERIFY_PHRASE_RISK_WEIGHT * artifact_risk,
      term_source = "tfidf_ngram"
    ) %>%
    filter(score > 0) %>%
    group_by(group) %>%
    arrange(desc(score), artifact_risk, desc(doc_support), desc(n), .by_group = TRUE) %>%
    slice_head(n = top_n) %>%
    ungroup()
}

# TRUE if a label's artifact risk is low enough.
# TUNING: risk cut-offs 0.20 (strict, used for axis labels) and 0.55 (normal).
label_is_safe <- function(label, strict = FALSE, params){
  label_norm <- normalize_phrase(label)
  if(!nzchar(label_norm)){ return(FALSE) }
  risk <- term_artifact_risk(label_norm, params = params)
  threshold <- if(strict) 0.20 else 0.55
  risk <= threshold
}

# Best safe term from a ranked term table as a label, else the fallback.
# Used for the two ends of each plot axis.
label_from_terms_df <- function(terms_df, fallback = "Unlabeled Cluster", params){
  if(is.null(terms_df) || nrow(terms_df) == 0){ return(fallback) }
  candidates <- terms_df %>%
    mutate(
      display_term = stringr::str_to_title(term),
      safe_label = purrr::map_lgl(display_term, label_is_safe, params = params, strict = FALSE),
      n_words = stringr::str_count(normalize_phrase(display_term), "\\S+")
    ) %>%
    filter(safe_label) %>%
    arrange(desc(score), artifact_risk, desc(doc_support), desc(n_words))

  if(nrow(candidates) == 0){ return(fallback) }
  truncate_label(candidates$display_term[1], params$max_label_chars)
}

# One label per cluster from its best safe term not already used by another
# cluster; small micro clusters need a strong term. Repeats get the cluster ID.
# TUNING: a strong term has artifact risk <= 0.25 and 2+ words.
make_unique_cluster_labels <- function(cluster_ids, cluster_sizes, cluster_terms, solution_id, params){
  used <- character(0)
  labels <- purrr::map2_chr(cluster_ids, cluster_sizes, function(cid, csize){
    terms_df <- cluster_terms %>% filter(group == cid) %>% arrange(desc(score), artifact_risk)
    strict_micro <- params$micro_require_strong_label && solution_id == "micro"

    candidates <- terms_df %>%
      mutate(
        display_term = stringr::str_to_title(term),
        norm_display = normalize_phrase(display_term),
        safe_label = purrr::map_lgl(display_term, label_is_safe, params = params, strict = FALSE),
        n_words = stringr::str_count(norm_display, "\\S+")
      ) %>%
      filter(safe_label, !(norm_display %in% used)) %>%
      arrange(desc(score), artifact_risk, desc(doc_support), desc(n_words))

    if(strict_micro && csize < VERIFY_MICRO_CLUSTER_LABEL_MIN_N){
      candidates <- candidates %>% filter(artifact_risk <= 0.25 & n_words >= 2)
    }

    label <- if(nrow(candidates) > 0){
      candidates$display_term[1]
    } else {
      fallback <- if(solution_id == "micro" && csize < VERIFY_MICRO_CLUSTER_LABEL_MIN_N){ "Unlabeled Micro-Cluster" } else { "Unlabeled Cluster" }
      fallback
    }

    norm_label <- normalize_phrase(label)
    if(norm_label %in% used && label != "Unlabeled Micro-Cluster"){
      label <- paste(label, cid)
      norm_label <- normalize_phrase(label)
    }
    used <<- c(used, norm_label)
    truncate_label(label, params$max_label_chars)
  })

  tibble(cluster_id = cluster_ids, cluster_label = labels)
}

# ============================================================
# UMAP, PCA, HDBSCAN, AND VALIDATION HELPERS
# ============================================================

# TUNING: "auto" UMAP neighbours = 2 x sqrt(documents), kept within 2-50.
resolve_umap_neighbors <- function(n_docs, params){
  if(identical(params$umap_n_neighbors, "auto")){
    return(as.integer(max(2, min(50, floor(sqrt(n_docs) * 2), n_docs - 1))))
  }
  as.integer(max(2, min(as.integer(params$umap_n_neighbors), n_docs - 1)))
}

# TUNING: "auto" smallest cluster = 6% (macro), 3% (meso) or 1% (micro) of
# documents, capped at 80/50/40 and at least 3/3/2.
resolve_solution_min_cluster_size <- function(n_docs, solution_id, value){
  if(!identical(value, "auto")){
    return(as.integer(max(2, min(as.integer(value), n_docs))))
  }
  auto <- switch(
    solution_id,
    macro = max(3, min(80, ceiling(n_docs * 0.06))),
    meso = max(3, min(50, ceiling(n_docs * 0.03))),
    micro = max(2, min(40, ceiling(n_docs * 0.01))),
    max(2, min(40, ceiling(n_docs * 0.01)))
  )
  as.integer(max(2, min(auto, n_docs)))
}

# Levels with the same smallest cluster size give the same partition, so a level
# that repeats a coarser level's size is listed with `same_as` set and not built.
build_resolution_ladder <- function(n_docs, params){
  ladder <- tibble(
    solution_id = c("macro", "meso", "micro"),
    solution_label = c("Macro", "Meso", "Micro"),
    cluster_prefix = c("MA", "ME", "MI"),
    min_cluster_size = c(
      resolve_solution_min_cluster_size(n_docs, "macro", params$macro_min_cluster_size),
      resolve_solution_min_cluster_size(n_docs, "meso", params$meso_min_cluster_size),
      resolve_solution_min_cluster_size(n_docs, "micro", params$micro_min_cluster_size)
    )
  )
  ladder$same_as <- ladder$solution_id[match(ladder$min_cluster_size, ladder$min_cluster_size)]
  ladder$same_as[ladder$same_as == ladder$solution_id] <- NA_character_
  ladder
}

# Clustering space: PCA scores of the document embeddings, rows scaled to unit length.
build_cluster_space_pca <- function(embeddings){
  n_docs <- nrow(embeddings)
  max_dims <- max(2, min(VERIFY_CLUSTER_PCA_DIMENSIONS, n_docs - 1, ncol(embeddings)))
  pca <- stats::prcomp(embeddings, center = TRUE, scale. = FALSE, rank. = max_dims)
  scores <- pca$x[, seq_len(max_dims), drop = FALSE]
  normalize_matrix_rows(scores)
}

run_umap <- function(embeddings, n_components, n_neighbors, params){
  set.seed(params$seed)
  uwot::umap(
    as.matrix(embeddings),
    n_neighbors = as.integer(n_neighbors),
    n_components = as.integer(n_components),
    min_dist = params$umap_min_dist,
    metric = params$umap_metric,
    ret_model = FALSE,
    verbose = FALSE
  )
}

run_hdbscan <- function(cluster_space, min_cluster_size){
  x <- as.matrix(cluster_space)
  storage.mode(x) <- "double"

  if(any(!is.finite(x))){
    stop("Cluster space contains NA/NaN/Inf values. Cannot run independent clustering.")
  }

  # dbscan::hdbscan takes only minPts, which is set from min_cluster_size.
  effective_min_pts <- as.integer(max(2, min(min_cluster_size, nrow(x) - 1)))
  cat("Cluster backend: R dbscan::hdbscan; effective minPts:", effective_min_pts, "\n")
  start_time <- Sys.time()
  obj <- dbscan::hdbscan(x, minPts = effective_min_pts)
  elapsed <- round(as.numeric(difftime(Sys.time(), start_time, units = "secs")), 2)
  cat("HDBSCAN elapsed seconds:", elapsed, "\n")

  raw <- as.integer(obj$cluster)
  raw <- ifelse(raw <= 0, -1L, raw)

  probabilities <- if(!is.null(obj$membership_prob)){
    as.numeric(obj$membership_prob)
  } else {
    ifelse(raw >= 0, 1, 0)
  }

  outlier_scores <- if(!is.null(obj$outlier_scores)){
    as.numeric(obj$outlier_scores)
  } else {
    rep(NA_real_, length(raw))
  }

  return(list(
    labels_ = raw,
    probabilities_ = probabilities,
    outlier_scores_ = outlier_scores,
    backend = "r_dbscan"
  ))
}

safe_silhouette <- function(cluster_space, raw_labels, params){
  keep <- raw_labels >= 0
  kept_labels <- raw_labels[keep]
  if(sum(keep) < 3 || dplyr::n_distinct(kept_labels) < 2){ return(NA_real_) }
  tryCatch({
    sil <- cluster::silhouette(kept_labels, stats::dist(cluster_space[keep, , drop = FALSE]))
    mean(sil[, "sil_width"])
  }, error = function(e){
    failover_event("08", "on_metric_error", params$on_metric_error,
                   "Silhouette score failed; recorded as NA", conditionMessage(e))
    NA_real_
  })
}

# ============================================================
# STABILITY AND SOLUTION BUILDING
# ============================================================

cluster_lookup_from_labels <- function(raw_labels, cluster_prefix){
  raw <- tibble(raw_label = sort(unique(raw_labels[raw_labels >= 0])))
  if(nrow(raw) == 0){
    return(tibble(raw_label = integer(), cluster_n = integer(), cluster_id = character()))
  }
  sizes <- tibble(raw_label = raw_labels) %>% filter(raw_label >= 0) %>% count(raw_label, name = "cluster_n")
  raw %>%
    left_join(sizes, by = "raw_label") %>%
    arrange(desc(cluster_n), raw_label) %>%
    mutate(cluster_id = paste0(cluster_prefix, row_number()))
}

# Optional (verify_stability_enabled): re-clusters with varied min_cluster_size
# and scores each cluster by the largest share of its documents kept together.
# TUNING: variants at 0.75x, 1x and 1.25x min_cluster_size.
compute_stability_summary <- function(baseline_assignments, cluster_space, min_cluster_size, solution_id, params){
  if(!isTRUE(params$stability_enabled)){
    return(tibble(solution_id = character(), cluster_id = character(), stability_mean = numeric(), stability_min = numeric(), stability_variants = integer()))
  }

  base_clusters <- baseline_assignments %>% filter(!is_noise) %>% distinct(cluster_id)
  if(nrow(base_clusters) == 0){
    return(tibble(solution_id = character(), cluster_id = character(), stability_mean = numeric(), stability_min = numeric(), stability_variants = integer()))
  }

  variants <- unique(as.integer(pmax(2, round(min_cluster_size * c(0.75, 1.00, 1.25)))))
  variant_labels <- purrr::map(variants, function(mcs){
    result <- run_hdbscan(cluster_space, min_cluster_size = mcs)
    as.integer(result$labels_)
  })

  purrr::map_dfr(base_clusters$cluster_id, function(cid){
    idx <- which(baseline_assignments$cluster_id == cid)
    scores <- purrr::map_dbl(variant_labels, function(vlab){
      local <- vlab[idx]
      if(length(local) == 0){ return(NA_real_) }
      tab <- table(local, useNA = "no")
      if(length(tab) == 0){ return(NA_real_) }
      as.numeric(max(tab)) / length(local)
    })
    tibble(
      solution_id = solution_id,
      cluster_id = cid,
      stability_mean = mean(scores, na.rm = TRUE),
      stability_min = min(scores, na.rm = TRUE),
      stability_variants = length(scores)
    )
  })
}

# Runs one resolution: clusters, labels, top terms, representative documents,
# metrics and optional stability.
build_solution <- function(solution_row, metadata_df, document_embeddings, cluster_space, plot_space, params){
  solution_id <- solution_row$solution_id
  solution_label <- solution_row$solution_label
  cluster_prefix <- solution_row$cluster_prefix
  min_cluster_size <- as.integer(solution_row$min_cluster_size)

  cat("\n====================================\n")
  cat("RUNNING ", toupper(solution_id), " HDBSCAN\n", sep = "")
  cat("====================================\n")
  cat("min_cluster_size:", min_cluster_size, "\n")

  hdbscan_result <- run_hdbscan(cluster_space, min_cluster_size)
  raw_labels <- as.integer(hdbscan_result$labels_)
  probabilities <- as.numeric(hdbscan_result$probabilities_)
  outlier_scores <- as.numeric(hdbscan_result$outlier_scores_)

  cluster_lookup <- cluster_lookup_from_labels(raw_labels, cluster_prefix)

  assignments <- metadata_df %>%
    mutate(
      solution_id = solution_id,
      solution_label = solution_label,
      umap_x = plot_space[, 1],
      umap_y = plot_space[, 2],
      raw_hdbscan_label = raw_labels,
      hdbscan_probability = probabilities,
      hdbscan_outlier_score = outlier_scores,
      is_noise = raw_hdbscan_label < 0
    ) %>%
    left_join(cluster_lookup, by = c("raw_hdbscan_label" = "raw_label")) %>%
    mutate(
      cluster_id = dplyr::case_when(is_noise ~ "Noise", TRUE ~ cluster_id),
      cluster_n = dplyr::case_when(is_noise ~ sum(is_noise), TRUE ~ cluster_n),
      cluster_sort = dplyr::case_when(is_noise ~ Inf, TRUE ~ as.numeric(stringr::str_extract(cluster_id, "\\d+")))
    )

  cluster_terms <- extract_terms_by_group(assignments %>% filter(!is_noise), "cluster_id", "label_text", VERIFY_TOP_TERMS_PER_CLUSTER, VERIFY_MAX_NGRAM, params = params)

  cluster_labels_df <- if(nrow(cluster_lookup) > 0){
    make_unique_cluster_labels(cluster_lookup$cluster_id, cluster_lookup$cluster_n, cluster_terms, solution_id, params = params)
  } else {
    tibble(cluster_id = character(), cluster_label = character())
  }

  assignments <- assignments %>%
    left_join(cluster_labels_df, by = "cluster_id") %>%
    mutate(
      cluster_label = ifelse(is_noise, "Noise / Outlier", cluster_label),
      cluster_label = ifelse(is.na(cluster_label) | !nzchar(cluster_label), "Unlabeled Cluster", cluster_label),
      cluster_display_label = ifelse(is_noise, "Noise", paste0(cluster_id, ": ", cluster_label))
    )

  cluster_terms <- cluster_terms %>%
    rename(cluster_id = group) %>%
    left_join(cluster_labels_df, by = "cluster_id") %>%
    mutate(solution_id = solution_id, solution_label = solution_label, .before = 1) %>%
    arrange(solution_id, cluster_id, desc(score))

  top_terms_summary <- cluster_terms %>%
    group_by(solution_id, cluster_id) %>%
    arrange(desc(score), .by_group = TRUE) %>%
    summarise(top_terms = paste(head(term, CLUSTER_SUMMARY_TOP_TERMS), collapse = "; "), .groups = "drop")

  cluster_summary <- assignments %>%
    filter(!is_noise) %>%
    group_by(solution_id, solution_label, cluster_id, cluster_label, cluster_display_label) %>%
    summarise(
      n_documents = n(),
      percent_documents = n_documents / nrow(assignments),
      mean_membership_probability = mean(hdbscan_probability, na.rm = TRUE),
      median_membership_probability = median(hdbscan_probability, na.rm = TRUE),
      mean_outlier_score = mean(hdbscan_outlier_score, na.rm = TRUE),
      centroid_umap_x = median(umap_x, na.rm = TRUE),
      centroid_umap_y = median(umap_y, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(top_terms_summary, by = c("solution_id", "cluster_id")) %>%
    mutate(top_terms = dplyr::coalesce(as.character(top_terms), "")) %>%
    arrange(solution_id, as.numeric(stringr::str_extract(cluster_id, "\\d+")))

  representatives <- purrr::map_dfr(cluster_lookup$cluster_id, function(cid){
    idx <- which(assignments$cluster_id == cid)
    if(length(idx) == 0){ return(tibble()) }
    centroid <- colMeans(document_embeddings[idx, , drop = FALSE])
    similarity <- cosine_to_centroid(document_embeddings[idx, , drop = FALSE], centroid)
    assignments[idx, ] %>%
      mutate(representative_similarity = similarity) %>%
      arrange(desc(representative_similarity), desc(hdbscan_probability)) %>%
      slice_head(n = params$representative_docs_per_cluster) %>%
      mutate(representative_rank = row_number()) %>%
      select(solution_id, solution_label, cluster_id, cluster_label, representative_rank, file_name, label, year, hdbscan_probability, representative_similarity, n_chars, used_ocr)
  })

  silhouette_score <- safe_silhouette(cluster_space, raw_labels, params = params)
  cluster_count <- nrow(cluster_lookup)
  noise_count <- sum(assignments$is_noise)
  noise_rate <- noise_count / nrow(assignments)

  metrics <- tibble(
    solution_id = solution_id,
    solution_label = solution_label,
    metric = c(
      "documents_retained", "clusters_excluding_noise", "noise_documents", "noise_rate", "hdbscan_min_cluster_size",
      "cluster_space", "silhouette_excluding_noise"
    ),
    value = c(
      as.character(nrow(assignments)), as.character(cluster_count), as.character(noise_count), as.character(noise_rate),
      as.character(min_cluster_size), "PCA-reduced normalized document embeddings",
      as.character(silhouette_score)
    )
  )

  stability <- compute_stability_summary(assignments, cluster_space, min_cluster_size, solution_id, params = params)
  if(nrow(stability) > 0){
    cluster_summary <- cluster_summary %>% left_join(stability, by = c("solution_id", "cluster_id"))
  }

  cat("Clusters discovered, excluding noise:", cluster_count, "\n")
  cat("Noise / outlier documents:", noise_count, "(", scales::percent(noise_rate, accuracy = 0.1), ")\n", sep = "")

  list(
    assignments = assignments,
    cluster_summary = cluster_summary,
    cluster_terms = cluster_terms,
    representatives = representatives,
    metrics = metrics,
    stability = stability,
    cluster_count = cluster_count,
    noise_count = noise_count,
    noise_rate = noise_rate,
    min_cluster_size = min_cluster_size
  )
}

# ============================================================
# AXIS INTERPRETATION
# ============================================================

confidence_rank <- function(x){ recode(x, "Low" = 1L, "Medium" = 2L, "High" = 3L, .default = 1L) }

# Names a UMAP axis "low-end label ↔ high-end label" when the documents at its
# two ends have distinct, safe top terms; otherwise keeps neutral_label.
# TUNING: at least 3 documents and 4 top terms per end; confidence is High at
# <= 10% top-term overlap, Medium at <= 20%, else Low.
interpret_axis <- function(assignments_df, axis_col, neutral_label, params){
  n_docs <- nrow(assignments_df)
  pole_n <- max(3, ceiling(n_docs * params$axis_pole_percent))
  pole_n <- min(pole_n, floor(n_docs / 2))

  poles_df <- bind_rows(
    assignments_df %>% arrange(.data[[axis_col]]) %>% slice_head(n = pole_n) %>% mutate(axis_pole = "low"),
    assignments_df %>% arrange(desc(.data[[axis_col]])) %>% slice_head(n = pole_n) %>% mutate(axis_pole = "high")
  )

  pole_terms <- extract_terms_by_group(poles_df, "axis_pole", "label_text", params$axis_top_terms, VERIFY_MAX_NGRAM, params = params)

  low_terms_df <- pole_terms %>% filter(group == "low") %>% arrange(desc(score), artifact_risk)
  high_terms_df <- pole_terms %>% filter(group == "high") %>% arrange(desc(score), artifact_risk)

  low_label <- label_from_terms_df(low_terms_df, fallback = "Low Pole", params = params)
  high_label <- label_from_terms_df(high_terms_df, fallback = "High Pole", params = params)

  low_top <- normalize_phrase(head(low_terms_df$term, params$axis_top_terms))
  high_top <- normalize_phrase(head(high_terms_df$term, params$axis_top_terms))
  union_terms <- union(low_top, high_top)
  overlap_terms <- intersect(low_top, high_top)
  overlap_ratio <- ifelse(length(union_terms) == 0, 1, length(overlap_terms) / length(union_terms))

  has_terms <- length(low_top) >= 4 && length(high_top) >= 4
  labels_differ <- normalize_phrase(low_label) != normalize_phrase(high_label)
  labels_safe <- label_is_safe(low_label, strict = TRUE, params = params) && label_is_safe(high_label, strict = TRUE, params = params)

  contrast_confidence <- case_when(
    has_terms && labels_differ && labels_safe && overlap_ratio <= 0.10 ~ "High",
    has_terms && labels_differ && labels_safe && overlap_ratio <= 0.20 ~ "Medium",
    TRUE ~ "Low"
  )

  required_rank <- confidence_rank(params$axis_label_confidence_required)
  achieved_rank <- confidence_rank(contrast_confidence)
  final_axis_label <- neutral_label
  if(achieved_rank >= required_rank){ final_axis_label <- paste0(low_label, " ", "\u2194", " ", high_label) }

  audit <- tibble(
    axis = neutral_label,
    axis_coordinate = axis_col,
    pole = c("low", "high"),
    pole_n_documents = pole_n,
    suggested_pole_label = c(low_label, high_label),
    top_terms = c(paste(head(low_terms_df$term, params$axis_top_terms), collapse = "; "), paste(head(high_terms_df$term, params$axis_top_terms), collapse = "; ")),
    top_term_overlap_ratio = overlap_ratio,
    labels_safe_for_axis = labels_safe,
    contrast_confidence = contrast_confidence,
    final_axis_label = final_axis_label,
    axis_label_status = ifelse(final_axis_label == neutral_label, "Neutral fallback retained", "Conceptual gradient label applied")
  )

  list(label = final_axis_label, audit = audit)
}

# ============================================================
# PLOTTING HELPERS
# ============================================================

make_hulls <- function(assignments_df){
  assignments_df %>%
    filter(!is_noise) %>%
    group_by(cluster_id) %>%
    group_modify(function(.x, .y){
      if(nrow(.x) < 3 || n_distinct(.x$umap_x) < 2 || n_distinct(.x$umap_y) < 2){ return(tibble()) }
      .x[chull(.x$umap_x, .x$umap_y), , drop = FALSE]
    }) %>%
    ungroup()
}

# "auto" outlines: ellipses up to 12 clusters, hulls up to 25, none beyond.
resolve_enclosure <- function(cluster_count, params){
  if(params$cluster_enclosure != "auto"){ return(params$cluster_enclosure) }
  case_when(cluster_count <= 0 ~ "none", cluster_count <= 12 ~ "ellipse", cluster_count <= 25 ~ "hull", TRUE ~ "none")
}

make_cluster_plot <- function(assignments_df, centroids_df, x_axis_label, y_axis_label, cluster_count, solution_label, params){
  n_docs <- nrow(assignments_df)
  point_alpha <- case_when(n_docs >= 3000 ~ 0.12, n_docs >= 1000 ~ 0.16, n_docs >= 300 ~ 0.22, TRUE ~ 0.30)
  point_size <- case_when(n_docs >= 3000 ~ 0.65, n_docs >= 1000 ~ 0.85, n_docs >= 300 ~ 1.10, TRUE ~ 1.80)
  enclosure <- resolve_enclosure(cluster_count, params = params)

  p <- ggplot(assignments_df, aes(x = umap_x, y = umap_y)) +
    geom_point(data = assignments_df %>% filter(is_noise), color = "grey70", alpha = max(0.08, point_alpha * 0.65), size = point_size)

  if(enclosure == "ellipse" && cluster_count > 0){
    ellipse_df <- assignments_df %>% filter(!is_noise) %>% group_by(cluster_id) %>% filter(n() >= 5) %>% ungroup()
    if(nrow(ellipse_df) > 0){
      p <- p + stat_ellipse(data = ellipse_df, aes(fill = cluster_id, color = cluster_id), geom = "polygon", alpha = 0.11, linewidth = 0, level = 0.80, show.legend = FALSE)
    }
  }

  if(enclosure == "hull" && cluster_count > 0){
    hull_df <- make_hulls(assignments_df)
    if(nrow(hull_df) > 0){
      p <- p + geom_polygon(data = hull_df, aes(fill = cluster_id, group = cluster_id), alpha = 0.08, color = NA, show.legend = FALSE)
    }
  }

  p <- p + geom_point(data = assignments_df %>% filter(!is_noise), aes(color = cluster_id), alpha = point_alpha, size = point_size, show.legend = FALSE)

  if(nrow(centroids_df) > 0){
    p <- p +
      geom_point(data = centroids_df, aes(x = umap_x, y = umap_y), color = "black", size = 3.2, shape = 4, stroke = 1.1, inherit.aes = FALSE) +
      ggrepel::geom_label_repel(
        data = centroids_df %>% filter(show_label),
        aes(x = umap_x, y = umap_y, label = cluster_display_label, color = cluster_id),
        size = ifelse(cluster_count > 12, 3.0, 4.0), fontface = "bold", fill = "white", linewidth = 0.20,
        min.segment.length = 0, max.overlaps = Inf, seed = params$seed, show.legend = FALSE, inherit.aes = FALSE
      )
  }

  subtitle <- paste0(
    solution_label, " solution; document-level independent validation; HDBSCAN discovered ", cluster_count,
    " cluster", ifelse(cluster_count == 1, "", "s"), ". Noise/outliers shown in gray. Labels are automated provisional interpretations."
  )

  p +
    labs(title = "Independent Corpus Cluster Validation", subtitle = subtitle, x = x_axis_label, y = y_axis_label) +
    theme_minimal(base_size = 13) +
    theme(
      legend.position = "none", plot.title = element_text(face = "bold", size = 18), plot.subtitle = element_text(size = 11),
      axis.title = element_text(size = 13), panel.grid.minor = element_line(linewidth = 0.25), panel.grid.major = element_line(linewidth = 0.40)
    )
}

make_centroids <- function(assignments_df, params){
  assignments_df %>%
    filter(!is_noise) %>%
    group_by(solution_id, solution_label, cluster_id, cluster_label, cluster_display_label) %>%
    summarise(umap_x = median(umap_x, na.rm = TRUE), umap_y = median(umap_y, na.rm = TRUE), n_documents = n(), .groups = "drop") %>%
    mutate(
      cluster_number = as.numeric(stringr::str_extract(cluster_id, "\\d+")),
      show_label = row_number() <= params$max_cluster_labels,
      cluster_display_label = truncate_label(cluster_display_label, params$max_label_chars + 8)
    ) %>%
    arrange(cluster_number)
}

save_solution_plot <- function(assignments_df, x_axis_label, y_axis_label, figure_pdf, figure_png, params){
  solution_label <- unique(assignments_df$solution_label)[1]
  cluster_count <- n_distinct(assignments_df$cluster_id[!assignments_df$is_noise])
  centroids <- make_centroids(assignments_df, params = params)
  p <- make_cluster_plot(assignments_df, centroids, x_axis_label, y_axis_label, cluster_count, solution_label, params = params)
  # Display: figure size in inches (PDF and PNG).
  figure_width <- params$figure_width
  figure_height <- params$figure_height
  ggsave(filename = figure_pdf, plot = p, width = figure_width, height = figure_height, device = grDevices::cairo_pdf)
  # TUNING: resolution (pixels per inch) of the PNG copy of each cluster figure; the PDF is vector.
  output_dpi <- params$output_dpi
  ggsave(filename = figure_png, plot = p, width = figure_width, height = figure_height, dpi = output_dpi)
  # Invisible: the unassigned calls below would otherwise auto-print the plot
  # onto the default device and leave Rplots.pdf in the project root.
  invisible(p)
}

# ============================================================
# DOWNSTREAM PRIOR-THEME AUDIT
# ============================================================

#' Compare finished clusters with the step 06 themes
#'
#' Top AUDIT_THEMES_PER_CLUSTER themes per cluster, top AUDIT_CLUSTERS_PER_THEME
#' clusters per theme and the adjusted Rand index per solution. Nothing here
#' feeds back into clustering.
#'
#' @param all_assignments The assignments of every solution (one row per document
#'   and solution).
#' @param prior_df Step 06's reading-map table; needs `file_name` and `theme`,
#'   and uses `reading_type` and `relevance` when present.
#' @return A list of the four audit tables (`audit`, `agreement`, `summary`,
#'   `validation_matrix`), or NULL (with a message) when `prior_df` lacks a
#'   needed column.
#' @noRd
build_prior_theme_audit <- function(all_assignments, prior_df){
  if(!"file_name" %in% names(prior_df) || !"theme" %in% names(prior_df)){
    message("Prior-theme audit skipped; prior CSV needs file_name and theme columns.")
    return(NULL)
  }

  prior_use <- prior_df %>%
    transmute(
      file_name = file_name,
      prior_theme = as.character(theme),
      prior_reading_type = if("reading_type" %in% names(prior_df)) as.character(reading_type) else NA_character_,
      prior_relevance = if("relevance" %in% names(prior_df)) as.numeric(relevance) else NA_real_
    )

  audit_df <- all_assignments %>% left_join(prior_use, by = "file_name")

  summary_df <- audit_df %>%
    filter(!is_noise, !is.na(prior_theme), nzchar(prior_theme), prior_theme != UNASSIGNED_THEME) %>%
    count(solution_id, solution_label, cluster_id, cluster_label, prior_theme, name = "n") %>%
    group_by(solution_id, cluster_id, cluster_label) %>%
    mutate(cluster_prior_theme_total = sum(n), prior_theme_share_within_verify_cluster = n / cluster_prior_theme_total) %>%
    arrange(solution_id, cluster_id, desc(prior_theme_share_within_verify_cluster), desc(n)) %>%
    slice_head(n = AUDIT_THEMES_PER_CLUSTER) %>%
    ungroup()

  validation_matrix <- audit_df %>%
    filter(!is_noise, !is.na(prior_theme), nzchar(prior_theme), prior_theme != UNASSIGNED_THEME) %>%
    count(solution_id, solution_label, prior_theme, cluster_id, cluster_label, name = "n") %>%
    group_by(solution_id, prior_theme) %>%
    mutate(prior_theme_total = sum(n), verify_cluster_share_of_prior_theme = n / prior_theme_total) %>%
    arrange(solution_id, prior_theme, desc(verify_cluster_share_of_prior_theme), desc(n)) %>%
    slice_head(n = AUDIT_CLUSTERS_PER_THEME) %>%
    ungroup()

  # Adjusted Rand index between each independent solution and the prior themes,
  # over documents that sit in a cluster and carry a theme (1 = same grouping,
  # about 0 = no more than chance).
  agreement_df <- audit_df %>%
    filter(!is_noise, !is.na(prior_theme), nzchar(prior_theme), prior_theme != UNASSIGNED_THEME) %>%
    group_by(solution_id, solution_label) %>%
    summarise(
      n_documents = n(),
      n_verify_clusters = n_distinct(cluster_id),
      n_prior_themes = n_distinct(prior_theme),
      adjusted_rand = if(n() >= 2) round(adjusted_rand(cluster_id, prior_theme), AUDIT_ARI_DIGITS) else NA_real_,
      .groups = "drop"
    )

  list(audit = audit_df, agreement = agreement_df, summary = summary_df, validation_matrix = validation_matrix)
}

# Writes the four tables from build_prior_theme_audit().
write_prior_theme_audit <- function(audit, paths){
  readr::write_csv(audit$audit, paths$prior_theme_audit)
  readr::write_csv(audit$agreement, paths$prior_theme_agreement)
  readr::write_csv(audit$summary, paths$prior_theme_summary)
  readr::write_csv(audit$validation_matrix, paths$prior_theme_validation_matrix)
  invisible(TRUE)
}
# ============================================================
# INDEPENDENCE LOG
# ============================================================

write_independence_log <- function(pdf_count, retained_count, resolution_ladder, used_prior_audit, params){
  log_lines <- c(
    "08 VERIFY INDEPENDENCE AUDIT",
    "==================================",
    paste0("Run time: ", Sys.time()),
    paste0("Project: ", params$project_name),
    paste0("Config file read for runtime settings and text hygiene / stopword lists only: ", params$config_file),
    paste0("Raw PDF root: ", params$pdf_root),
    paste0("PDFs discovered: ", pdf_count),
    paste0("Documents retained: ", retained_count),
    "",
    "Allowed inputs used for independent clustering:",
    "  - Raw PDFs under pdf_root_dir",
    "  - Runtime settings: seed, OCR threshold, embedding model, batch size, figure size",
    "  - Text hygiene rules and artifact stoplists that do not encode prior cluster assignments",
    "",
    "Inputs explicitly NOT used for independent clustering:",
    "  - config$themes",
    "  - config$reading_types",
    "  - config$files short_cite mappings",
    "  - SCOUT candidate keyphrase outputs",
    "  - SLRME reading-map theme assignments",
    "  - QUOTE selected quotes or quote scores",
    "  - Any prior cluster labels from Steps 01-07",
    "",
    paste0("  - Stability variants enabled: ", params$stability_enabled),
    "",
    "Resolution ladder:",
    paste0("  - ", resolution_ladder$solution_id, ": min_cluster_size=", resolution_ladder$min_cluster_size,
           ifelse(is.na(resolution_ladder$same_as), "", paste0(" (same as ", resolution_ladder$same_as, "; not built)"))),
    "",
    "Methodological sequence:",
    "  1. Extract text from raw PDFs.",
    "  2. Apply body-zone text hygiene.",
    "  3. Build one document-level embedding per PDF.",
    "  4. Build PCA-reduced clustering space from document embeddings.",
    "  5. Cluster documents independently at macro, meso, and micro resolutions with HDBSCAN.",
    "  6. Generate labels from within-cluster document evidence only, with artifact suppression.",
    "  7. Interpret UMAP axes post hoc using strict evidence gates.",
    "  8. Compare completed VERIFY clusters to prior themes only as a downstream audit.",
    "",
    paste0("Downstream prior-theme audit performed after clustering: ", used_prior_audit),
    "",
    "Conclusion:",
    "  VERIFY is part of the operational pipeline but acts as an independent second cluster test."
  )
  readr::write_lines(log_lines, params$paths$independence_log)
}

# ============================================================
# RUN-TIME ESTIMATE (console progress only; never affects outputs)
# ============================================================
# Times in seconds. Everything except term extraction was calibrated on one cold
# full run (36 PDFs, 13 min 15 s, on a busy 20-core machine, so conservative).
# Term extraction (extract_terms_by_group) was recalibrated after it was
# vectorised: about 0.014 ms per character of label_text (35 PDFs, 20 cores).
# The on-screen remaining-time figure adjusts to the actual pace.
VERIFY_TIME_MODEL <- list(
  text_cached_per_doc = 0.1,
  text_cold_per_doc = 0.5,
  embed_cached = 15,
  embed_fixed = 40,
  embed_per_doc = 5.1,
  spaces = 6,
  secs_per_label_char = 0.0000143,  # per character of label_text
  assumed_noise_share = 0.10,
  typical_label_fraction_of_cap = 0.96,
  export_csv = 2,
  save_plots = 5,
  final_audit = 3
)

estimate_verify_stage_secs <- function(n_docs, label_chars, n_text_cached, embeddings_cached, params){
  m <- VERIFY_TIME_MODEL
  n_solutions <- 3
  pole_n <- min(max(3, ceiling(n_docs * params$axis_pole_percent)), floor(n_docs / 2))
  chars_per_doc <- label_chars / n_docs
  c(
    "Discovering PDFs and extracting text" =
      n_text_cached * m$text_cached_per_doc + (n_docs - n_text_cached) * m$text_cold_per_doc,
    "Loading embedding model and embedding documents" =
      if(embeddings_cached){ m$embed_cached } else { m$embed_fixed + n_docs * m$embed_per_doc },
    "Building PCA cluster space and UMAP plot space" = m$spaces,
    "Clustering and labeling each resolution" =
      m$secs_per_label_char * label_chars * n_solutions * (1 - m$assumed_noise_share),
    "Interpreting plot axes" =
      m$secs_per_label_char * chars_per_doc * 2 * (2 * pole_n),
    "Exporting CSV outputs" = m$export_csv,
    "Saving plots" = m$save_plots,
    "Prior-theme audit, independence log and effective config" = m$final_audit
  )
}

text_cache_exists <- function(pdf_path, params){
  file.exists(file.path(params$text_cache_dir, paste0(safe_cache_name(pdf_path), ".txt"))) &&
    file.exists(run_path("cache", "metadata", paste0(safe_cache_name(pdf_path), ".yml")))
}
# ============================================================
# DOCUMENTS
# ============================================================

#' Read every PDF into a document table
#'
#' Text comes through the run's shared text cache (OCR when a PDF yields fewer
#' than `params$ocr_threshold` characters). Documents with fewer than
#' VERIFY_MIN_CHARS analysis characters are dropped.
#'
#' @param pdf_files Paths of the PDFs.
#' @param params From `resolve_verify_params()`.
#' @return One row per retained document, including the text columns.
#' @noRd
read_document_metadata <- function(pdf_files, params){
  purrr::map_dfr(seq_along(pdf_files), function(i){
    pdf_path <- pdf_files[[i]]
    file_name <- basename(pdf_path)
    progress_item(i, length(pdf_files), file_name, show = !text_cache_exists(pdf_path, params = params))
    extraction <- extract_text_with_ocr(pdf_path, params = params)
    fields <- file_name_fields(file_name)
    raw_text <- extraction$text
    analysis_text <- strip_bibliographic_zones(analysis_body(pdf_path, raw_text, step = "08")$body)
    tibble(
      doc_id = i,
      file_path = as.character(pdf_path),
      file_name = file_name,
      short_name = fields$short_name,
      label = fields$label,
      author_part = fields$author_part,
      year_label = fields$year_label,
      year = fields$year,
      text = raw_text,
      analysis_text = analysis_text,
      label_text = stringr::str_sub(analysis_text, 1, VERIFY_LABEL_MAX_CHARS_PER_DOC),
      used_ocr = extraction$used_ocr,
      from_cache = extraction$from_cache,
      n_chars = nchar(raw_text),
      n_analysis_chars = nchar(analysis_text),
      file_key = fields$file_key
    )
  }) %>%
    filter(n_analysis_chars >= VERIFY_MIN_CHARS)
}

# ============================================================
# RUN
# ============================================================

#' Run step 08: independent cluster validation of the raw PDFs
#'
#' Reads the PDFs and the run's text cache, clusters the documents at three
#' resolutions, and writes `<run folder>/08_verify/`. Step 06's reading-map CSV
#' is read only at the end, for the downstream prior-theme audit.
#'
#' @details Called by [run_pipeline()], which creates the run folder, writes the run's
#' config and runs each step in its own R process. It is not meant to be called directly: it
#' needs the run folder (see [run_dir()]) and the embedding model. See the package vignette
#' for an end-to-end run.
#'
#' @param settings List with the keys in VERIFY_SETTINGS.
#' @param get Function that returns the value of a config key, for the stop-word
#'   and artifact lists (see `resolve_verify_params()`).
#' @return Nothing, invisibly; the results are the files written.
#' @examples
#' \dontrun{
#' # Needs the embedding model; runs step 08 of a run folder.
#' run_pipeline(input = "pdfs", output_dir = "runs", steps = "08")
#' }
#' @export
run_verify_cluster_validation <- function(settings, get = get_cfg){
  settings <- check_verify_settings(settings)
  params <- resolve_verify_params(settings, get)
  paths <- params$paths
  set.seed(params$seed)

  purrr::walk(paths$dirs, fs::dir_create)

  # sbert downloads nothing on its own. One-time setup in R:
  #   sbert::install_runtime(cuda = FALSE); sbert::model_download("<embedding_model>")
  if(!onnxr::onnx_is_installed()){
    stop("ONNX Runtime is not installed. Run sbert::install_runtime(cuda = FALSE) once.", call. = FALSE)
  }
  # Part of the embedding cache key.
  params$embedding_lib_version <- paste("sbert", as.character(utils::packageVersion("sbert")))

  cat("\n====================================\n")
  cat("08 VERIFY: INDEPENDENT CLUSTER VALIDATION\n")
  cat("====================================\n")
  cat("Project:", params$project_name, "\n")
  cat("Corpus root:", params$pdf_root, "\n")
  cat("Unit of analysis: 1 document = 1 item\n")
  cat("Cluster PCA dimensions:", VERIFY_CLUSTER_PCA_DIMENSIONS, "\n")
  cat("Embedding batch size:", params$embedding_batch_size, "\n")

  pdf_files <- fs::dir_ls(path = params$pdf_root, recurse = TRUE, regexp = "\\.pdf$") |> drop_skipped_pdfs()
  cat("PDF files discovered:", length(pdf_files), "\n")

  if(length(pdf_files) == 0){ stop(glue("No PDF files discovered under pdf_root_dir: {params$pdf_root}")) }

  # Preliminary estimate from the PDF count, before any text is read.
  progress_start("08", estimate_verify_stage_secs(
    n_docs = length(pdf_files),
    label_chars = length(pdf_files) * VERIFY_LABEL_MAX_CHARS_PER_DOC * VERIFY_TIME_MODEL$typical_label_fraction_of_cap,
    n_text_cached = sum(vapply(pdf_files, text_cache_exists, logical(1), params = params)),
    # The cache key needs the window texts, which exist only after extraction.
    embeddings_cached = FALSE,
    params = params
  ))
  progress_step("Discovering PDFs and extracting text")

  metadata_df <- read_document_metadata(pdf_files, params)

  cat("Documents retained after min-character filter:", nrow(metadata_df), "\n")

  # Refine the estimate now that the real text lengths are known.
  progress_replan(estimate_verify_stage_secs(
    n_docs = nrow(metadata_df),
    label_chars = sum(nchar(metadata_df$label_text)),
    n_text_cached = sum(metadata_df$from_cache),
    embeddings_cached = verify_embeddings_cached(metadata_df, params),
    params = params
  ))
  if(nrow(metadata_df) < 3){ stop("VERIFY requires at least 3 retained documents for cluster validation.") }

  params <- add_author_terms(params, metadata_df$author_part)

  # Document metadata CSV, without the text columns.
  readr::write_csv(metadata_df %>% select(-any_of(c("text", "analysis_text", "label_text"))), paths$document_metadata)

  progress_step("Loading embedding model and embedding documents")
  cat("\nLoading embedding model:", params$embedding_model, "\n")
  # TUNING: hard-coded ONNX Runtime thread count ("auto" = performance cores).
  embedding_model <- sbert::load_model(params$embedding_model, threads = "auto")

  document_embeddings <- build_document_embeddings(metadata_df, embedding_model, params)
  rm(embedding_model)

  # Only label_text is needed from here on (labels).
  metadata_df <- metadata_df %>% select(-any_of(c("text", "analysis_text")))

  n_docs <- nrow(metadata_df)
  umap_neighbors <- resolve_umap_neighbors(n_docs, params)

  progress_step("Building PCA cluster space and UMAP plot space")
  cat("\n====================================\n")
  cat("BUILDING CLUSTER AND PLOT SPACES\n")
  cat("====================================\n")
  cat("Cluster space: PCA-reduced normalized document embeddings\n")
  cat("UMAP neighbors for plot:", umap_neighbors, "\n")

  cluster_space <- build_cluster_space_pca(document_embeddings)
  plot_space <- run_umap(document_embeddings, n_components = VERIFY_PLOT_UMAP_DIMENSIONS, n_neighbors = umap_neighbors, params = params)

  progress_step("Clustering and labeling each resolution")
  resolution_ladder <- build_resolution_ladder(n_docs, params)
  readr::write_csv(resolution_ladder, paths$resolution_ladder)
  skipped_levels <- resolution_ladder |> filter(!is.na(same_as))
  for(i in seq_len(nrow(skipped_levels))){
    cat("Resolution level", skipped_levels$solution_id[i], "not built: its smallest cluster size",
        skipped_levels$min_cluster_size[i], "equals that of", skipped_levels$same_as[i], "\n")
  }
  built_ladder <- resolution_ladder |> filter(is.na(same_as))

  solution_results <- purrr::map(seq_len(nrow(built_ladder)), function(i){
    progress_item(i, nrow(built_ladder), built_ladder$solution_id[i])
    build_solution(built_ladder[i, ], metadata_df, document_embeddings, cluster_space, plot_space, params)
  })
  names(solution_results) <- built_ladder$solution_id

  all_assignments <- purrr::map_dfr(solution_results, "assignments")
  all_cluster_summary <- purrr::map_dfr(solution_results, "cluster_summary")
  all_cluster_terms <- purrr::map_dfr(solution_results, "cluster_terms")
  all_representatives <- purrr::map_dfr(solution_results, "representatives")
  all_metrics <- purrr::map_dfr(solution_results, "metrics")
  all_stability <- purrr::map_dfr(solution_results, "stability")

  primary_solution_id <- params$primary_solution_id
  if(!primary_solution_id %in% names(solution_results)){
    stop(glue("verify_primary_solution_id '{primary_solution_id}' was not built (levels with a repeated smallest cluster size are skipped); choose one of: {paste(names(solution_results), collapse = ', ')}"), call. = FALSE)
  }
  primary_assignments <- solution_results[[primary_solution_id]]$assignments

  # Axis labels for the primary solution.
  progress_step("Interpreting plot axes")
  progress_item(1, 2, "horizontal axis")
  axis_x <- interpret_axis(primary_assignments, "umap_x", "Independent Semantic Dimension 1", params)
  progress_item(2, 2, "vertical axis")
  axis_y <- interpret_axis(primary_assignments, "umap_y", "Independent Semantic Dimension 2", params)
  axis_audit <- bind_rows(axis_x$audit, axis_y$audit)

  all_metrics <- bind_rows(
    all_metrics,
    tibble(
      solution_id = primary_solution_id,
      solution_label = unique(primary_assignments$solution_label)[1],
      metric = c("umap_neighbors", "cluster_pca_dimensions", "plot_umap_dimensions", "x_axis_label_status", "y_axis_label_status"),
      value = c(as.character(umap_neighbors), as.character(ncol(cluster_space)), as.character(VERIFY_PLOT_UMAP_DIMENSIONS), axis_x$audit$axis_label_status[1], axis_y$audit$axis_label_status[1])
    )
  )

  # Export the core outputs.
  progress_step("Exporting CSV outputs")
  readr::write_csv(all_assignments %>% select(-any_of(c("text", "analysis_text", "label_text"))), paths$all_assignments)
  readr::write_csv(all_cluster_summary, paths$cluster_summary)
  readr::write_csv(all_cluster_terms, paths$cluster_terms)
  readr::write_csv(all_representatives, paths$representatives)
  readr::write_csv(all_metrics, paths$validation_metrics)
  readr::write_csv(axis_audit, paths$axis_audit)
  readr::write_csv(all_stability, paths$stability)

  # Plots.
  progress_step("Saving plots")
  save_solution_plot(primary_assignments, axis_x$label, axis_y$label, paths$figure_pdf, paths$figure_png, params)
  level_figures <- list(
    macro = c(paths$macro_figure_pdf, paths$macro_figure_png),
    meso = c(paths$meso_figure_pdf, paths$meso_figure_png),
    micro = c(paths$micro_figure_pdf, paths$micro_figure_png)
  )
  for(level in intersect(names(level_figures), names(solution_results))){
    save_solution_plot(solution_results[[level]]$assignments, axis_x$label, axis_y$label, level_figures[[level]][1], level_figures[[level]][2], params)
  }

  # Prior-theme audit (after all independent outputs) and independence log.
  progress_step("Prior-theme audit, independence log and effective config")
  used_prior_audit <- FALSE
  if(params$compare_to_prior && file.exists(params$prior_assignment_csv)){
    prior_df <- readr::read_csv(params$prior_assignment_csv, show_col_types = FALSE)
    prior_audit <- build_prior_theme_audit(all_assignments, prior_df)
    if(!is.null(prior_audit)){ write_prior_theme_audit(prior_audit, paths) }
    used_prior_audit <- TRUE
  } else if(params$compare_to_prior){
    failover_event("08", "on_missing_prior_assignments", params$on_missing_prior,
                   "Step 06 theme assignments not found; theme comparison skipped",
                   paste("Expected file:", params$prior_assignment_csv))
  }

  write_independence_log(
    pdf_count = length(pdf_files),
    retained_count = nrow(metadata_df),
    resolution_ladder = resolution_ladder,
    used_prior_audit = used_prior_audit,
    params = params
  )

  progress_done()
  cat("\n====================================\n")
  cat("08 VERIFY COMPLETE\n")
  cat("====================================\n")
  cat("Primary solution:", primary_solution_id, "\n")
  cat("All-resolution assignments:", paths$all_assignments, "\n")
  cat("Cluster summary:", paths$cluster_summary, "\n")
  cat("Resolution ladder:", paths$resolution_ladder, "\n")
  cat("Axis audit:", paths$axis_audit, "\n")
  cat("Primary figure PDF:", paths$figure_pdf, "\n")
  cat("Primary figure PNG:", paths$figure_png, "\n")
  cat("Independence log:", paths$independence_log, "\n")

  write_effective_config(paths$effective_config, "08_verify_cluster_validation.R")
  invisible(NULL)
}
