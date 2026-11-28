# Deterministic supplied-theme validation, configuration, and evidence gates.
# No model calls here: scoring accepts an explicit cosine-similarity matrix.
# A supplied run takes 2 to 8 themes (the largest count step 01's report lists).
SUPPLIED_THEMES_MIN <- 2L
SUPPLIED_THEMES_MAX <- 8L

validate_supplied_themes <- function(themes) {
  if (!is.list(themes) || is.null(names(themes)) ||
      length(themes) < SUPPLIED_THEMES_MIN || length(themes) > SUPPLIED_THEMES_MAX)
    stop("Supply ", SUPPLIED_THEMES_MIN, " to ", SUPPLIED_THEMES_MAX, " named themes (found ",
         length(themes), ").", call. = FALSE)
  names(themes) <- trimws(names(themes))
  keys <- tolower(gsub("\\s+", " ", names(themes)))
  if (anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys) || "unassigned" %in% keys)
    stop("Theme names must be nonblank, distinct, and different from Unassigned.", call. = FALSE)
  lapply(themes, function(theme) {
    if (!is.list(theme) || length(setdiff(names(theme), c("description", "keywords"))))
      stop("Each theme must contain only description and keywords.", call. = FALSE)
    description <- theme$description
    if (is.null(description)) description <- ""
    if (!is.character(description) || length(description) != 1L || is.na(description))
      stop("Theme descriptions must be single strings.", call. = FALSE)
    keywords <- unlist(theme$keywords, use.names = FALSE)
    if (is.null(keywords)) keywords <- character()
    if (!is.character(keywords) || anyNA(keywords)) stop("Theme keywords must be strings.", call. = FALSE)
    list(description = trimws(description), keywords = unique(trimws(keywords[nzchar(trimws(keywords))])))
  })
}

prompt_supplied_themes <- function(read = NULL) {
  if (is.null(read)) {
    input <- if (interactive()) NULL else file("stdin", open = "r")
    if (!is.null(input)) on.exit(close(input))
    read <- function(prompt) {
      if (interactive()) return(readline(prompt))
      cat(prompt); flush.console()
      value <- readLines(input, n = 1L, warn = FALSE)
      if (!length(value)) stop("Theme input ended. Rerun in a terminal or use --themes=FILE.yaml.", call. = FALSE)
      value
    }
  }
  cat("\nDefine the themes you want to look for in the readings.\n",
      "For each theme, enter a name, a definition, and keywords.\n\n",
      "NAME: a short label for the concept you want to investigate.\n",
      "DEFINITION: explain in 1-2 sentences what a passage would discuss to support this theme.\n",
      "Describe the idea, rather than shortening or repeating the name. State boundaries when useful.\n",
      "KEYWORDS: concrete phrases, related terms, or alternate wording authors might use, separated by commas.\n\n",
      "Example name: Decision advantage under uncertainty\n",
      "Example definition: How leaders improve the speed and quality of decisions when information\n",
      "is incomplete, ambiguous, or changing. Look for methods of weighing options and revising decisions.\n",
      "Example keywords: decision quality, incomplete information, competing options, adaptive decisions\n\n",
      "Definitions and keywords are optional (press Enter to skip), but recommended for specificity.\n",
      "Enter each definition on one line. The example is guidance; it will not be added to your themes.\n",
      "The local model compares passage meaning with your name, definition, and keywords; keywords\n",
      "are not an exact-match checklist in step 01. Keep themes distinct where possible.\n",
      "Weak evidence or more than one qualifying theme leaves a reading Unassigned.\n",
      "You will review and can edit all entries before analysis begins.\n", sep = "")
  repeat {
    answer <- trimws(read(sprintf("\nHow many themes (%d to %d; Enter for 5)? ", SUPPLIED_THEMES_MIN, SUPPLIED_THEMES_MAX)))
    n_themes <- if (!nzchar(answer)) 5L else suppressWarnings(as.integer(answer))
    if (!is.na(n_themes) && n_themes >= SUPPLIED_THEMES_MIN && n_themes <= SUPPLIED_THEMES_MAX) break
    cat("Enter a whole number from ", SUPPLIED_THEMES_MIN, " to ", SUPPLIED_THEMES_MAX, ".\n", sep = "")
  }
  themes <- list()
  enter_theme <- function(i) {
    repeat {
      name <- trimws(read(sprintf("Theme %d of %d \u2014 name: ", i, n_themes)))
      key <- function(x) tolower(gsub("\\s+", " ", trimws(x)))
      other_names <- names(themes)[seq_along(themes) != i]
      if (nzchar(name) && !key(name) %in% c(key(other_names), "unassigned")) break
      cat("Enter a distinct, nonblank theme name other than Unassigned.\n")
    }
    description <- read("  Definition \u2014 what would count as supporting evidence? (1-2 sentences; Enter to skip): ")
    keywords <- strsplit(read("  Keywords \u2014 concrete phrases or alternate wording, separated by commas (Enter to skip): "), ",", fixed = TRUE)[[1]]
    list(name = name, value = list(description = description, keywords = keywords))
  }
  for (i in seq_len(n_themes)) {
    entry <- enter_theme(i)
    themes[[i]] <- entry$value
    names(themes)[i] <- entry$name
  }
  repeat {
    themes <- validate_supplied_themes(themes)
    cat("\nReview your ", n_themes, " themes:\n", sep = "")
    for (i in seq_len(n_themes)) cat(sprintf("\n%d. %s\n   Definition: %s\n   Keywords: %s\n", i, names(themes)[i],
      if (nzchar(themes[[i]]$description)) themes[[i]]$description else "(skipped)",
      if (length(themes[[i]]$keywords)) paste(themes[[i]]$keywords, collapse = ", ") else "(skipped)"))
    action <- tolower(trimws(read(sprintf("\nType run to use these themes, 1-%d to replace an entry, or quit to stop: ", n_themes))))
    if (action == "run") return(themes)
    if (action == "quit") stop("Theme entry cancelled; analysis has not started.", call. = FALSE)
    if (action %in% as.character(seq_len(n_themes))) {
      i <- as.integer(action)
      entry <- enter_theme(i)
      themes[[i]] <- entry$value
      names(themes)[i] <- entry$name
    } else cat("Enter run, a number from 1 to ", n_themes, ", or quit.\n", sep = "")
  }
}

supplied_theme_terms <- function(themes) {
  themes <- validate_supplied_themes(themes)
  Map(function(name, theme) unique(c(name, theme$description[nzchar(theme$description)], theme$keywords)),
      names(themes), themes) |> setNames(names(themes))
}

write_supplied_theme_config <- function(path, themes) {
  themes <- validate_supplied_themes(themes)
  cfg <- yaml::read_yaml(path)
  # A non-empty top-level themes: key is what makes the run a supplied-theme run.
  cfg$themes <- themes
  writeLines(yaml::as.yaml(cfg), path)
  invisible(themes)
}

validate_supplied_gates <- function(gates) {
  for (name in c("min_similarity", "min_margin", "min_support_chunks", "chunk_words", "chunk_overlap")) {
    x <- gates[[name]]
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x)) stop("Invalid supplied-theme gate: ", name)
  }
  if (gates$min_similarity <= 0 || gates$min_similarity > 1 ||
      gates$min_margin <= 0 || gates$min_margin > 2 ||
      gates$min_support_chunks < 2 || gates$min_support_chunks != floor(gates$min_support_chunks) ||
      gates$chunk_overlap < 0 || gates$chunk_words <= gates$chunk_overlap)
    stop("Invalid supplied-theme gate ranges (at least two supporting chunks required).")
  gates
}

score_supplied_themes <- function(chunks, similarities, themes, files, gates) {
  themes <- validate_supplied_themes(themes)
  gates <- validate_supplied_gates(gates)
  similarities <- as.matrix(similarities)
  if (!identical(dim(similarities), c(nrow(chunks), length(themes))) || any(!is.finite(similarities)))
    stop("Expected one finite cosine score per chunk and supplied theme.")
  if (anyDuplicated(files)) stop("Duplicate PDF basenames; use unique names before supplied-theme analysis.")
  scores <- list(); evidence <- list(); assignments <- list()
  # Adjacent overlapping chunks must not count as independent support.
  gap <- ceiling(gates$chunk_words / (gates$chunk_words - gates$chunk_overlap))
  for (file in files) {
    rows <- which(chunks$file_name == file)
    per_theme <- vector("list", length(themes))
    for (j in seq_along(themes)) {
      competitor <- if (length(rows)) apply(similarities[rows, -j, drop = FALSE], 1, max) else numeric()
      margin <- similarities[rows, j] - competitor
      eligible <- rows[similarities[rows, j] >= gates$min_similarity & margin >= gates$min_margin]
      eligible <- eligible[order(chunks$chunk_id[eligible])]
      selected <- integer()
      for (r in eligible) if (!length(selected) ||
          chunks$chunk_id[r] - chunks$chunk_id[tail(selected, 1)] >= gap) selected <- c(selected, r)
      per_theme[[j]] <- data.frame(file_name = file, theme = names(themes)[j],
        max_similarity = if (length(rows)) max(similarities[rows, j]) else NA_real_,
        supporting_chunks = length(selected), accepted = length(selected) >= gates$min_support_chunks)
      if (length(selected)) evidence[[length(evidence) + 1L]] <- data.frame(
        file_name = file, theme = names(themes)[j], chunk_id = chunks$chunk_id[selected],
        cosine_similarity = similarities[selected, j],
        competing_similarity = apply(similarities[selected, -j, drop = FALSE], 1, max),
        evidence_text = chunks$chunk_text[selected], stringsAsFactors = FALSE)
    }
    per_theme <- do.call(rbind, per_theme)
    scores[[length(scores) + 1L]] <- per_theme
    accepted <- which(per_theme$accepted)
    # More than one strongly supported theme is kept as evidence, not forced to one primary assignment.
    # Weak match: nothing accepted, and exactly one theme has exactly one supporting chunk. The document
    # stays Unassigned (steps 06 to 08 see no difference); the theme is recorded in weak_theme.
    one_chunk <- which(per_theme$supporting_chunks == 1L)
    weak <- length(rows) > 0L && !length(accepted) && length(one_chunk) == 1L
    status <- if (!length(rows)) "no_eligible_chunks" else if (weak) "weak_match" else if (!length(accepted)) "insufficient_evidence" else
      if (length(accepted) > 1L) "ambiguous_multiple_themes" else "strong_match"
    assignments[[length(assignments) + 1L]] <- data.frame(file_name = file,
      main_theme = if (length(accepted) == 1L) names(themes)[accepted] else "Unassigned",
      assignment_status = status,
      weak_theme = if (weak) names(themes)[one_chunk] else NA_character_,
      raw_semantic_score = if (length(accepted) == 1L) per_theme$max_similarity[accepted] else NA_real_,
      score_method = "supplied_theme_absolute_similarity_and_margin", stringsAsFactors = FALSE)
  }
  empty_evidence <- data.frame(file_name = character(), theme = character(), chunk_id = integer(),
    cosine_similarity = numeric(), competing_similarity = numeric(), evidence_text = character())
  list(assignments = do.call(rbind, assignments), scores = do.call(rbind, scores),
       evidence = if (length(evidence)) do.call(rbind, evidence) else empty_evidence)
}

# Returns the theme that holds more than half of the firm assignments (at least 4 firm assignments), or NULL.
dominant_theme <- function(assignments, min_firm = 4L) {
  firm <- assignments$main_theme[assignments$assignment_status == "strong_match"]
  if (length(firm) < min_firm) return(NULL)
  counts <- sort(table(firm), decreasing = TRUE)
  if (counts[[1]] / length(firm) <= 0.5) return(NULL)
  list(theme = names(counts)[1], n = counts[[1]], of = length(firm))
}

load_supplied_assignments <- function(run, expected_files = NULL) {
  cfg <- yaml::read_yaml(file.path(run, "config", "execution_config.yaml"))
  if (length(cfg$themes) == 0L) return(NULL)
  themes <- validate_supplied_themes(cfg$themes)
  codebook <- yaml::read_yaml(file.path(run, "01_scout", "yaml", "02_scout_draft_codebook.yaml"))
  s <- cfg$step_01_scout
  current_gates <- list(min_similarity = s$scout_supplied_min_similarity,
    min_margin = s$scout_supplied_min_margin, min_support_chunks = s$scout_supplied_min_support_chunks,
    chunk_words = cfg$shared$embedding_chunk_words, chunk_overlap = cfg$shared$embedding_chunk_overlap)
  # Codebooks written while weak_match was a setting carry it; it no longer exists.
  codebook$supplied_theme_gates$weak_match <- NULL
  if (!identical(codebook$theme_mode, "supplied") ||
      !isTRUE(all.equal(validate_supplied_themes(codebook$supplied_theme_definitions), themes)) ||
      !isTRUE(all.equal(codebook$supplied_theme_gates, current_gates)) ||
      !identical(codebook$embedding_model, cfg$shared$embedding_model))
    stop("Supplied themes, evidence gates, or embedding model changed; rerun step 01 before downstream steps.")
  path <- file.path(run, "01_scout", "csv", "SCOUT_Supplied_Assignments.csv")
  if (!file.exists(path)) stop("Run supplied-theme step 01 before downstream steps: ", path)
  assignments <- utils::read.csv(path, stringsAsFactors = FALSE)
  if (!all(c("file_name", "main_theme", "assignment_status", "raw_semantic_score") %in% names(assignments)) ||
      anyDuplicated(assignments$file_name) || anyNA(assignments$main_theme) ||
      any(!assignments$main_theme %in% c(names(themes), "Unassigned")) ||
      any((assignments$assignment_status == "strong_match") != (assignments$main_theme != "Unassigned")))
    stop("Invalid supplied-theme assignment audit: ", path)
  if (!is.null(expected_files) && any(!expected_files %in% assignments$file_name))
    stop("Supplied-theme assignments do not cover downstream PDFs; rerun step 01.")
  if (!all(c("source_path", "source_md5", "cache_file") %in% names(assignments)) ||
      anyNA(assignments$source_md5) || any(!file.exists(assignments$source_path)) ||
      !identical(unname(tools::md5sum(assignments$source_path)), assignments$source_md5))
    stop("Supplied-theme source PDFs changed or are unavailable; rerun step 01.")
  assignments
}
