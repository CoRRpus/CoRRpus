# Step 01 supplied-theme branch (called by run_scout_corpus_orientation).
# Step 01's separate deductive branch. Common extraction/chunking/encoding is reused.
run_supplied_scout <- function(metadata, chunks, embeddings, encode, themes, gates,
                               output, classify_type, classify_tone_fn, seed, reading_types, embedding_model) {
  themes <- validate_supplied_themes(themes)
  terms <- supplied_theme_terms(themes)
  theme_embeddings <- as.matrix(encode(vapply(terms, paste, character(1), collapse = ". ")))
  normalize <- function(x) x / pmax(sqrt(rowSums(x * x)), .Machine$double.eps)
  similarities <- normalize(as.matrix(embeddings)) %*% t(normalize(theme_embeddings))
  scored <- score_supplied_themes(chunks, similarities, themes, metadata$file_name, gates)
  scored$assignments$source_path <- metadata$file_path[match(scored$assignments$file_name, metadata$file_name)]
  scored$assignments$source_md5 <- unname(tools::md5sum(scored$assignments$source_path))
  scored$assignments$cache_file <- paste0(vapply(scored$assignments$source_path, safe_cache_name, character(1)), ".txt")
  # Centres for step 07: a strongly assigned PDF's theme (the embedded definition),
  # and every PDF's own mean chunk embedding.
  dir.create(file.path(output, "scout"), recursive = TRUE, showWarnings = FALSE)
  doc_centres <- document_embeddings(embeddings, chunks$file_name)
  theme_centres <- matrix(NA_real_, nrow(doc_centres), ncol(doc_centres), dimnames = list(rownames(doc_centres), NULL))
  assigned <- match(scored$assignments$main_theme, names(themes))
  theme_centres[scored$assignments$file_name[!is.na(assigned)], ] <-
    normalize(theme_embeddings)[assigned[!is.na(assigned)], , drop = FALSE]
  write_document_centres(file.path(output, "scout", "document_centres.rds"), theme_centres, doc_centres)
  docs <- merge(metadata, scored$assignments, by = "file_name", sort = FALSE)
  docs$tone <- vapply(docs$text, classify_tone_fn, character(1))
  types <- do.call(rbind, lapply(docs$text, classify_type))
  docs <- cbind(docs, types)
  docs$theme_strength_percent <- NA_real_ # Cosine thresholds are not probabilities.
  for (d in c("csv", "yaml", "scout", "logs")) dir.create(file.path(output, d), recursive = TRUE, showWarnings = FALSE)
  csv <- function(x, name) utils::write.csv(x, file.path(output, "csv", name), row.names = FALSE, na = "")
  csv(scored$assignments, "SCOUT_Supplied_Assignments.csv")
  csv(scored$scores, "SCOUT_Supplied_Theme_Scores.csv")
  csv(scored$evidence, "SCOUT_Supplied_Evidence.csv")
  csv(docs[, setdiff(names(docs), c("text", "phrase_text")), drop = FALSE], "SCOUT_Document_Reconnaissance.csv")
  csv(data.frame(theme = names(themes), definition = vapply(themes, `[[`, character(1), "description"),
    strongly_assigned_documents = vapply(names(themes), function(t) sum(docs$main_theme == t), integer(1))),
    "SCOUT_Theme_Outline.csv")
  # All supplied themes remain in the codebook, even when none passes the evidence gates.
  yaml::write_yaml(list(themes = terms, reading_types = reading_types, theme_mode = "supplied",
    supplied_theme_definitions = themes, supplied_theme_gates = gates, seed = seed,
    embedding_model = embedding_model,
    scout_note = "Researcher-supplied themes. Absolute cosine, competing-theme margin, and repeated non-overlapping evidence gates; no discovery, renaming, or forced assignment. Scores are not probabilities."),
    file.path(output, "yaml", "02_scout_draft_codebook.yaml"))
  # A paginated report with explicit abstentions, not the discovery-mode report.
  grDevices::cairo_pdf(file.path(output, "scout", "02_scout_corpus_orientation_report.pdf"), width = 8.5, height = 11)
  on.exit(grDevices::dev.off(), add = TRUE)
  y <- 0
  line <- function(text, bold = FALSE) {
    for (part in strwrap(text, width = 100)) {
      if (y < .06) { grid::grid.newpage(); y <<- .95 }
      grid::grid.text(part, x = .06, y = y, just = "left",
        gp = grid::gpar(fontsize = 9, fontface = if (bold) "bold" else "plain"))
      y <<- y - .022
    }
    y <<- y - .01
  }
  line("SCOUT: supplied-theme deductive analysis", TRUE)
  line(sprintf("Gates: cosine >= %.2f; margin >= %.2f; at least %d non-overlapping eligible chunks.",
    gates$min_similarity, gates$min_margin, gates$min_support_chunks))
  line("Conservative initial thresholds, not calibrated confidence probabilities. Inspect evidence CSVs; weak, short, or ambiguous readings remain Unassigned.")
  for (name in names(themes)) line(paste(name, "\u2014", themes[[name]]$description,
    sprintf("(%d strongly assigned readings)", sum(docs$main_theme == name))))
  for (i in seq_len(nrow(docs))) line(paste(docs$file_name[i], "\u2014", docs$main_theme[i], "\u2014", docs$assignment_status[i]))
  invisible(scored)
}
