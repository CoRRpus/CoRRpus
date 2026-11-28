# ============================================================
# R/reading_map.R
# Step 06: the reading map. Each PDF carries the theme step 01 assigned to it and
# a reading type, and is plotted by publication year. Step 06 assigns no themes
# of its own.
#
# run_reading_map()   reads the PDFs and step 01's themes, writes the CSV and PDF
# build_reading_map() one row per PDF, audits and plot positions (no file access)
# plot_reading_map()  the ggplot of that table
#
# Loaded with source("R/reading_map.R") from the project root, after R/utils.R and
# R/file_metadata.R. The caller attaches tidyverse, fs, pdftools and
# yaml, and sources R/supplied_themes.R (run_reading_map reads step 01's
# themes through it). Reads and writes only inside the run folder, run_dir().
# ============================================================

# Settings run_reading_map() needs from the step-06 config; each must be present.
READING_MAP_SETTINGS <- c(
  "pdf_root_dir", "ocr_fallback_threshold",
  "on_pdf_text_error", "on_missing_year", "on_short_year_span",
  "bubble_size_min", "bubble_size_max", "alpha", "label_font_size", "max_labels",
  "seed", "figure_width", "figure_height"
)

# Settings that may be absent or NULL; a missing title falls back to a default.
READING_MAP_OPTIONAL_SETTINGS <- c("plot_title", "plot_subtitle")

# Plot position of an undated reading: this many years before the oldest dated
# one. Written to the plot_year column; the plot caption repeats it in words.
UNDATED_YEAR_OFFSET <- 1

# A dated corpus spanning fewer years than this triggers on_short_year_span
# (warn or stop). The threshold changes no output column.
MIN_YEAR_SPAN <- 2

# Relevance given to a reading with no step 01 relevance and to one whose theme
# is not in the configured themes; it sets bubble size and theme order.
MISSING_RELEVANCE <- 0

# Time limit for the label layout of the reading map, high enough never to bind.
REPEL_MAX_SECONDS <- 600

# Readings sharing a year and a theme are spread evenly across +/- this many
# years so their bubbles do not overlap. A lone reading stays at its year.
SAME_YEAR_SPREAD <- 0.35

# The year axis extends this many years beyond the earliest and latest plotted year.
YEAR_AXIS_PADDING <- 2

# Reading type colours, assigned in the order the types are listed and reused
# when there are more types than colours.
READING_TYPE_PALETTE <- c(
  "#6FA87B", "#D8B25C", "#5B84B1", "#D97A6C", "#9B7EBD", "#8FA3BF", "#A6A6A6"
)

#' Check the step-06 settings
#'
#' @param settings Named list of settings (see READING_MAP_SETTINGS).
#' @return `settings`, after stopping on a missing key or an invalid fallback value.
#' @noRd
check_reading_map_settings <- function(settings){

  missing <- setdiff(READING_MAP_SETTINGS, names(settings))
  if(length(missing) > 0){
    stop("Reading map settings missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }

  settings$on_pdf_text_error <- check_failover_setting(
    "on_pdf_text_error", settings$on_pdf_text_error, c("ocr", "stop"))
  settings$on_missing_year <- check_failover_setting(
    "on_missing_year", settings$on_missing_year, c("nd", "stop"))
  settings$on_short_year_span <- check_failover_setting(
    "on_short_year_span", settings$on_short_year_span, c("warn", "stop"))

  settings

}

# Publication year of each PDF before any text is read, in the order the per-PDF
# step uses: config year, label (short_cite or inferred), file name. NA when none.
reading_map_preflight_years <- function(pdf_files, config_files){

  vapply(
    unname(pdf_files),
    function(p){
      entry <- match_file_metadata(p, config_files)
      label <- entry$short_cite
      if(is.null(label) || !nzchar(label)){
        label <- infer_file_metadata(p)$short_cite
      }
      candidates <- c(
        if(!is.null(entry$year)) as.character(entry$year),
        extract_year_from_text(label),
        extract_year_from_text(basename(p))
      )
      years <- vapply(candidates, parse_numeric_year, numeric(1), USE.NAMES = FALSE)
      years <- years[!is.na(years)]
      if(length(years) > 0) years[1] else NA_real_
    },
    numeric(1)
  )

}

# Prints how many PDFs match an entry in the config's files: list.
audit_config_files <- function(pdf_files, config_files){

  current_pdf_keys <- map_chr(pdf_files, normalize_file_key)

  config_pdf_keys <- map_chr(
    config_files,
    function(entry){
      if(is.null(entry$file)){
        return(NA_character_)
      }
      normalize_file_key(entry$file)
    }
  )

  config_pdf_keys <- config_pdf_keys[!is.na(config_pdf_keys)]

  matched_config_count <- sum(current_pdf_keys %in% config_pdf_keys)

  cat("\n====================================\n")
  cat("CONFIG FILE METADATA AUDIT\n")
  cat("====================================\n")
  cat("Current PDFs discovered:", length(current_pdf_keys), "\n")
  cat("Config file metadata entries:", length(config_pdf_keys), "\n")
  cat("Current PDFs matched in config:", matched_config_count, "\n")

  if(length(config_pdf_keys) > 0 &&
     matched_config_count == 0){

    cat(
      "\nWARNING: Existing YAML file metadata does not match the current PDF corpus.",
      "\nSLRME will infer short citations and years from filenames.\n"
    )

  }

  if(length(config_pdf_keys) > 0 &&
     matched_config_count > 0 &&
     matched_config_count < length(current_pdf_keys)){

    cat(
      "\nWARNING: YAML file metadata only partially matches the current PDF corpus.",
      "\nUnmatched PDFs will use filename-inferred citation/year metadata.\n"
    )

  }

  invisible(NULL)

}

# The type whose keywords appear most often in the text. Ties, including zero
# hits, go to the first listed type; with no types the result is "General" (the
# type audit in build_reading_map then stops the run).
pick_reading_type <- function(document_text, reading_types){

  best_reading_type <- "General"

  best_type_score <- -Inf

  for(type_name in names(reading_types)){

    type_terms <- reading_types[[type_name]]

    type_hits <- sum(
      map_dbl(
        type_terms,
        ~ str_count(
          str_to_lower(document_text),
          fixed(str_to_lower(.x))
        )
      )
    )

    if(type_hits > best_type_score){
      best_type_score <- type_hits
      best_reading_type <- type_name
    }

  }

  best_reading_type

}

#' Build the reading map table
#'
#' One row per PDF: label, year, theme, reading type and relevance, then the
#' audits, the plot positions, the theme order and the bubble sizes. Stops when a
#' label is only a file code, a reading type is unknown or no year can be read from
#' a corpus that is not undated. Prints its audits.
#'
#' @param texts Data frame with `file_name` and `text` (body text), one row per PDF.
#' @param doc_themes Data frame with `file_name`, `theme`, `relevance` and, in
#'   supplied mode, `assignment_status`.
#' @param themes Configured themes (named list); only the names are used.
#' @param reading_types Reading types (named list of keyword vectors).
#' @param files The config's files: entries (list of lists with `file`, and
#'   optionally `short_cite` and `year`), or an empty list.
#' @param settings Named list; this function uses `on_short_year_span`,
#'   `bubble_size_min` and `bubble_size_max`.
#' @param supplied TRUE when `doc_themes` are supplied-mode assignments. Their
#'   themes are kept as they are; otherwise a theme not in `themes` becomes
#'   Unassigned.
#' @param undated TRUE when no PDF has a publication year; the x position is then
#'   the alphabetical rank of the label.
#' @return The table, with `theme` a factor ordered by mean relevance.
#' @noRd
build_reading_map <- function(texts, doc_themes, themes, reading_types, files,
                              settings, supplied, undated){

  config_files <- get_config_files_safe(files)

  relationship_df <- list()

  for(i in seq_len(nrow(texts))){

    best_reading_type <- pick_reading_type(texts$text[i], reading_types)

    # Label and year: the config short_cite if present, else a name from the file.
    matched_entry <- match_file_metadata(texts$file_name[i], config_files)

    final_label <- infer_file_metadata(texts$file_name[i])$short_cite

    metadata_source <- "filename_inference"

    if(!is.null(matched_entry) &&
       !is.null(matched_entry$short_cite) &&
       nzchar(matched_entry$short_cite)){

      final_label <- matched_entry$short_cite
      metadata_source <- "yaml_short_cite"

    }

    # Year order: config year, then the label, then file name, then "n.d.".
    year_label <- NA_character_

    if(!is.null(matched_entry) &&
       !is.null(matched_entry$year) &&
       !is.na(matched_entry$year)){

      year_label <- as.character(matched_entry$year)

    }

    if(is.na(year_label)){
      year_label <- extract_year_from_text(final_label)
    }

    if(is.na(year_label)){
      year_label <- extract_year_from_text(texts$file_name[i])
    }

    if(is.na(year_label)){
      year_label <- "n.d."
    }

    relationship_df[[i]] <- tibble(
      file_name = texts$file_name[i],
      label = final_label,
      year = parse_numeric_year(year_label),
      year_label = year_label,
      theme = doc_themes$theme[match(texts$file_name[i], doc_themes$file_name)],
      reading_type = best_reading_type,
      relevance = doc_themes$relevance[match(texts$file_name[i], doc_themes$file_name)],
      metadata_source = metadata_source
    )

  }

  relationship_df <- bind_rows(relationship_df)

  # A theme that is not one of the configured themes (for example a reviewed
  # theme list that differs from step 01's) is shown as Unassigned: rerun step 01
  # with those themes (supplied-theme mode) to assign documents to them.
  relationship_df$relevance[is.na(relationship_df$relevance)] <- MISSING_RELEVANCE
  if(!supplied){
    not_configured <- !relationship_df$theme %in% names(themes)
    if(any(not_configured)){
      warning(
        sum(not_configured), " of ", nrow(relationship_df), " readings have a step 01 theme that is not in the ",
        "configured themes; they are shown as Unassigned. Rerun step 01 with the reviewed themes.",
        call. = FALSE
      )
    }
    relationship_df$theme[not_configured] <- UNASSIGNED_THEME
    relationship_df$relevance[not_configured] <- MISSING_RELEVANCE
    relationship_df$assignment_status <- ifelse(not_configured, "theme_not_in_config", "step_01_assignment")
  } else {
    relationship_df$assignment_status <- doc_themes$assignment_status[match(relationship_df$file_name, doc_themes$file_name)]
  }

  # Label audit: stops if a label is only a file code; reports guessed labels.
  bad_labels <- relationship_df |>
    filter(str_detect(label, "^L\\d+R\\d+$"))

  if(nrow(bad_labels) > 0){

    print(
      bad_labels |>
        select(file_name, label, metadata_source)
    )

    stop(
      "Label audit failed: one or more plotted labels are file IDs instead of citation labels."
    )

  }

  metadata_audit <- relationship_df |>
    count(metadata_source, name = "n")

  cat("\n====================================\n")
  cat("METADATA SOURCE AUDIT\n")
  cat("====================================\n")

  print(metadata_audit)

  yaml_unmatched <- relationship_df |>
    filter(metadata_source == "filename_inference")

  if(nrow(yaml_unmatched) > 0){

    cat("\nWARNING: Some plotted labels were inferred from filenames because YAML metadata did not match current PDFs.\n")

    print(
      yaml_unmatched |>
        select(file_name, label, year_label, metadata_source)
    )

  }

  # Reading type audit: stops if any assigned type is not in the config.
  unknown_reading_types <- setdiff(
    unique(as.character(relationship_df$reading_type)),
    names(reading_types)
  )

  if(length(unknown_reading_types) > 0){

    stop(
      paste(
        "Reading type audit failed: unknown reading type(s):",
        paste(unknown_reading_types, collapse = ", ")
      )
    )

  }

  relationship_df$relevance <- as.numeric(relationship_df$relevance)

  # Undated readings are plotted one year before the earliest dated one.
  real_years <- relationship_df$year[!is.na(relationship_df$year)]

  if(length(real_years) == 0 && !undated){

    stop(
      "Timeline audit failed: no valid publication years were found from YAML, labels, or filenames."
    )

  }

  if(undated){

    # No dates: the x position is each reading's rank in alphabetical label order.
    relationship_df$plot_year <- match(
      relationship_df$label,
      sort(unique(relationship_df$label))
    )

  } else {

    oldest_real_year <- min(real_years, na.rm = TRUE)

    youngest_real_year <- max(real_years, na.rm = TRUE)

    relationship_df$plot_year <- relationship_df$year

    relationship_df$plot_year[is.na(relationship_df$plot_year)] <-
      oldest_real_year - UNDATED_YEAR_OFFSET

  }

  relationship_df$year_label[is.na(relationship_df$year)] <- "n.d."

  year_span <- if(undated) NA_real_ else youngest_real_year - oldest_real_year

  if(!undated && year_span < MIN_YEAR_SPAN){

    failover_event("06", "on_short_year_span", settings$on_short_year_span,
                   paste0("Publication year span is only ", year_span, " year(s)"),
                   "Check the filename or YAML year metadata if this seems wrong.")
    warning(
      paste0(
        "Timeline warning: publication year span is only ",
        year_span,
        " year(s). Check filename/YAML metadata if this seems wrong."
      )
    )

  }

  # Themes sorted by mean relevance; the highest is at the top of the plot.
  theme_order <- relationship_df |>
    group_by(theme) |>
    summarise(total_strength = mean(relevance)) |>
    arrange(desc(total_strength)) |>
    pull(theme)

  relationship_df$theme <- factor(relationship_df$theme, levels = rev(theme_order))

  # Bubble size: relevance mapped onto bubble_size_min..bubble_size_max.
  relationship_df <- relationship_df |>
    mutate(
      relevance_scaled = scales::rescale(
        relevance,
        to = c(settings$bubble_size_min, settings$bubble_size_max)
      )
    )

  relationship_df <- relationship_df |>
    group_by(plot_year, theme) |>
    mutate(
      plot_year_jitter = plot_year +
        if(n() == 1) 0 else seq(-SAME_YEAR_SPREAD, SAME_YEAR_SPREAD, length.out = n())
    ) |>
    ungroup()

  cat("\n====================================\n")
  cat("YEAR VALIDATION\n")
  cat("====================================\n")

  print(
    relationship_df |>
      arrange(plot_year) |>
      select(label, year_label, plot_year, theme)
  )

  relationship_df

}

#' Plot the reading map
#'
#' @param map The table from build_reading_map().
#' @param reading_types Reading types (named list); their order sets the colours.
#' @param settings Named list; uses `alpha`, `label_font_size`, `max_labels`,
#'   `seed` and, if present, `plot_title` and `plot_subtitle`.
#'   `max_labels` is ggrepel's max.overlaps: a label is dropped when it would
#'   overlap more than this many other items. It does not cap the label count.
#' @param undated TRUE when the x axis is the alphabetical rank, not a year.
#' @return A ggplot.
#' @noRd
plot_reading_map <- function(map, reading_types, settings, undated){

  reading_type_levels <- names(reading_types)

  reading_type_colors <- stats::setNames(
    rep_len(READING_TYPE_PALETTE, length(reading_type_levels)),
    reading_type_levels
  )

  xmin <- min(map$plot_year, na.rm = TRUE) - YEAR_AXIS_PADDING
  xmax <- max(map$plot_year, na.rm = TRUE) + YEAR_AXIS_PADDING

  ggplot(
    map,
    aes(
      x = plot_year_jitter,
      y = theme
    )
  ) +

    geom_point(
      aes(
        size = relevance_scaled,
        color = reading_type
      ),
      alpha = settings$alpha
    ) +

    geom_point(
      aes(
        size = relevance_scaled,
        color = reading_type
      ),
      alpha = settings$alpha * 0.44
    ) +

    scale_color_manual(
      values = reading_type_colors,
      drop = FALSE
    ) +

    ggrepel::geom_text_repel(
      aes(
        label = label
      ),
      size = settings$label_font_size,
      max.overlaps = settings$max_labels,
      seed = settings$seed,
      # ggrepel stops after 0.5 s by default, so the layout of a crowded map would
      # depend on machine speed; the iteration limit (max.iter) ends it instead.
      max.time = REPEL_MAX_SECONDS,
      box.padding = 0.5,
      point.padding = 0.3,
      segment.alpha = 0.5
    ) +

    scale_size_identity() +

    scale_x_continuous(
      limits = c(xmin, xmax),
      breaks = if(undated) NULL else scales::pretty_breaks(n = 12)
    ) +

    theme_minimal(
      base_size = 14
    ) +

    labs(
      title =
        ifelse(
          is.null(settings$plot_title),
          "CoRRpus Temporal Mapping of Main Themes",
          settings$plot_title
        ),

      subtitle =
        ifelse(
          is.null(settings$plot_subtitle),
          "CoRRpus Reading Map",
          settings$plot_subtitle
        ),

      caption =
        paste(
          "Bubble size proportional to thematic relationship strength.",
          if(undated) "No publication years found: readings are ordered alphabetically by label."
          else "n.d. sources plotted one year prior to earliest dated source.",
          sep = "\n"
        ),

      x =
        if(undated) "Reading (alphabetical order)" else "Publication Year",

      y =
        "Dominant Theme",

      color =
        "Reading Type"
    ) +

    theme(
      plot.title =
        element_text(
          face = "bold",
          size = 20,
          hjust = 0.5
        ),

      plot.subtitle =
        element_text(
          size = 12,
          hjust = 0.5
        ),

      plot.caption =
        element_text(
          size = 9,
          color = "grey40",
          hjust = 0
        ),

      axis.title =
        element_text(
          face = "bold"
        ),

      axis.text.y =
        element_text(
          face = "bold"
        ),

      legend.position =
        "right",

      panel.grid.major.y =
        element_line(
          color = "grey85",
          linewidth = 0.3
        ),

      panel.grid.major.x =
        element_line(
          color = "grey92",
          linewidth = 0.2
        ),

      panel.grid.minor =
        element_blank()
    )

}

#' Run step 06
#'
#' Finds the PDFs under `settings$pdf_root_dir`, checks that the corpus has
#' publication years, reads the body text (shared cache, OCR if needed), reads step
#' 01's document themes (discovery mode) or audited assignments (supplied mode),
#' and writes the reading map CSV and figure to <run folder>/06_map/.
#'
#' @details Called by [run_pipeline()], which creates the run folder, writes the run's
#' config and runs each step in its own R process. It is not meant to be called directly: it
#' needs the run folder (see [run_dir()]) and the embedding model. See the package vignette
#' for an end-to-end run.
#'
#' @param settings Named list with the keys in READING_MAP_SETTINGS (and optionally
#'   plot_title and plot_subtitle). There are no defaults here; they come from
#'   pipeline_defaults() through the run's config.
#' @param themes Configured themes (named list); only the names are used.
#' @param reading_types Reading types (named list of keyword vectors).
#' @param files The config's files: entries, or an empty list.
#' @return Invisibly, a list with the table (`map`), the plot (`plot`) and the
#'   paths of the CSV (`csv`) and figure (`pdf`).
#' @examples
#' \dontrun{
#' # Needs the embedding model; runs step 06 of a run folder.
#' run_pipeline(input = "pdfs", output_dir = "runs", steps = "06")
#' }
#' @export
run_reading_map <- function(settings, themes, reading_types, files = list()){

  settings <- check_reading_map_settings(settings)

  csv_path <- run_path("06_map", "csv", "06_slrme_reading_map.csv")
  pdf_path <- run_path("06_map", "figures", "06_slrme_reading_map.pdf")

  walk(dirname(c(pdf_path, csv_path)), dir_create)

  pdf_files <- fs::dir_ls(
    path = settings$pdf_root_dir,
    recurse = TRUE,
    regexp = "\\.pdf$"
  ) |> drop_skipped_pdfs()

  cat("\n====================================\n")
  cat("PDF FILES DISCOVERED:",
      length(pdf_files), "\n")
  cat("====================================\n")

  if(length(pdf_files) == 0){
    stop(
      paste0(
        "No PDF files discovered in pdf_root_dir: ",
        settings$pdf_root_dir
      )
    )
  }

  config_files <- get_config_files_safe(files)

  # Stops early, before slow OCR, if no PDF has a year; warns listing those that
  # have none. With no year for any PDF the map has no time axis: on_missing_year
  # stop halts the run, nd plots the readings in alphabetical order.
  preflight_year <- reading_map_preflight_years(pdf_files, config_files)

  undated <- all(is.na(preflight_year))

  if(anyNA(preflight_year)){
    failover_event("06", "on_missing_year", settings$on_missing_year,
                   paste0(sum(is.na(preflight_year)), " of ", length(pdf_files),
                          " PDFs have no publication year; ",
                          if(undated) "plotted in alphabetical order instead of by year" else "plotted as n.d."),
                   paste("Files:", paste(basename(pdf_files[is.na(preflight_year)]), collapse = ", ")))
    warning(
      sum(is.na(preflight_year)), " of ", length(pdf_files),
      " PDFs have no year and will be plotted as n.d.: ",
      paste(utils::head(basename(pdf_files[is.na(preflight_year)]), 10), collapse = ", "),
      if(sum(is.na(preflight_year)) > 10) ", ..." else "",
      call. = FALSE
    )
  }

  texts <- map_dfr(
    pdf_files,
    function(pdf){

      # Same text cache and body segmentation as steps 01, 07 and 08.
      extraction <- extract_text_cached(
        pdf, "06", settings$on_pdf_text_error, settings$ocr_fallback_threshold
      )

      tibble(
        file_name = basename(pdf),
        text = clean_text(analysis_body(pdf, extraction$text, step = "06")$body)
      )

    }
  )

  cat("\n====================================\n")
  cat("READING STEP 01 THEMES\n")
  cat("====================================\n")

  audit_config_files(pdf_files, config_files)

  # Step 01 is the only source of a document's theme. Discovery mode reads its
  # document themes; supplied mode reads its audited assignments.
  analysed <- scout_analysed_files(run_dir())
  note_unanalysed_documents("06", setdiff(texts$file_name, analysed), nrow(texts))
  texts <- texts[texts$file_name %in% analysed, , drop = FALSE]
  supplied_assignments <- load_supplied_assignments(run_dir(), texts$file_name)
  doc_themes <- if(is.null(supplied_assignments)){
    read_scout_document_themes(run_dir(), texts$file_name)
  } else {
    data.frame(
      file_name = supplied_assignments$file_name,
      theme = supplied_assignments$main_theme,
      relevance = supplied_assignments$raw_semantic_score,
      assignment_status = supplied_assignments$assignment_status
    )
  }

  map <- build_reading_map(
    texts, doc_themes, themes, reading_types, files, settings,
    supplied = !is.null(supplied_assignments), undated = undated
  )

  write_csv(map, csv_path)

  cat("\n====================================\n")
  cat("GENERATING STRATEGIC READING MAP\n")
  cat("====================================\n")

  p <- plot_reading_map(map, reading_types, settings, undated)

  ggsave(
    filename = pdf_path,
    device = grDevices::cairo_pdf,
    plot = p,
    width = settings$figure_width,
    height = settings$figure_height
  )

  cat("\n====================================\n")
  cat("DONE\n")
  cat("====================================\n")

  cat("\nOUTPUT FILES:\n")

  cat("PDF:\n")

  cat(
    pdf_path,
    "\n\n"
  )

  cat("CSV:\n")

  cat(
    csv_path,
    "\n"
  )

  invisible(list(map = map, plot = p, csv = csv_path, pdf = pdf_path))

}
