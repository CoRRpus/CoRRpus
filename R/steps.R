# ============================================================
# R/steps.R
# The five analysis steps as functions, one per step script. run_pipeline()
# starts each in a fresh R process (run_step()); the step scripts 01_*.R to
# 08_*.R call run_step() too, so there is one copy of what a step does.
# Needs the run folder (QRP_RUN_DIR, see run_dir()).
# ============================================================

STEP_IDS <- c("01", "04", "06", "07", "08")

# Runs one step in the current R process: loads the run's config for the step
# and calls the step's work function.
run_step <- function(step){
  step <- match.arg(step, STEP_IDS)
  old <- options(corrpus.step_runner = TRUE)
  on.exit(options(old), add = TRUE)
  tryCatch({
    config <- load_run_config(step)
    switch(step,
      "01" = run_scout_corpus_orientation(
        setNames(lapply(SCOUT_SETTINGS, get_cfg), SCOUT_SETTINGS)),
      "04" = check_inputs(config),
      "06" = step_06(config),
      "07" = step_07(config),
      "08" = {
        check_verify_packages()
        run_verify_cluster_validation(setNames(lapply(VERIFY_SETTINGS, get_cfg), VERIFY_SETTINGS))
      })
  }, error = function(e){
    # An error that reaches the top of a child process is logged here; a script
    # run by hand logs it through options(error) (install_stop_logger()).
    log_hard_stop(step, paste0("Error: ", conditionMessage(root_cause(e))))
    stop(e)
  })
  invisible(step)
}

# The innermost parent of a condition (the cause of a wrapped error).
root_cause <- function(e){
  while(!is.null(e$parent)) e <- e$parent
  e
}

# Fallbacks (YAML step_06_map.fallbacks) are read with get_cfg so the run records them.
# The themes (supplied, or step 01's draft) matter here by name only; reading types
# come from the draft codebook.
step_06 <- function(config){
  settings <- config[intersect(c(READING_MAP_SETTINGS, READING_MAP_OPTIONAL_SETTINGS), names(config))]
  fallbacks <- c("on_pdf_text_error", "on_missing_year", "on_short_year_span")
  settings[fallbacks] <- lapply(fallbacks, get_cfg)
  draft_codebook <- yaml::read_yaml(run_path("01_scout", "yaml", "02_scout_draft_codebook.yaml"))
  run_reading_map(
    settings = settings,
    themes = resolve_themes(config, draft_codebook$themes)$themes,
    reading_types = normalize_keyword_block(draft_codebook$reading_types, "reading_types"),
    files = resolve_files(pdf_root_path(config$pdf_root_dir), config$files)
  )
}

# Top-level settings are read with get_cfg so the run records them; the quote:
# block is resolved and recorded inside run_quote_extraction().
step_07 <- function(config){
  settings <- c(
    setNames(lapply(setdiff(QUOTE_SETTINGS, "quote"), get_cfg), setdiff(QUOTE_SETTINGS, "quote")),
    list(quote = config$quote)
  )
  run_quote_extraction(
    settings = settings,
    files = resolve_files(pdf_root_path(config$pdf_root_dir), config$files)
  )
}

# Step 04: checks the run's inputs before steps 06 to 08 and writes the alert. It
# changes no file in the run folder.
#   - Resolves the run's themes (resolve_themes(): the supplied themes: setting,
#     else step 01's draft) and writes the alert. Steps 06 and 07 resolve them the same way.
#   - Checks that a supplied-themes run's draft codebook matches the settings.
#   - Resolves the file list (resolve_files(): short_cite and year inferred from the
#     file names under shared.pdf_root_dir, with the files: overrides applied) and applies
#     the on_missing_metadata failover to files with no year.
# Inputs, inside the run folder: config/execution_config.yaml and
# 01_scout/yaml/02_scout_draft_codebook.yaml; PDFs under shared.pdf_root_dir.
check_inputs <- function(config){
  on_missing_metadata <- check_failover_setting(
    "on_missing_metadata", get_cfg("on_missing_metadata"), c("nd", "stop"))

  config_path <- run_path("config", "execution_config.yaml")
  scout_path <- run_path("01_scout", "yaml", "02_scout_draft_codebook.yaml")
  fail <- function(...) stop(..., call. = FALSE)

  if(!file.exists(config_path)) fail("Run Config Missing: ", config_path)
  if(!file.exists(scout_path)){
    fail("SCOUT Config Missing: ", scout_path,
         "\nStep 01 writes the draft codebook to <run folder>/01_scout/yaml/.")
  }

  scout <- yaml::read_yaml(scout_path)
  supplied_mode <- length(config$themes) > 0
  if(supplied_mode){
    supplied_terms <- supplied_theme_terms(config$themes)
    if(!identical(scout$theme_mode, "supplied") ||
       !identical(normalize_keyword_block(scout$themes, "themes"),
                  normalize_keyword_block(supplied_terms, "supplied themes")))
      fail("Supplied-theme codebook differs from run settings; rerun step 01.")
  }
  if(is.null(scout$themes)) fail("Themes Missing")
  if(is.null(scout$reading_types)) fail("Reading Types Missing")

  reading_types <- names(normalize_keyword_block(scout$reading_types, "reading_types"))
  themes <- resolve_themes(config, scout$themes)$themes
  files <- resolve_files(pdf_root_path(config$pdf_root_dir), config$files)

  missing_years <- Filter(function(e) is.null(e$year), files)
  if(length(missing_years) > 0){
    cat("Files with no year in the name: ", length(missing_years), "\n", sep = "")
    failover_event("04", "on_missing_metadata", on_missing_metadata,
      paste0(length(missing_years), " of ", length(files), " files have no year in the file name"),
      c(paste0("Marked n.d.: ", paste(vapply(missing_years, function(e) e$file, ""), collapse = "; "), "."),
        "Step 06 plots them as n.d. To fix, add an entry with `file` and `year` under `files:` in your settings file (the `config` argument of run_pipeline()) and start a new run."))
  }

  empty_themes <- names(themes)[lengths(themes) == 0]

  if(supplied_mode){
    alert_add("04", "note", "Supplied themes preserved", c(
      "Step 06 preserves step 01's strong assignments and abstentions; step 08 remains independent."))
  } else {
    theme_lines <- vapply(names(themes), function(nm){
      paste0(nm, " (", length(themes[[nm]]), if(length(themes[[nm]]) == 1) " term)" else " terms)")
    }, "")
    alert_add("04", "suggestion", "Review the generated themes", c(
      paste0("These ", length(themes), " themes come from step 01's draft codebook and have not been reviewed."),
      paste0("Themes: ", paste(theme_lines, collapse = "; "), "."),
      if(length(empty_themes)) paste0("Themes with no terms: ", paste(empty_themes, collapse = ", "), "."),
      paste0("Reading types: ", paste(reading_types, collapse = ", "), "."),
      "Draft codebook: 01_scout/yaml/02_scout_draft_codebook.yaml in the run folder.",
      "After review, put the themes under themes: in your settings file (the `config` argument of run_pipeline()) or pass them as `themes =`; the next run then scores the readings against them (supplied mode)."))
  }

  cat("Inputs checked.\n")
  cat("SCOUT source:  ", basename(scout_path), "\n", sep = "")
  cat("Themes taken from ", if(supplied_mode) "the supplied themes: setting" else "SCOUT", ": ", length(themes), "\n", sep = "")
  cat("Current PDFs discovered: ", length(files), "\n", sep = "")
  cat("Metadata needing human review: ", length(missing_years), "/", length(files), "\n", sep = "")
  if(length(empty_themes) > 0){
    cat("Warning: Empty theme(s) preserved: ", paste(empty_themes, collapse = ", "), "\n", sep = "")
  }
  if(length(missing_years) > 0){
    cat("Warning: Some files have no detected year and were marked n.d.:\n")
    for(e in missing_years) cat("  - ", e$file, " -> ", e$short_cite, "\n", sep = "")
    cat("Action needed: add an entry for each under 'files:' in your settings file (the `config` argument of run_pipeline()) with ",
        "'file' and 'year' (and 'short_cite'), and start a new run. Step 06 stops if no file has a year.\n", sep = "")
  }
  invisible(NULL)
}
