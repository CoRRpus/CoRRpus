# ============================================================
# R/run_pipeline.R
# run_pipeline(): a whole run in a new run folder, or some steps in an existing
# one. Steps 01, 04, 06, 07 and 08 each run in their own R process.
# ============================================================

# Fixed convention: intake reads the first N pages of each PDF for author and date.
INTAKE_MAX_FRONT_PAGES <- 3L

#' Run the pipeline
#'
#' Prepares the PDFs of a corpus (intake, step 00) and runs the analysis steps
#' 01, 04, 06, 07 and 08 in a new run folder under `output_dir`, or runs some
#' steps again in an existing run folder. Every step runs in its own fresh R
#' process, with its console output in `logs/<step>_console.log` in the run
#' folder. See `vignette("curiosity-cabinet")` for a finished run.
#'
#' The run folder holds `config/execution_config.yaml` (the settings of the run:
#' [pipeline_defaults()] with `config` and `profile` applied), the step outputs
#' (`01_scout/`, `06_map/`, `07_quotes/`, `08_verify/`), `logs/`, `alert.md`
#' (failovers and hard stops to review), `provenance/` and `run_info.yaml`.
#' Original PDFs are never changed. Nothing is written outside `output_dir`
#' (and `cache_dir`).
#'
#' The embedding steps need the ONNX runtime and the embedding model, which are
#' installed outside this package; [check_pipeline_setup()] reports what is missing.
#'
#' @param input Folder of PDFs: all in one folder, or one subfolder level (for
#'   example `L1` to `L7`). `NULL` skips intake: the PDFs are then the ones the
#'   settings name in `shared.pdf_root_dir`.
#' @param output_dir Folder in which the new run folder is created; required
#'   unless `run` is given.
#' @param run An existing run folder: run `steps` there again. Intake, `profile`,
#'   `config`, `themes` and `bibliography` do not apply.
#' @param steps Which of `"01"`, `"04"`, `"06"`, `"07"` and `"08"` to run, in
#'   that order.
#' @param profile A profile: the path of a YAML file, the name of a profile shipped
#'   with the package (for example `"example_quote_patterns"`), or a named list (see
#'   [read_profile()]).
#' @param config Path of a YAML file with the project's own settings
#'   (the `user_config` of [write_run_config()]); `NULL` for the defaults only.
#' @param themes `NULL` to let step 01 discover the themes, or the researcher's
#'   themes (a named list, or the path of a YAML file) to run in supplied-theme mode.
#'   Themes set in `config` or `profile` also make a supplied-theme run.
#' @param bibliography Character vector of local `.csv`, `.ris` or `.bib` files
#'   for intake's author and date matching.
#' @param prepare_only When `TRUE`, stop after intake.
#' @param cache_dir Folder for the embedding cache, shared by the runs that use
#'   it. The default is `file.path(output_dir, "cache")`. `NULL` keeps the
#'   settings' own relative path `cache/embeddings`, resolved from the working
#'   directory.
#' @return The run folder path, invisibly.
#' @examples
#' \dontrun{
#' # A full run needs the embedding model and takes about 16 minutes.
#' src <- system.file("extdata", package = "CoRRpus")
#' out <- file.path(tempdir(), "corrpus_runs")
#' if (isTRUE(all(check_pipeline_setup()$status == "ok"))) {
#'   run <- run_pipeline(src, out)
#' }
#' }
#' @export
run_pipeline <- function(input = NULL, output_dir = NULL, run = NULL,
                         steps = STEP_IDS, profile = NULL, config = NULL,
                         themes = NULL, bibliography = NULL, prepare_only = FALSE,
                         cache_dir = if(!is.null(output_dir)) file.path(output_dir, "cache")){
  steps <- as.character(steps)
  if(!all(steps %in% STEP_IDS)){
    stop("Unknown step(s): ", paste(setdiff(steps, STEP_IDS), collapse = ", "),
         ". Valid steps: ", paste(STEP_IDS, collapse = ", "), call. = FALSE)
  }
  steps <- STEP_IDS[STEP_IDS %in% steps]
  profile_path <- if(is.character(profile) && length(profile) == 1L) profile else NULL
  if(!is.null(profile)) read_profile(profile)

  if(is.null(run)){
    if(is.null(output_dir)){
      stop("Give `output_dir` for a new run, or `run` for an existing one.", call. = FALSE)
    }
    if(is.null(input)){
      if(!is.null(themes) || !is.null(bibliography) || prepare_only){
        stop("`themes`, `bibliography` and `prepare_only` belong to intake, which needs `input`.", call. = FALSE)
      }
      run_folder <- new_run_folder(output_dir, profile, config, cache_dir)
    } else {
      run_folder <- prepare_run(input, output_dir, profile, config, themes, bibliography,
                                prepare_only, cache_dir)
      if(prepare_only) return(invisible(run_folder))
    }
  } else {
    if(!is.null(input) || !is.null(profile) || !is.null(config) || !is.null(themes) ||
       !is.null(bibliography) || prepare_only){
      stop("`run` reruns steps in an existing run folder, which already has its input and config; ",
           "do not also give input, profile, config, themes, bibliography or prepare_only.", call. = FALSE)
    }
    if(!dir.exists(run)) stop("Run folder not found: ", run, call. = FALSE)
    run_folder <- normalizePath(run)
  }
  run_steps(run_folder, steps, profile_path, config_path = config)
  invisible(run_folder)
}

# Lists the PDFs under `input` and tells whether they are flat or segmented.
inspect_input <- function(input){
  input <- normalizePath(input, mustWork = TRUE)
  files <- sort(list.files(input, "\\.pdf$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE))
  if(!length(files)) stop("No PDFs found in ", input, call. = FALSE)
  relative <- substring(files, nchar(input) + 2L)
  # Flat: every PDF at the top level. Segmented: every PDF one folder down (e.g. L1-L7).
  depth <- lengths(strsplit(relative, "/", fixed = TRUE))
  if(all(depth == 1L)){
    layout <- "flat"
    groups <- character()
  } else if(all(depth == 2L)){
    layout <- "segmented"
    groups <- sort(unique(sub("/.*$", "", relative)))
  } else {
    stop("Input must be flat (all PDFs in one folder) or segmented (all PDFs one folder down, ",
         "e.g. L1-L7), not a mix of levels", call. = FALSE)
  }
  message("Input layout: ", layout, "; ", length(files), " PDFs",
          if(layout == "segmented") paste0(" (", paste0(groups, "=", table(sub("/.*$", "", relative))[groups], collapse = ", "), ")"))
  list(input = input, files = files, relative = relative, layout = layout, groups = groups)
}

# The profile with the embedding cache folder added to the three step blocks, so no
# path in the run's settings depends on the working directory. NULL cache_dir keeps
# the settings' own relative path.
profile_with_cache <- function(profile, cache_dir){
  if(is.null(cache_dir)) return(profile)
  embeddings <- file.path(normalizePath(cache_dir, mustWork = FALSE), "embeddings")
  utils::modifyList(read_profile(profile), list(
    step_01_scout = list(scout_embedding_cache_dir = embeddings),
    step_07_quotes = list(quote_embedding_cache_dir = embeddings),
    step_08_verify = list(verify_embedding_cache_dir = embeddings)))
}

# A run folder for PDFs that are already prepared (no intake): the config only; the
# PDFs come from shared.pdf_root_dir in the settings.
new_run_folder <- function(output_dir, profile, config, cache_dir){
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  run <- file.path(normalizePath(output_dir), format(Sys.time(), "%Y%m%d_%H%M%S"))
  if(dir.exists(run)) stop("Run folder already exists: ", run, call. = FALSE)
  dir.create(file.path(run, "config"), recursive = TRUE)
  dir.create(file.path(run, "logs"))
  write_run_config(file.path(run, "config", "execution_config.yaml"),
                   profile = profile_with_cache(profile, cache_dir),
                   user_config = if(is.null(config)) character() else config)
  run
}

# Intake: checks the input, creates the run folder, writes the config and the
# provenance, and prepares the PDFs. Returns the run folder.
prepare_run <- function(input, output_dir, profile, config, themes, bibliography,
                        prepare_only, cache_dir){
  bib_files <- if(length(bibliography)) normalizePath(bibliography, mustWork = TRUE) else character()
  found <- inspect_input(input)
  input <- found$input
  files <- found$files
  relative <- found$relative
  layout <- found$layout
  groups <- found$groups

  audit <- check_pipeline_setup(prepare_only = prepare_only)
  failed <- !setup_passed(audit$status)
  if(any(failed)) stop("Setup check failed; resolve the items listed above before intake.", call. = FALSE)

  # OCR needs the optional tesseract and png packages; without them intake reads the text layer only.
  ocr <- ocr_available()
  if(!ocr){
    message("tesseract or png is not installed, so intake runs without OCR: a PDF with no text layer stops the run, ",
            "and an author missing from the text layer is not looked for in the page image.")
  }

  supplied_themes <- NULL
  if(!is.null(themes)){
    theme_input <- if(is.character(themes)) yaml::read_yaml(themes) else themes
    if(!is.null(theme_input$themes)) theme_input <- theme_input$themes
    supplied_themes <- validate_supplied_themes(theme_input)
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  run <- file.path(normalizePath(output_dir), paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_full"))
  if(dir.exists(run)) stop("Run already exists: ", run, call. = FALSE)
  for(d in c("config", "logs", "provenance")) dir.create(file.path(run, d), recursive = TRUE)
  message("Run folder: ", run)

  settings_profile <- profile_with_cache(profile, cache_dir)
  config_source <- tempfile(fileext = ".yaml")
  on.exit(unlink(config_source), add = TRUE)
  write_run_config(config_source, profile = settings_profile,
                   user_config = if(is.null(config)) character() else config)
  cfg <- yaml::read_yaml(config_source)

  # Themes set in the config or the profile make the run a supplied-theme run,
  # unless `themes` gives others.
  if(is.null(supplied_themes) && length(cfg$themes) > 0L){
    supplied_themes <- validate_supplied_themes(cfg$themes)
  }
  theme_mode <- if(is.null(supplied_themes)) "discovery" else "supplied"
  cfg$shared$pdf_root_dir <- file.path(run, "00_intake", "pdfs")
  # Edit the written text in place so the rest of the config keeps its layout.
  config_lines <- readLines(config_source, warn = FALSE)
  root_line <- grep("^  pdf_root_dir:", config_lines)
  if(length(root_line) != 1L) stop("Expected one shared pdf_root_dir setting", call. = FALSE)
  config_lines[root_line] <- paste0("  ", trimws(yaml::as.yaml(
    list(pdf_root_dir = cfg$shared$pdf_root_dir))))
  writeLines(config_lines, file.path(run, "config", "execution_config.yaml"))

  provenance <- file.path(run, "provenance")
  utils::write.csv(audit, file.path(provenance, "dependency_audit.csv"), row.names = FALSE)
  yaml::write_yaml(list(package = "CoRRpus",
                        version = as.character(utils::packageVersion("CoRRpus")),
                        git_commit = git_commit()),
                   file.path(provenance, "package.yaml"))
  if(nzchar(resolve_profile(profile))){
    file.copy(resolve_profile(profile), file.path(provenance, basename(resolve_profile(profile))))
  }
  if(length(bib_files)){
    utils::write.csv(data.frame(path = bib_files, md5 = unname(tools::md5sum(bib_files))),
                     file.path(provenance, "bibliography_md5.csv"), row.names = FALSE)
  }
  input_md5 <- unname(tools::md5sum(files))
  utils::write.csv(data.frame(path = relative, md5 = input_md5),
                   file.path(provenance, "input_md5.csv"), row.names = FALSE)
  installed <- utils::installed.packages()
  utils::write.csv(installed[, c("Package", "Version", "LibPath"), drop = FALSE],
                   file.path(provenance, "packages.csv"), row.names = FALSE)
  writeLines(utils::capture.output(utils::sessionInfo()), file.path(provenance, "sessionInfo.txt"))
  yaml::write_yaml(list(input = input, layout = layout, groups = as.list(groups), seed = cfg$shared$seed,
                        intake_operation = "copy", date_policy = "print_preferred",
                        max_front_pages = INTAKE_MAX_FRONT_PAGES, ocr = ocr, language = "eng",
                        prepare_only = prepare_only, theme_mode = theme_mode,
                        bibliography = as.list(bib_files)),
                   file.path(provenance, "invocation.yaml"))

  log <- file(file.path(run, "logs", "00_console.log"), open = "wt")
  sink(log, split = TRUE)
  sink(log, type = "message")
  results <- tryCatch(run_intake(input, operation = "copy",
    output_dir = cfg$shared$pdf_root_dir, audit_dir = file.path(run, "00_intake", "audit"),
    max_front_pages = INTAKE_MAX_FRONT_PAGES, ocr = ocr, language = "eng", refresh = TRUE,
    date_policy = "print_preferred",
    bibliography = if(length(bib_files)) bib_files), finally = {
      sink(type = "message"); sink(); close(log)
    })
  if(any(results$status == "error") || nrow(results) != length(files)){
    stop("Intake incomplete; see 00_intake/audit/Pipeline_00_results.csv in ", run, call. = FALSE)
  }
  if(!identical(unname(tools::md5sum(files)), input_md5)) stop("Original PDFs changed during intake", call. = FALSE)
  if(!identical(unname(tools::md5sum(results$destination)), results$source_md5)){
    stop("Prepared PDF checksum mismatch", call. = FALSE)
  }
  if(any(results$needs_review)) message(sum(results$needs_review),
    " intake records need metadata review; see the intake audit CSV.")
  if(theme_mode == "supplied"){
    write_supplied_theme_config(file.path(run, "config", "execution_config.yaml"), supplied_themes)
    yaml::write_yaml(supplied_themes, file.path(provenance, "supplied_themes.yaml"))
    message("Supplied themes saved: ", paste(names(supplied_themes), collapse = "; "))
  }
  if(!file.copy(file.path(run, "config", "execution_config.yaml"),
                file.path(provenance, "initial_execution_config.yaml"))){
    stop("Cannot snapshot initial configuration", call. = FALSE)
  }
  if(prepare_only){
    message("Intake complete. Continue with: run_pipeline(run = ", shQuote(run), ")")
  }
  run
}

# Short git commit of the package source when it is a development checkout,
# else NULL (an installed copy has none; yaml::write_yaml would write an NA
# as ".na.character", while NULL is written as ~).
git_commit <- function(path = dev_path()){
  if(is.null(path)) return(NULL)
  out <- suppressWarnings(tryCatch(
    system2("git", c("-C", shQuote(path), "rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE),
    error = function(e) character()))
  if(length(out)) out[1]
}

# TRUE or FALSE for a development checkout, else NULL.
git_dirty <- function(path = dev_path()){
  if(is.null(path)) return(NULL)
  length(suppressWarnings(tryCatch(
    system2("git", c("-C", shQuote(path), "status", "--porcelain", "--untracked-files=no"),
            stdout = TRUE, stderr = FALSE),
    error = function(e) character()))) > 0
}

# The source folder when the package was loaded with pkgload::load_all(), else
# NULL. The step processes load the package from the same place.
dev_path <- function(){
  if(requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("CoRRpus")){
    getNamespaceInfo("CoRRpus", "path")
  }
}

# Runs `steps` in the run folder, each in a fresh R process, and keeps
# run_info.yaml.
run_steps <- function(run_folder, steps, profile_path = NULL, config_path = NULL){
  old_run <- Sys.getenv("QRP_RUN_DIR", unset = NA)
  Sys.setenv(QRP_RUN_DIR = run_folder)
  on.exit(if(is.na(old_run)) Sys.unsetenv("QRP_RUN_DIR") else Sys.setenv(QRP_RUN_DIR = old_run), add = TRUE)
  # The alert log looks up the run once per process; a second run in this session starts fresh.
  .alert$context <- NULL
  .alert$seen <- NULL
  dir.create(file.path(run_folder, "logs"), showWarnings = FALSE)
  run_id <- basename(run_folder)
  source_path <- dev_path()

  info_path <- file.path(run_folder, "run_info.yaml")
  info <- if(file.exists(info_path)) yaml::read_yaml(info_path) else list(
    run_id = run_id,
    git_commit = git_commit(source_path),
    git_uncommitted_changes = git_dirty(source_path),
    user_config_md5 = if(!is.null(config_path) && file.exists(config_path)) unname(tools::md5sum(config_path)) else NULL,
    profile = profile_path %||% "none",
    profile_md5 = if(is.null(profile_path) || !nzchar(resolve_profile(profile_path))) NULL else unname(tools::md5sum(resolve_profile(profile_path))),
    started_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    steps = list()
  )
  message("Run folder: ", run_folder)
  config_file <- file.path(run_folder, "config", "execution_config.yaml")
  theme_settings <- yaml::read_yaml(config_file)
  info$theme_mode <- if(length(theme_settings$themes) > 0) "supplied" else "discovery"
  if(identical(info$theme_mode, "supplied")){
    info$themes_source <- "researcher-supplied themes; step 01 conservative evidence gates"
    info$supplied_themes <- theme_settings$themes
  } else {
    info$themes_source <- "step 01 draft codebook"
  }

  # Unreadable PDFs: stop (default) or skip. With skip, a preflight reads each PDF
  # once before step 01 and lists the unreadable ones in config/skipped_pdfs.txt.
  raw_cfg <- yaml::read_yaml(config_file)
  shipped <- pipeline_defaults()
  mode <- raw_cfg$shared$on_unreadable_pdf %||% shipped$shared$on_unreadable_pdf %||% "stop"
  mode <- check_failover_setting("on_unreadable_pdf", mode, c("stop", "skip"))
  info$on_unreadable_pdf <- mode
  if(mode == "skip" && "01" %in% steps && !file.exists(skipped_pdfs_file())){
    message("\n==== Preflight: reading PDFs (on_unreadable_pdf = skip) ====")
    threshold <- raw_cfg$shared$ocr_fallback_threshold %||% shipped$shared$ocr_fallback_threshold
    root <- raw_cfg$shared$pdf_root_dir %||% shipped$shared$pdf_root_dir
    if(!dir.exists(root)) stop("PDF Root Missing: ", root, call. = FALSE)
    skipped <- preflight_unreadable_pdfs(root, threshold)
    info$skipped_pdfs <- as.list(basename(skipped))
  }

  for(s in steps){
    message("\n==== Step ", s, " ====")
    t0 <- Sys.time()
    failure <- run_step_process(s, run_folder, source_path)
    info$steps[[s]] <- list(
      status = if(is.null(failure)) "ok" else "failed, exit 1",
      seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
    )
    timing_file <- file.path(run_folder, paste0("step_", s, "_timings.yaml"))
    if(file.exists(timing_file)){
      info$steps[[s]]$timings <- yaml::read_yaml(timing_file)
      file.remove(timing_file)
    }
    info$finished_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    yaml::write_yaml(info, info_path)
    if(!is.null(failure)){
      # The step writes its own hard-stop entry; this one also covers a process
      # that was killed.
      alert_add(s, "hard stop", paste0("Step ", s, " exited with status 1"), c(
        paste0("Console log: logs/", s, "_console.log in the run folder"),
        "Later steps did not run."))
      stop("Step ", s, " failed. See ",
           file.path(run_folder, "logs", paste0(s, "_console.log")), call. = FALSE)
    }
  }
  alert_add("run", "note", paste0("Steps finished: ", paste(steps, collapse = ", ")),
            "Entries above this line, if any, need review.")
  message("\nRun complete: ", run_folder)
  message("Alerts: ", alert_path())
  invisible(run_folder)
}

# Runs one step in a fresh R process. The console output is shown and also
# written to logs/<step>_console.log. Returns NULL, or the error when the step failed.
run_step_process <- function(step, run_folder, source_path){
  tryCatch({
    done <- callr::r(
      function(step, source_path){
        if(is.null(source_path)) loadNamespace("CoRRpus") else pkgload::load_all(source_path, quiet = TRUE)
        get("run_step", envir = asNamespace("CoRRpus"))(step)
      },
      args = list(step = step, source_path = source_path),
      stdout = file.path(run_folder, "logs", paste0(step, "_console.log")),
      stderr = "2>&1", show = TRUE,
      # Not --vanilla: callr's error reporting needs its own start-up profile. The user's
      # and the project's .Rprofile are skipped, as Rscript --vanilla did.
      user_profile = FALSE,
      env = c(callr::rcmd_safe_env(), QRP_RUN_DIR = run_folder))
    # run_step() returns the step id; anything else means the process did not finish the step.
    if(!identical(done, step)) stop("Step ", step, " ended without a result.", call. = FALSE)
    NULL
  }, error = function(e) e)
}
