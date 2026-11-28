# ============================================================
# R/utils.R
# Helpers shared by pipeline scripts 01, 06, 07 and 08.
# Loaded with source("R/utils.R") from the project root.
# get_cfg() reads a global `config` list that each script must define first.
# Script-specific helpers stay in their own scripts.
# ============================================================

# Returns y when x is NULL, else x.
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

# Theme label for a document that has no theme: step 01 leaves a weak or
# ambiguous reading Unassigned (supplied-theme mode), and step 06 gives it to a
# reading whose step 01 theme is not a configured theme. Steps 06, 07 and 08 test
# for this one label.
UNASSIGNED_THEME <- "Unassigned"

#' The run folder
#'
#' The folder [run_pipeline()] created, passed in the `QRP_RUN_DIR` environment
#' variable. Every step reads and writes only inside it. To rerun one step on an
#' existing run, set `QRP_RUN_DIR` to that folder.
#'
#' @return The path. Stops when `QRP_RUN_DIR` is not set.
#' @examples
#' old <- Sys.getenv("QRP_RUN_DIR", unset = NA)
#' Sys.setenv(QRP_RUN_DIR = file.path(tempdir(), "example_run"))
#' basename(run_dir())
#' if (is.na(old)) Sys.unsetenv("QRP_RUN_DIR") else Sys.setenv(QRP_RUN_DIR = old)
#' @export
run_dir <- function(){
  d <- Sys.getenv("QRP_RUN_DIR", unset = "")
  if(!nzchar(d)){
    stop("QRP_RUN_DIR is not set. Start the pipeline with run_pipeline(), ",
         "or set QRP_RUN_DIR to an existing run folder to rerun one step.",
         call. = FALSE)
  }
  d
}

#' A path inside the run folder
#'
#' @param ... Path parts, as in [file.path()], for example `run_path("cache", "text")`.
#' @return The path under [run_dir()].
#' @examples
#' old <- Sys.getenv("QRP_RUN_DIR", unset = NA)
#' Sys.setenv(QRP_RUN_DIR = file.path(tempdir(), "example_run"))
#' basename(run_path("cache", "text"))
#' if (is.na(old)) Sys.unsetenv("QRP_RUN_DIR") else Sys.setenv(QRP_RUN_DIR = old)
#' @export
run_path <- function(...){
  file.path(run_dir(), ...)
}

# Flattens one execution-style YAML (already read into `raw`) into the config
# list for one step: the course: block, the shared: block, the step's own
# step_NN_*: block (with its fallbacks: sub-block spliced in), the top-level
# themes key and the top-level files list. A key found in two of these
# places stops the run, so a value never depends on which block wins.
flatten_step_config <- function(raw, step, path){
  step_blocks <- grep("^step_[0-9]{2}_", names(raw), value = TRUE)
  own <- step_blocks[startsWith(step_blocks, paste0("step_", step, "_"))]
  if(length(own) != 1){
    stop("Expected one step_", step, "_* block in ", path, ", found ", length(own), ".", call. = FALSE)
  }
  top_level <- c("themes", "files")
  known <- c("course", "shared", step_blocks, top_level)
  unknown <- setdiff(names(raw), known)
  if(length(unknown) > 0){
    stop("Unknown top-level key(s) in ", path, ": ", paste(unknown, collapse = ", "), call. = FALSE)
  }

  blocks <- raw[c(intersect(c("course", "shared"), names(raw)), own)]
  blocks <- lapply(blocks, function(b) if(is.null(b)) list() else b)
  # A step's fallbacks: sub-block is spliced into the step's settings, so the
  # scripts read its keys like any other setting.
  blocks <- lapply(blocks, function(b){
    fb <- b[["fallbacks"]]
    if(is.null(fb)) return(b)
    c(b[setdiff(names(b), "fallbacks")], fb)
  })
  present_top_level <- intersect(top_level, names(raw))
  keys <- c(unlist(lapply(blocks, names), use.names = FALSE), present_top_level)
  dup <- unique(keys[duplicated(keys)])
  if(length(dup) > 0){
    stop("Setting(s) defined in more than one block of ", path, ": ",
         paste(dup, collapse = ", "), call. = FALSE)
  }

  config <- do.call(c, unname(blocks))
  if(is.null(config)) config <- list()
  for(nm in present_top_level){
    config[nm] <- list(raw[[nm]])
  }
  config
}

# Settings filled from pipeline_defaults() (name -> TRUE).
.cfg_filled <- new.env(parent = emptyenv())

# "shipped_default" for a setting filled from pipeline_defaults(), else "yaml".
cfg_source <- function(name){
  if(exists(name, envir = .cfg_filled, inherits = FALSE)) "shipped_default" else "yaml"
}

# The settings of the step now running, set by load_run_config() and read by
# get_cfg(). One value per R process; each step runs in its own process.
.cfg_state <- new.env(parent = emptyenv())

current_config <- function(){
  if(is.null(.cfg_state$config)) stop("No run config is loaded; call load_run_config() first.", call. = FALSE)
  .cfg_state$config
}

# The settings of the step now running: set by load_run_config(), read by
# get_cfg() and current_config(). One value per R process; each step runs in
# its own process.
.cfg_state <- new.env(parent = emptyenv())

current_config <- function(){
  if(is.null(.cfg_state$config)) {
    stop("No run config is loaded; call load_run_config() first.", call. = FALSE)
  }
  .cfg_state$config
}

#' The settings of one step, read from the run's config
#'
#' Reads `config/execution_config.yaml` in the run folder and flattens the
#' `course`, `shared` and the step's own block, with the top-level `themes` and
#' `files`, into one list. A setting missing from the run's copy is filled, with
#' a warning, from [pipeline_defaults()]. A key that appears in two blocks stops
#' the run.
#'
#' @param step "01", "04", "06", "07" or "08".
#' @return A named list of settings.
#' @examples
#' run <- file.path(tempdir(), "example_run")
#' dir.create(file.path(run, "config"), recursive = TRUE)
#' write_run_config(file.path(run, "config", "execution_config.yaml"), user_config = NULL)
#' old <- Sys.getenv("QRP_RUN_DIR", unset = NA)
#' Sys.setenv(QRP_RUN_DIR = run)
#' op <- options(error = getOption("error"))
#' cfg <- load_run_config("06")
#' head(names(cfg), 3)
#' options(op)
#' if (is.na(old)) Sys.unsetenv("QRP_RUN_DIR") else Sys.setenv(QRP_RUN_DIR = old)
#' unlink(run, recursive = TRUE)
#' @export
load_run_config <- function(step){
  path <- run_path("config", "execution_config.yaml")
  install_stop_logger(step)
  if(!file.exists(path)){
    stop("Run config not found: ", path, call. = FALSE)
  }
  raw <- yaml::read_yaml(path)
  config <- flatten_step_config(raw, step, path)

  shipped <- flatten_step_config(pipeline_defaults(), step, "pipeline_defaults()")
  top_level <- c("themes", "files")
  for(nm in setdiff(names(shipped), c(names(config), top_level))){
    config[nm] <- list(shipped[[nm]])
    assign(nm, TRUE, envir = .cfg_filled)
    warning("Setting '", nm, "' is missing from the run's execution_config.yaml; ",
            "using the value from pipeline_defaults()", call. = FALSE)
  }
  if(is.list(shipped$quote) && is.list(config$quote)){
    for(nm in setdiff(names(shipped$quote), names(config$quote))){
      config$quote[nm] <- list(shipped$quote[[nm]])
      assign(paste0("quote.", nm), TRUE, envir = .cfg_filled)
      warning("Setting 'quote.", nm, "' is missing from the run's execution_config.yaml; ",
              "using the value from pipeline_defaults()", call. = FALSE)
    }
  }
  .cfg_state$config <- config
  config
}

# ------------------------------------------------------------
# alert.md: one file per run, alert.md in the run folder.
# Holds runtime failovers, hard stops and (later) suggestions, for review and
# for promoting changes to the defaults. Missing-key
# warnings are not written here; they stay in the effective-config logs.
# ------------------------------------------------------------
.alert <- new.env(parent = emptyenv())

alert_path <- function(){
  run_path("alert.md")
}

# Run ID, git commit and the md5 of the run's config copy (the settings from
# defaults or the project's pipeline_config.yaml at launch), looked up once per process.
alert_context <- function(){
  if(is.null(.alert$context)){
    commit <- suppressWarnings(tryCatch(
      system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE),
      error = function(e) character()))
    dirty <- suppressWarnings(tryCatch(
      length(system2("git", c("status", "--porcelain", "--untracked-files=no"),
                     stdout = TRUE, stderr = FALSE)) > 0,
      error = function(e) FALSE))
    cfg <- run_path("config", "execution_config.yaml")
    md5 <- if(file.exists(cfg)) unname(tools::md5sum(cfg)) else NA_character_
    .alert$context <- paste0(
      "Run ", basename(run_dir()),
      " | commit ", if(length(commit)) commit[1] else "unknown",
      if(isTRUE(dirty)) " (uncommitted changes)" else "",
      " | config md5 ", md5)
  }
  .alert$context
}

# Appends one entry. `kind` is "failover", "hard stop", "suggestion" or "note".
# An identical (step, kind, title) is written once per process. Never stops the
# run: a failure to write is reported as a warning.
alert_add <- function(step, kind, title, details = character()){
  key <- paste(step, kind, title, sep = "|")
  if(key %in% .alert$seen) return(invisible(FALSE))
  .alert$seen <- c(.alert$seen, key)
  tryCatch({
    path <- alert_path()
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if(!file.exists(path)){
      cat("# Alerts for run ", basename(run_dir()), "\n\n",
          "Events from this run that a person should review: runtime failovers,\n",
          "hard stops and suggestions. Settings named below are in the `fallbacks:`\n",
          "block of the step (your settings file, or the defaults in R/defaults.R).\n\n",
          file = path, sep = "")
    }
    entry <- c(
      paste0("## [", step, "] ", kind, ": ", title),
      paste0("- When: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      paste0("- ", alert_context()),
      if(length(details)) paste0("- ", details),
      ""
    )
    cat(entry, file = path, sep = "\n", append = TRUE)
  }, error = function(e){
    warning("Could not write alert entry: ", conditionMessage(e), call. = FALSE)
  })
  invisible(TRUE)
}

# Checks that a fallbacks setting holds one of the allowed values.
check_failover_setting <- function(name, value, allowed){
  value <- as.character(value)[1]
  if(is.na(value) || !value %in% allowed){
    stop("Setting '", name, "' must be one of: ", paste(allowed, collapse = ", "),
         " (found '", value, "').", call. = FALSE)
  }
  value
}

# Handles a runtime failover for a setting whose value is `mode`. When mode is
# "stop" the run stops here (the hard-stop log records it); otherwise the event
# goes to alert.md and the caller continues with its fallback.
failover_event <- function(step, setting, mode, what, detail = NULL){
  if(identical(mode, "stop")){
    stop(what, " [", setting, " = stop]", if(length(detail)) paste0(": ", detail[1]), call. = FALSE)
  }
  message("FAILOVER [", step, "] ", what, " (", setting, " = ", mode, "); see alert.md in the run folder")
  alert_add(step, "failover", what, c(
    paste0("Setting: `", setting, "` = `", mode, "` (set it to `stop` to halt the run instead)"),
    if(length(detail)) paste0("Detail: ", paste(detail, collapse = " "))
  ))
}

# Makes an uncaught error write a "hard stop" entry before the script exits
# with status 1. Skipped in interactive sessions, so sourcing a script by hand
# never quits the session.
install_stop_logger <- function(step){
  # run_step() logs its own errors; a step process started by callr needs its
  # own error option untouched to report a failure to the parent.
  if(interactive() || isTRUE(getOption("corrpus.step_runner"))) return(invisible(NULL))
  options(error = function(){
    log_hard_stop(step, paste(geterrmessage(), collapse = "\n"))
    quit(save = "no", status = 1)
  })
  invisible(NULL)
}

# Writes the "hard stop" alert for an error message `raw` (the text R prints).
log_hard_stop <- function(step, raw){
  msg <- paste(trimws(raw), collapse = " ")
  short <- sub("^Error( in [^:]*)? ?: ?", "", msg)
  # Errors raised inside purrr::map arrive wrapped; the real text follows
  # "Caused by error:" or "Caused by error in `fn`:"; the last one is the root cause.
  cause <- regmatches(raw, gregexpr("Caused by error[^\n]*:[[:space:]]*![[:space:]]*[^\n]*", raw))[[1]]
  if(length(cause) >= 1){
    cause <- cause[length(cause)]
    short <- sub("^Caused by error[^\n]*:[[:space:]]*![[:space:]]*", "", cause)
    msg <- paste0("Error: ", short)
  }
  try(alert_add(step, "hard stop", substr(short, 1, 120), c(
    paste0("Message: ", substr(msg, 1, 1000)),
    paste0("Console log: logs/", step, "_console.log in the run folder"))), silent = TRUE)
  invisible(NULL)
}

# Log of every setting lookup (value and source: "yaml" or "shipped_default"),
# used by write_effective_config().
.cfg_log <- new.env(parent = emptyenv())

# Logs a setting and returns its value.
record_cfg <- function(name, value, source){
  assign(name, list(value = value, source = source), envir = .cfg_log)
  value
}

# Returns config[[name]], logged. There is no default: a name that is in
# neither the run's config nor pipeline_defaults() stops the run.
get_cfg <- function(name){
  config <- current_config()
  if(!name %in% names(config)){
    stop("Setting '", name, "' is missing from the run's execution_config.yaml ",
         "and from pipeline_defaults().", call. = FALSE)
  }
  record_cfg(name, config[[name]], cfg_source(name))
}

# Writes the logged settings to a YAML file at `path` and prints a summary.
# n_from_shipped_defaults counts settings filled from pipeline_defaults().
write_effective_config <- function(path, script){
  keys <- sort(ls(.cfg_log, all.names = TRUE))
  entries <- mget(keys, envir = .cfg_log)
  n_default <- sum(vapply(entries, function(x) identical(x$source, "shipped_default"), logical(1)))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(
    list(
      script = script,
      written_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      n_settings = length(entries),
      n_from_shipped_defaults = n_default,
      settings = entries
    ),
    path
  )
  message("Effective config: ", length(entries), " settings (", n_default,
          " from pipeline_defaults() because missing in the run config) written to ", path)
  invisible(path)
}

# Turns a PDF path into a filename-safe cache name (non-alphanumerics become "_").
safe_cache_name <- function(pdf_path){
  pdf_path |>
    as.character() |>
    stringr::str_replace_all("[^A-Za-z0-9]+", "_") |>
    stringr::str_replace_all("_pdf$", "")
}

# Project-level cache of one embedding matrix (steps 01 and 08). The file name
# carries an md5 of the model, batch size, embedding library version and
# every text in order, so a hit returns what a fresh encode would. Values shift
# by about 1e-7 if the batch composition changes, so only the whole matrix is
# cached. cache_dir "" turns the cache off (file is then NA).
embedding_cache_file <- function(texts, batch_size, model_name, lib_version, cache_dir, prefix){
  if(length(cache_dir) != 1L || is.na(cache_dir) || !nzchar(cache_dir) || length(texts) == 0){
    return(NA_character_)
  }
  key_text <- c(model_name, as.character(batch_size), lib_version, as.character(length(texts)))
  body <- paste0(nchar(enc2utf8(texts), type = "bytes"), ":", enc2utf8(texts), "\n", collapse = "")
  key_file <- tempfile()
  on.exit(unlink(key_file), add = TRUE)
  writeBin(charToRaw(paste0(paste(key_text, collapse = "\n"), "\n", body)), key_file)
  file.path(cache_dir, paste0(prefix, "_", unname(tools::md5sum(key_file)), ".rds"))
}

# encode_fn(texts, batch_size) computes the matrix when there is no valid cache file.
encode_with_embedding_cache <- function(texts, batch_size, model_name, lib_version, cache_dir, prefix, encode_fn){
  cache_file <- embedding_cache_file(texts, batch_size, model_name, lib_version, cache_dir, prefix)
  if(is.na(cache_file)){ return(encode_fn(texts, batch_size)) }

  if(file.exists(cache_file)){
    cached <- tryCatch(readRDS(cache_file), error = function(e) NULL)
    if(is.list(cached) && is.matrix(cached$embeddings) &&
       nrow(cached$embeddings) == length(texts) &&
       identical(cached$model, model_name) &&
       identical(as.integer(cached$batch_size), as.integer(batch_size))){
      cat("Using cached embeddings:", cache_file, "\n")
      return(cached$embeddings)
    }
    warning("Ignoring unreadable or mismatched embedding cache file ", cache_file, "; recomputing.", call. = FALSE)
  }

  embeddings <- encode_fn(texts, batch_size)

  tryCatch({
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    tmp_file <- tempfile(pattern = "embeddings_", tmpdir = cache_dir, fileext = ".tmp")
    saveRDS(list(embeddings = embeddings, model = model_name, batch_size = as.integer(batch_size),
                 library_version = lib_version, n_texts = length(texts),
                 created_at = as.character(Sys.time())), tmp_file)
    if(!file.rename(tmp_file, cache_file)){ unlink(tmp_file) }
  }, error = function(e){
    warning("Could not write the embedding cache (", conditionMessage(e), "); continuing without it.", call. = FALSE)
  })

  embeddings
}

# Normalizes quotes and dashes, replaces control characters and non-breaking
# spaces, and collapses whitespace.
clean_text <- function(x){
  x |>
    stringr::str_replace_all("[\u2018\u2019\u02BC\u2032]", "'") |>
    stringr::str_replace_all("[\u201C\u201D]", "\"") |>
    stringr::str_replace_all("[\u2010\u2011\u2012\u2013\u2014]", "-") |>
    stringr::str_replace_all("[[:cntrl:]]", " ") |>
    stringr::str_replace_all("\u00A0", " ") |>
    stringr::str_replace_all("\\s+", " ") |>
    stringr::str_squish()
}

# Lowercase file name without folder or extension, underscores as spaces.
normalize_file_key <- function(x){
  
  x |>
    basename() |>
    tools::file_path_sans_ext() |>
    stringr::str_replace_all("[_]+", " ") |>
    stringr::str_replace_all("\\s+", " ") |>
    stringr::str_squish() |>
    stringr::str_to_lower()
  
}

# Year label to number; NA for NULL, NA or "n.d.".
parse_numeric_year <- function(year_label){
  
  if(is.null(year_label) || is.na(year_label) || year_label == "n.d."){
    return(NA_real_)
  }
  
  suppressWarnings(
    as.numeric(year_label)
  )
  
}

# ------------------------------------------------------------
# PDF page text in reading order
# ------------------------------------------------------------
# pdftools::pdf_text() prints each page as a block of lines. On two- and
# three-column pages a line runs across the columns, so sentences from
# neighbouring columns interleave, and on some PDFs it drops characters.
# pdf_page_texts() keeps pdf_text() for every page that reads correctly and
# rebuilds a page from its word boxes (pdftools::pdf_data) in two cases:
#   columns: the page has one or more vertical gutters (a strip at least 6 points
#            wide that at most 2% of the words cross), every column has at least
#            14 lines of at least 4 words (tables, contents lists and title pages
#            do not), and the text is read column by column, left to right. Lines
#            that span a gutter (titles, captions) stay in place and split the page
#            into bands read one after the other.
#   lost text: the word boxes hold at least 2% more characters than the page text
#            (across the 90 test PDFs this was 1.000 to 1.004 on every page that
#            read correctly and 1.11 or more on every damaged one).
# The cutoffs are the fixed conventions PDF_* below.
PDF_GUTTER_MIN_WORDS <- 100L   # a page with fewer words has no gutter
PDF_GUTTER_MIN_WIDTH <- 6      # gutter width in points
PDF_GUTTER_EDGE <- 0.12        # page-width share at each edge where no gutter is sought
PDF_GUTTER_CROSS_MAX <- 0.02   # share of the words that may cross a gutter
PDF_GUTTER_SIDE_MIN <- 0.08    # share of the words a column needs
PDF_COLUMN_MIN_LINES <- 14L    # lines per column for the page to count as prose
PDF_COLUMN_MIN_WORDS <- 4      # median words per line in each column
PDF_PAGE_MIN_WORDS <- 20L      # a page with fewer words is left as pdf_text() reads it
PDF_LOST_TEXT_RATIO <- 1.02    # word-box characters over page-text characters
# Returns one string per page.

.pdf_gutters <- function(w){
  n <- nrow(w)
  if(n < PDF_GUTTER_MIN_WORDS) return(numeric(0))
  x0 <- min(w$x); x1 <- max(w$x + w$width); span <- x1 - x0
  grid <- seq(x0 + PDF_GUTTER_EDGE * span, x1 - PDF_GUTTER_EDGE * span, by = 1)
  if(length(grid) < PDF_GUTTER_MIN_WIDTH) return(numeric(0))
  cross <- vapply(grid, function(g) sum(w$x < g & (w$x + w$width) > g), numeric(1))
  ok <- cross <= PDF_GUTTER_CROSS_MAX * n
  r <- rle(ok)
  ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1L
  idx <- which(r$values & r$lengths >= PDF_GUTTER_MIN_WIDTH)
  if(!length(idx)) return(numeric(0))
  g <- (grid[starts[idx]] + grid[ends[idx]]) / 2
  centre <- w$x + w$width / 2
  share_of <- function(g){
    cuts <- c(-Inf, g, Inf)
    vapply(seq_len(length(cuts) - 1L), function(i) mean(centre > cuts[i] & centre <= cuts[i + 1L]), numeric(1))
  }
  share <- share_of(g)
  # A gutter next to a column with too few words is not a column gutter.
  while(length(g) && any(share < PDF_GUTTER_SIDE_MIN)){
    k <- which.min(share)
    g <- g[-(if(k == 1L) 1L else if(k == length(share)) length(g) else k - 1L)]
    share <- share_of(g)
  }
  g
}

# Words of one block in reading order: lines top to bottom, words left to right.
.pdf_block_text <- function(w){
  if(!nrow(w)) return(character(0))
  w <- w[order(w$y, w$x), ]
  line <- cumsum(c(TRUE, diff(w$y) > 0.5 * stats::median(w$height)))
  w <- w[order(line, w$x), ]
  paste(w$text, collapse = " ")
}

# Words that cover a whole gutter (a line that spans the columns).
.pdf_spans_gutter <- function(w, g){
  hit <- rep(FALSE, nrow(w))
  for(k in g) hit <- hit | (w$x <= k - 2 & (w$x + w$width) >= k + 2)
  hit
}

# TRUE when each column holds at least PDF_COLUMN_MIN_LINES lines of PDF_COLUMN_MIN_WORDS words (median).
.pdf_columns_are_prose <- function(w, g){
  col <- findInterval(w$x + w$width / 2, g) + 1L
  keep <- !.pdf_spans_gutter(w, g)
  tol <- 0.5 * stats::median(w$height)
  all(vapply(seq_len(length(g) + 1L), function(cc){
    s <- w[col == cc & keep, ]
    if(!nrow(s)) return(FALSE)
    s <- s[order(s$y, s$x), ]
    n <- as.integer(table(cumsum(c(TRUE, diff(s$y) > tol))))
    length(n) >= PDF_COLUMN_MIN_LINES && stats::median(n) >= PDF_COLUMN_MIN_WORDS
  }, logical(1)))
}

# One page read column by column; `g` are the gutter positions.
.pdf_page_by_columns <- function(w, g){
  span <- .pdf_spans_gutter(w, g)
  mid_y <- w$y + w$height / 2
  rows <- NULL
  if(any(span)){
    sw <- w[span, ]; sw <- sw[order(sw$y), ]
    ye <- sw$y + sw$height
    grp <- cumsum(c(TRUE, sw$y[-1] > cummax(ye)[-length(ye)]))
    rows <- data.frame(top = tapply(sw$y, grp, min), bottom = tapply(ye, grp, max))
  }
  full <- rep(FALSE, nrow(w)); band <- rep(0L, nrow(w))
  for(i in seq_len(if(is.null(rows)) 0L else nrow(rows))){
    full <- full | (mid_y >= rows$top[i] & mid_y <= rows$bottom[i])
    band <- band + (mid_y > rows$bottom[i])
  }
  col <- findInterval(w$x + w$width / 2, g) + 1L
  out <- character(0)
  n_band <- if(is.null(rows)) 0L else nrow(rows)
  for(b in 0:n_band){
    for(cc in seq_len(length(g) + 1L)){
      sel <- !full & band == b & col == cc
      if(any(sel)) out <- c(out, .pdf_block_text(w[sel, ]))
    }
    if(b < n_band) out <- c(out, .pdf_block_text(w[full & band == b, ]))
  }
  paste(out, collapse = " ")
}

pdf_page_texts <- function(pdf_path){
  text <- pdftools::pdf_text(pdf_path)
  boxes <- tryCatch(pdftools::pdf_data(pdf_path), error = function(e) NULL)
  if(is.null(boxes) || length(boxes) != length(text)) boxes <- NULL
  for(p in if(is.null(boxes)) integer(0) else seq_along(text)){
    w <- boxes[[p]]
    if(nrow(w) < PDF_PAGE_MIN_WORDS) next
    rebuilt <- tryCatch({
      g <- .pdf_gutters(w)
      if(length(g) && .pdf_columns_are_prose(w, g)){
        .pdf_page_by_columns(w, g)
      } else if(sum(nchar(w$text)) >= PDF_LOST_TEXT_RATIO * nchar(gsub("[[:space:]]", "", text[p]))){
        .pdf_block_text(w)
      } else NULL
    }, error = function(e) NULL)
    if(!is.null(rebuilt)) text[p] <- rebuilt
  }
  # Pages whose font has no Unicode map read as a shifted alphabet; read them with OCR.
  bad <- which(pdf_unmapped_font_pages(text))
  if(length(bad)){
    ocr <- tryCatch(ocr_pdf_pages(pdf_path, bad), error = function(e){
      warning("Pages ", paste(bad, collapse = ", "), " of ", basename(pdf_path),
              " use a font with no Unicode map and could not be read with OCR (",
              conditionMessage(e), "); the embedded text is kept.", call. = FALSE)
      NULL
    })
    if(!is.null(ocr)){
      text[bad] <- ocr
      attr(text, "ocr_pages") <- bad
    }
  }
  text
}

# Rejoins a word split at a line break ("mili- tary"). The text is flattened by now,
# so "word- word" means a line-break hyphen. The halves are joined only when the
# joined word occurs elsewhere in the same text unbroken, which leaves real
# compounds ("self- determination") and suspended hyphens ("pre- and post-war") alone.
rejoin_hyphen_breaks <- function(text){
  words <- unique(tolower(unlist(stringr::str_extract_all(
    stringr::str_replace_all(text, "\\b[A-Za-z]{2,}- [a-z]{2,}\\b", " "), "[A-Za-z]+"))))
  stringr::str_replace_all(text, "\\b([A-Za-z]{2,})- ([a-z]{2,})\\b", function(m){
    parts <- stringr::str_split_fixed(m, "- ", 2)
    ifelse(tolower(paste0(parts[, 1], parts[, 2])) %in% words, paste0(parts[, 1], parts[, 2]), m)
  })
}

# Text of one PDF through the run's shared text cache (cache/text and
# cache/metadata, written by whichever of steps 01 and 08 runs first; step 07
# reads cache/text). Embedded text is used when it has at least `ocr_threshold`
# characters; shorter results are re-read with OCR. The threshold is recorded in
# the cache metadata, and a cached entry made with a different threshold (or
# with none recorded) is ignored and rewritten. `step` and `on_pdf_text_error`
# ("ocr" or "stop") are for the failover alert. Returns list(text, used_ocr,
# from_cache).
extract_text_cached <- function(pdf_path, step, on_pdf_text_error, ocr_threshold){
  text_dir <- run_path("cache", "text")
  meta_dir <- run_path("cache", "metadata")
  dir.create(text_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(meta_dir, recursive = TRUE, showWarnings = FALSE)
  cache_file <- file.path(text_dir, paste0(safe_cache_name(pdf_path), ".txt"))
  cache_meta <- file.path(meta_dir, paste0(safe_cache_name(pdf_path), ".yml"))

  if(file.exists(cache_file) && file.exists(cache_meta)){
    meta <- yaml::read_yaml(cache_meta)
    if(identical(as.numeric(meta$ocr_threshold), as.numeric(ocr_threshold))){
      text <- readr::read_file(cache_file) |> clean_text()
      return(list(text = text, used_ocr = isTRUE(meta$used_ocr), from_cache = TRUE))
    }
  }

  ocr_pages <- integer(0)
  text <- tryCatch({
    pages <- pdf_page_texts(pdf_path)
    ocr_pages <- attr(pages, "ocr_pages")
    paste(pages, collapse = " ")
  }, error = function(e){
    failover_event(step, "on_pdf_text_error", on_pdf_text_error,
                   paste0("Embedded text unreadable in ", basename(pdf_path), "; trying OCR"),
                   conditionMessage(e))
    ""
  })
  if(length(ocr_pages)) cat("\nOCR PAGES (font without Unicode map):", basename(pdf_path), paste(ocr_pages, collapse = ", "), "\n")
  text <- rejoin_hyphen_breaks(restore_dropped_ligatures(clean_text(text)))
  used_ocr <- length(ocr_pages) > 0
  if(nchar(text) < ocr_threshold){
    used_ocr <- TRUE
    cat("\nOCR FALLBACK:", basename(pdf_path), "\n")
    text <- ocr_pdf_text(pdf_path) |> clean_text() |> rejoin_hyphen_breaks()
  }
  readr::write_file(text, cache_file)
  yaml::write_yaml(
    list(file_name = basename(pdf_path), used_ocr = used_ocr, n_chars = nchar(text),
         ocr_threshold = as.numeric(ocr_threshold), cached_at = as.character(Sys.time())),
    cache_meta
  )
  list(text = text, used_ocr = used_ocr, from_cache = FALSE)
}

# ------------------------------------------------------------
# Body segmentation: cuts front and back boilerplate from the cached text
# ------------------------------------------------------------
# The raw cache (cache/text) is never changed. analysis_body() writes the part
# the thematic steps analyse to cache/text_body, which steps 01, 07 and 08 read
# when shared.segment_body is true. Metadata (author, year) does not use it.
# Every cut is a character offset into the cached text. Detectors, in order:
#   start: Project Gutenberg START marker; an Abstract/Introduction/Foreword-type
#          heading in the first 4000 characters; a byline or permission cue or
#          a print stamp in the first 1500; else no cut.
#   end:   Project Gutenberg END marker; a References/Notes/Bibliography heading
#          in the last 45% followed by years or web addresses (2 or more); a run of numbered footnotes in
#          the last quarter; a footer cue; a web print footer, show sign-off or
#          SF298 form; else no cut. A "Transcriber's Notes" heading (any case) in the
#          last half cuts too, whichever detector is earlier. An author biography
#          ("Mr. Lee is the director of ...") in the last 800 characters before the
#          cut is dropped as well.
# Then, in order: running page headers and footers (a word run that repeats once
# per page), interviewer turns of speaker-turn transcripts (only the interviewee's
# words are kept), and the shared.publisher_phrases wherever they occur. Bare page
# numbers at the start and end of the body are removed last.
.SEG_YEAR <- "\\b(18|19|20)\\d{2}\\b"
.SEG_URL <- "https?://"
.SEG_GUT_START <- "\\*\\*\\* ?START OF (THE|THIS) PROJECT GUTENBERG EBOOK[^*]*\\*\\*\\*"
.SEG_GUT_END <- "\\*\\*\\* ?END OF (THE|THIS) PROJECT GUTENBERG EBOOK"
.SEG_FRONT_HEAD <- "\\b(Abstract|ABSTRACT|Introduction|INTRODUCTION|Executive Summary|EXECUTIVE SUMMARY|Preface|PREFACE|Foreword|FOREWORD)\\b"
.SEG_FRONT_CUE <- paste0(
  "Permission to post[^.]*\\.|",
  "\\bBy [A-Z][A-Za-z.'-]+( [A-Z][A-Za-z.'-]+){1,3}\\b|",
  "\\| [A-Z][a-z]{2} \\d{1,2} \\d{4}( - [0-9:]+ ?[ap]m)?|",
  "\\u00a9 ?\\d{4} [A-Z][a-z]+ [A-Z][a-z]+|",
  "\\b\\d{2,4} pp\\.( [A-Z][A-Za-z.'-]+){1,4}, [A-Za-z ]{3,60}, [A-Z][A-Za-z]+")
.SEG_PRINT_STAMP <- "^\\s*\\d{1,2}/\\d{1,2}/\\d{2,4}, \\d{1,2}:\\d{2} [AP]M"
.SEG_INDD_SLUG <- "\\S+\\.indd \\d+ \\d{1,2}/\\d{1,2}/\\d{2} \\d{1,2}:\\d{2}:\\d{2} [AP]M"
.SEG_BACK_HEAD <- "\\b(REFERENCES|References|BIBLIOGRAPHY|Bibliography|WORKS CITED|Works Cited|ENDNOTES|Endnotes|NOTES|Notes|Selected Bibliography)\\b"
.SEG_BACK_CUE <- paste(
  "Copyright \\u00a9", "Copyright \\d{4}", "\\u00a9 ?\\d{4}", "Available online at",
  "Terms of Use", "Permission to post", "All rights reserved",
  "Reproduced with permission", "requests a courtesy line",
  "reflect the official (position|policy|view)", "(?i)do not reflect the official",
  "For (this and other publications|more information)[, ]+(visit|see)", "visit us at",
  "Disclosure statement", "Digital Object Identifier", "This article is (also )?available",
  "The views and opinions expressed", "We encourage you to send comments",
  "Comments Community", "Start the discussion",
  sep = "|")
.SEG_CITE_CUE <- "\\b(Ibid|ibid|pp?\\. ?\\d|See |Cf\\. |op\\. cit)"
.SEG_WEB_FOOTER <- "https?://\\S+\\s+(\\d{1,3}/\\d{1,3}|\\d{1,2}/\\d{1,2}/\\d{2,4})\\s*$"
.SEG_SIGN_OFF <- "(For more,? (visit|see) hbr\\.org|(please )?visit our website at|(please )?visit hbr\\.org, or find us|Thanks for listening|(we )?hope you'll join us again|hope you've enjoyed|it's been great talking with you|find us on Twitter)"
.SEG_SF298 <- "Public reporting burden for this collection of information|REPORT DOCUMENTATION PAGE|Form Approved"
.SEG_TRANSCRIBER <- "(?i)(?<!\\[)\\bTranscriber['\u2019]?s?['\u2019]? Notes?\\b"
.SEG_AUTHOR_BIO <- paste0(
  "\\b(Mr|Ms|Mrs|Dr|Prof|Gen|General|Col|Colonel|Lt|Maj|Capt)\\.? [A-Z][A-Za-z.'-]+( [A-Z][A-Za-z.'-]+){0,3} (is|was|has been|served) ",
  "(the |a |an |currently |also |retired )?[a-z ,]{0,50}?",
  "(director|professor|analyst|commander|commanding|fellow|author|editor|researcher|colonel|general|retired|chair|dean|lecturer|scholar|historian|officer|chief|member|associate|assistant|senior|student)")
.SEG_NAV_TOKENS <- "(\\s+(Add|i|Privacy|Terms|Print|Share|Tweet|Email))+\\s*$"

# FIXED CONVENTIONS for the segmenter. Windows are in characters and fractions are
# of the text between the body start and the end of the text. Not settings.
SEG_FRONT_HEAD_WINDOW <- 4000L        # front heading searched in the first N chars
SEG_FRONT_CUE_WINDOW <- 1500L         # front cues searched in the first N chars
SEG_FRONT_STAMP_WINDOW <- 400L        # print stamp and InDesign slug in the first N chars
SEG_BACK_HEAD_FROM <- 0.55            # back heading only after this fraction of the body
SEG_BACK_HEAD_LOOKAHEAD <- 500L       # chars after a back heading that are checked
SEG_BACK_HEAD_MIN_CUES <- 2L          # years plus URLs needed in that lookahead
SEG_FOOTER_WINDOW <- 1500L            # footer cues and web footer in the last N chars
SEG_SIGN_OFF_WINDOW <- 600L           # show sign-off in the last N chars
SEG_SF298_FRACTION <- 0.3             # SF298 form searched in the last fraction
SEG_TRANSCRIBER_FROM <- 0.5           # Transcriber's Notes only after this fraction
SEG_AUTHOR_BIO_WINDOW <- 800L         # author bio searched in the N chars before the cut
SEG_SENTENCE_BACKUP_CHARS <- 250L     # back up to a sentence start within N chars of a cue
SEG_FOOTNOTE_SEARCH_FROM <- 0.4       # footnote search starts at this fraction
SEG_FOOTNOTE_TAIL_FRACTION <- 0.25    # the footnote run must lie in the last fraction
SEG_FOOTNOTE_MIN_RUN <- 6L            # consecutive numbered notes needed
SEG_FOOTNOTE_MIN_CUES <- 6L           # year and citation cues needed in the region
SEG_FOOTNOTE_FIRST_NOTE_CHARS <- 200L # the first note is inspected over N chars
SEG_OCR_DPI <- 300L                   # render resolution for OCR of a whole PDF
# Tesseract page segmentation: 3 = automatic layout (separates columns). The
# tesseract package default, 6 (one uniform block), reads across columns.
SEG_OCR_PAGESEG_MODE <- 3L

# Back up to the start of the sentence containing a cue (within SEG_SENTENCE_BACKUP_CHARS).
.seg_sentence_start <- function(x, pos, floor_pos){
  win_from <- max(floor_pos, pos - SEG_SENTENCE_BACKUP_CHARS)
  m <- stringr::str_locate_all(substr(x, win_from, pos - 1L), "[.?!][\"')\\]]? ")[[1]]
  if(!nrow(m)) return(pos)
  win_from + max(m[, 2])
}

# Start of a run of numbered footnotes (1, 2, 3 ...) in the last quarter of the
# body whose first note looks like a citation; NULL when there is none.
.seg_footnote_tail <- function(x, start){
  n <- nchar(x)
  from <- start + floor(SEG_FOOTNOTE_SEARCH_FROM * (n - start))
  cand <- stringr::str_locate_all(substr(x, from, n), "(?<=\\s)\\d{1,3}(?:\\.|\\]|\\))?\\s+(?=[A-Z\\[])")[[1]]
  if(!nrow(cand)) return(NULL)
  pos <- cand[, 1] + from - 1L
  num <- as.integer(stringr::str_extract(substring(x, pos, cand[, 2] + from - 1L), "\\d+"))
  ok <- !is.na(num)
  pos <- pos[ok]; num <- num[ok]
  for(i in which(num == 1L | num == 2L)){
    expected <- num[i] + 1L; len <- 1L
    for(j in which(pos > pos[i])){
      if(num[j] == expected){ len <- len + 1L; expected <- expected + 1L }
    }
    if(len >= SEG_FOOTNOTE_MIN_RUN && (n - pos[i]) <= SEG_FOOTNOTE_TAIL_FRACTION * (n - start)){
      region <- substr(x, pos[i], n)
      first_note <- substr(x, pos[i], pos[i] + SEG_FOOTNOTE_FIRST_NOTE_CHARS)
      if(stringr::str_count(region, .SEG_YEAR) + stringr::str_count(region, .SEG_CITE_CUE) >= SEG_FOOTNOTE_MIN_CUES &&
         (stringr::str_detect(first_note, .SEG_YEAR) || stringr::str_detect(first_note, .SEG_CITE_CUE) ||
          stringr::str_detect(first_note, "[A-Z][a-z]+,? [A-Z][a-z.]+.{0,40}[\"\u201c]"))) return(pos[i])
    }
  }
  NULL
}

# First character of the body: list(pos, how).
.seg_find_start <- function(x){
  m <- stringr::str_locate(x, .SEG_GUT_START)
  if(!is.na(m[1])) return(list(pos = m[2] + 1L, how = "gutenberg_marker"))
  base <- list(pos = 1L, how = "none")
  m <- stringr::str_locate(substr(x, 1, SEG_FRONT_HEAD_WINDOW), .SEG_FRONT_HEAD)
  if(!is.na(m[1])){
    base <- list(pos = m[2] + 1L, how = "front_heading")
  } else {
    cues <- stringr::str_locate_all(substr(x, 1, SEG_FRONT_CUE_WINDOW), .SEG_FRONT_CUE)[[1]]
    if(nrow(cues)) base <- list(pos = max(cues[, 2]) + 1L, how = "front_cue")
  }
  head <- substr(x, 1, SEG_FRONT_STAMP_WINDOW)
  cand <- list(base)
  m <- stringr::str_locate(head, .SEG_PRINT_STAMP)
  if(!is.na(m[1])) cand[[length(cand) + 1L]] <- list(pos = m[2] + 1L, how = "print_timestamp")
  m <- stringr::str_locate(head, .SEG_INDD_SLUG)
  if(!is.na(m[1])) cand[[length(cand) + 1L]] <- list(pos = m[2] + 1L, how = "print_slug")
  cand[[which.max(vapply(cand, function(z) z$pos, numeric(1)))]]
}

# First character after the body (nchar + 1 when nothing is cut): list(pos, how).
# A Transcriber's Notes heading in the last half of the body wins when it comes
# before the cut of the other detectors; a bracketed inline note is not a heading.
.seg_find_end <- function(x, start){
  e <- .seg_find_end_base(x, start)
  n <- nchar(x)
  bio <- .seg_author_bio(x, start, e$pos)
  if(!is.null(bio)) e <- list(pos = bio, how = if(e$how == "none") "author_bio" else paste0(e$how, "+author_bio"))
  from <- start + floor(SEG_TRANSCRIBER_FROM * (n - start))
  m <- stringr::str_locate(substr(x, from, n), .SEG_TRANSCRIBER)
  if(!is.na(m[1]) && from + m[1] - 1L < e$pos) return(list(pos = from + m[1] - 1L, how = "transcriber_notes"))
  e
}

# An author biography closing the body ("Mr. Lee is the director of ..."), looked
# for in the last 800 characters before `end` (the cut found by the other
# detectors). Returns the cut position, or NULL.
.seg_author_bio <- function(x, start, end){
  from <- max(start, end - SEG_AUTHOR_BIO_WINDOW)
  m <- stringr::str_locate(substr(x, from, end - 1L), .SEG_AUTHOR_BIO)
  if(is.na(m[1])) return(NULL)
  .seg_sentence_start(x, from + m[1] - 1L, start)
}

.seg_find_end_base <- function(x, start){
  n <- nchar(x)
  m <- stringr::str_locate(x, .SEG_GUT_END)
  if(!is.na(m[1])) return(list(pos = m[1], how = "gutenberg_marker"))
  h <- stringr::str_locate_all(x, .SEG_BACK_HEAD)[[1]]
  h <- h[h[, 1] >= start + SEG_BACK_HEAD_FROM * (n - start), , drop = FALSE]
  for(i in rev(seq_len(nrow(h)))){
    after <- substr(x, h[i, 2] + 1L, h[i, 2] + SEG_BACK_HEAD_LOOKAHEAD)
    if(stringr::str_count(after, .SEG_YEAR) + stringr::str_count(after, .SEG_URL) >= SEG_BACK_HEAD_MIN_CUES) return(list(pos = h[i, 1], how = "ref_heading"))
  }
  fn <- .seg_footnote_tail(x, start)
  if(!is.null(fn)) return(list(pos = fn, how = "footnote_tail"))

  cuts <- numeric()
  tail_from <- max(start, n - SEG_FOOTER_WINDOW)
  c2 <- stringr::str_locate_all(substr(x, tail_from, n), .SEG_BACK_CUE)[[1]]
  if(nrow(c2)) cuts["footer_cue"] <- .seg_sentence_start(x, tail_from + min(c2[, 1]) - 1L, start)
  w <- stringr::str_locate(substr(x, tail_from, n), .SEG_WEB_FOOTER)
  if(!is.na(w[1])) cuts["web_print_footer"] <- tail_from + w[1] - 1L
  s_from <- max(start, n - SEG_SIGN_OFF_WINDOW)
  s <- stringr::str_locate(substr(x, s_from, n), .SEG_SIGN_OFF)
  if(!is.na(s[1])) cuts["show_sign_off"] <- .seg_sentence_start(x, s_from + s[1] - 1L, start)
  f_from <- max(start, n - floor(SEG_SF298_FRACTION * (n - start)))
  f <- stringr::str_locate(substr(x, f_from, n), .SEG_SF298)
  if(!is.na(f[1])) cuts["sf298_form"] <- f_from + f[1] - 1L
  if(!length(cuts)) return(list(pos = n + 1L, how = "none"))
  k <- which.min(cuts)
  list(pos = unname(cuts[k]), how = names(cuts)[k])
}

# Removes the publisher_phrases regexes from `body`. Returns the cleaned body.
.seg_remove_phrases <- function(body, phrases){
  for(p in unlist(phrases)) body <- stringr::str_replace_all(body, p, " ")
  stringr::str_squish(body)
}

# Running headers and footers, found from structure alone. A page header is a run
# of words that repeats at a steady spacing (once per page). Digits are treated
# as one symbol so a changing page number or date still matches. A word 5-gram
# counts when it occurs at least 5 times, its median spacing is 100 to 1500
# words (about one page), at least 80% of the spacings are within a factor of 2 of the median,
# and no spacing is more than 3 times the median (prose phrases such as "you know what I" or
# the section markers "1 § 1 Of the" repeat in bursts with one long gap). Every
# word inside a matching 5-gram is dropped. A partial copy of the header at the
# very end of the text (the last page's footer) is dropped too.
# Returns list(text, chars_removed).
.seg_remove_running_headers <- function(x, k = 5L, min_count = 5L, min_gap = 100L, max_gap = 1500L, min_regular = 0.8, max_gap_ratio = 3){
  tok <- strsplit(x, "[[:space:]]+")[[1]]
  tok <- tok[nzchar(tok)]
  n <- length(tok)
  keep_all <- list(text = x, chars_removed = 0L)
  if(n < k * min_count) return(keep_all)
  key <- gsub("[0-9]+", "0", tok)
  idx <- seq_len(n - k + 1L)
  gram <- do.call(paste, c(lapply(0:(k - 1L), function(j) key[idx + j]), sep = " "))
  cnt <- table(gram)
  cand <- names(cnt)[cnt >= min_count]
  if(!length(cand)) return(keep_all)
  flag <- logical(n)
  for(g in cand){
    pos <- which(gram == g)
    gaps <- diff(pos)
    med <- stats::median(gaps)
    if(med >= min_gap && med <= max_gap && mean(gaps >= med / 2 & gaps <= med * 2) >= min_regular && max(gaps) <= max_gap_ratio * med){
      for(p in pos) flag[p:(p + k - 1L)] <- TRUE
    }
  }
  if(!any(flag)) return(keep_all)
  # Most common header run, to catch a partial copy at the end of the text.
  r <- rle(flag)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1L
  runs <- which(r$values)
  run_key <- vapply(runs, function(i) paste(key[starts[i]:ends[i]], collapse = " "), "")
  top <- strsplit(names(sort(table(run_key), decreasing = TRUE))[1], " ", fixed = TRUE)[[1]]
  for(j in rev(seq_len(min(length(top) - 1L, n)))){
    if(j < 3L) break
    tail_idx <- (n - j + 1L):n
    if(identical(unname(key[tail_idx]), top[seq_len(j)])){ flag[tail_idx] <- TRUE; break }
  }
  out <- paste(tok[!flag], collapse = " ")
  list(text = out, chars_removed = nchar(x) - nchar(out))
}

# Speaker turns, found from structure alone: an all-capitals name followed by a
# colon ("SMITH:", "ROSS-NAZZAL:", "MR. JONES:") that recurs. A label counts as a
# speaker when it opens at least 3 turns; a longer label that contains a
# speaker's words (DAVID HOMAN for HOMAN) is the same speaker. The text is a
# speaker-turn transcript when at least 2 speakers qualify and one speaker holds
# at least half of the words spoken. That dominant speaker is the interviewee.
# Another speaker is kept only when the average turn is at least `keep_ratio` as
# long as the interviewee's (a second interviewee); the rest are interviewers and
# are dropped, with labels and any text before the first turn. Plays and other
# texts with several balanced speakers are left alone.
# Returns list(text, is_transcript, speakers, chars_removed).
.SEG_SPEAKER_LABEL <- paste0(
  "(?<![A-Za-z'\u2019.-])(?:(?:MR|MS|MRS|DR)\\. )?",
  "(?:[A-Z]\\.|[A-Z][A-Z'\u2019]+(?:-[A-Z][A-Z'\u2019]+)?)",
  "(?: (?:[A-Z]\\.|[A-Z][A-Z'\u2019]+(?:-[A-Z][A-Z'\u2019]+)?)){0,2}(?=:\\s)")

.seg_keep_interviewee <- function(x, min_turns = 3L, dominant_share = 0.5, keep_ratio = 0.5){
  unchanged <- list(text = x, is_transcript = FALSE, speakers = character(), chars_removed = 0L)
  m <- stringr::str_locate_all(x, .SEG_SPEAKER_LABEL)[[1]]
  if(nrow(m) < 2L * min_turns) return(unchanged)
  lab <- substring(x, m[, 1], m[, 2])
  # Merge name variants: a label that contains all words of a shorter label.
  words <- strsplit(lab, "[ ]+")
  uniq <- unique(lab)
  uw <- strsplit(uniq, "[ ]+")
  canon <- vapply(seq_along(uniq), function(i){
    sub <- which(vapply(seq_along(uniq), function(j)
      j != i && length(uw[[j]]) < length(uw[[i]]) && all(uw[[j]] %in% uw[[i]]), logical(1)))
    if(length(sub)) uniq[sub[which.max(lengths(uw[sub]))]] else uniq[i]
  }, "")
  canon <- unname(canon[match(lab, uniq)])
  # Only recurring labels open a turn; other matches stay inside the running turn.
  turns_n <- table(canon)
  is_spk <- canon %in% names(turns_n)[turns_n >= min_turns]
  if(length(unique(canon[is_spk])) < 2L) return(unchanged)
  b_start <- m[is_spk, 1]; b_end <- m[is_spk, 2]; spk <- canon[is_spk]
  t_from <- b_end + 2L
  t_to <- c(b_start[-1] - 1L, nchar(x))
  body <- trimws(substring(x, t_from, t_to))
  w <- stringr::str_count(body, "\\S+")
  tot <- tapply(w, spk, sum)
  dom <- names(tot)[which.max(tot)]
  if(tot[[dom]] / sum(tot) < dominant_share) return(unchanged)
  avg <- tapply(w, spk, mean)
  keep_lab <- names(avg)[avg >= keep_ratio * avg[[dom]]]
  out <- paste(body[spk %in% keep_lab], collapse = " ")
  list(text = out, is_transcript = TRUE, speakers = keep_lab,
       chars_removed = nchar(x) - nchar(out))
}

# The cuts that need no corpus: front and back cuts, running headers, interviewer
# turns, publisher phrases. The corpus scan for repeated boilerplate (R/boilerplate.R)
# reads this body for every document, so it is a function of its own.
.seg_pre_body <- function(x, phrases = list()){
  s <- .seg_find_start(x)
  e <- .seg_find_end(x, s$pos)
  body <- substr(x, s$pos, e$pos - 1L)
  body <- stringr::str_replace(body, .SEG_NAV_TOKENS, "")
  cut_body <- stringr::str_squish(body)
  hdr <- .seg_remove_running_headers(cut_body)
  spk <- .seg_keep_interviewee(hdr$text)
  body <- .seg_remove_phrases(spk$text, phrases)
  list(body = body, s = s, e = e, hdr = hdr, spk = spk,
       phrase_chars = nchar(spk$text) - nchar(body))
}

# Segments one cleaned text. Order: front and back cuts, running headers,
# interviewer turns, publisher phrases, repeated boilerplate, bare page numbers at
# both ends. `boilerplate` is the flag set from bp_scan() (R/boilerplate.R);
# NULL or empty leaves the result exactly as it was before the detector existed. Returns
# list(body, body_start, body_end, start_detector, end_detector, phrase_chars,
# header_chars, speaker_chars, is_transcript, boilerplate_chars, boilerplate_spans).
segment_body_text <- function(x, phrases = list(), boilerplate = NULL){
  n <- nchar(x)
  pre <- .seg_pre_body(x, phrases)
  s <- pre$s
  e <- pre$e
  body <- pre$body
  boilerplate_chars <- 0L
  boilerplate_spans <- NULL
  if(length(boilerplate)){
    bp <- bp_apply(body, boilerplate)
    body <- bp$body
    boilerplate_chars <- bp$chars_removed
    boilerplate_spans <- bp$spans
  }
  # Bare page numbers at either end (a Gutenberg PDF opens "2 TITLE" and ends "... 73").
  body <- stringr::str_remove(body, "^(\\d{1,3}\\s+)+")
  body <- stringr::str_remove(body, "(\\s+\\d{1,3})+$")
  if(!nzchar(body)){
    return(list(body = x, body_start = 1L, body_end = n, start_detector = "none (empty body)",
                end_detector = "none (empty body)", phrase_chars = 0L, header_chars = 0L,
                speaker_chars = 0L, is_transcript = FALSE,
                boilerplate_chars = 0L, boilerplate_spans = NULL))
  }
  list(body = body, body_start = s$pos, body_end = e$pos - 1L, start_detector = s$how,
       end_detector = e$how, phrase_chars = pre$phrase_chars,
       header_chars = pre$hdr$chars_removed, speaker_chars = pre$spk$chars_removed,
       is_transcript = pre$spk$is_transcript,
       boilerplate_chars = boilerplate_chars, boilerplate_spans = boilerplate_spans)
}

# Flag set of the repeated-boilerplate detector (R/boilerplate.R), saved by step 01 and read by
# steps 06 and 08. Read once per file version.
boilerplate_flags_path <- function() run_path("cache", "boilerplate", "flags.txt")
.bp_cache <- new.env()
boilerplate_flags <- function(){
  path <- boilerplate_flags_path()
  info <- file.info(path)
  key <- paste(path, info$mtime, info$size)
  if(!identical(.bp_cache$key, key)){
    .bp_cache$flags <- bp_read_flags(path)
    .bp_cache$key <- key
  }
  .bp_cache$flags
}

# Body text of one PDF for steps 01, 07 and 08. `text` is extraction$text from
# extract_text_cached(). With shared.segment_body false the text is returned
# whole and nothing is written. Otherwise the body goes to cache/text_body
# (same file name as cache/text) and the result lists the offsets and detectors.
# With shared.detect_boilerplate true the flag set saved by step 01 is applied; step 01
# builds it before it calls this, so `flags` is NULL only in steps 06 and 08 of a run whose
# step 01 did not save one (they then cut as before and raise an alert).
# Settings come from get_cfg(), so call it from a step, not the launcher.
analysis_body <- function(pdf_path, text, step = "01"){
  n <- nchar(text)
  whole <- list(body = text, body_start = 1L, body_end = n, start_detector = "off",
                end_detector = "off", phrase_chars = 0L, header_chars = 0L,
                speaker_chars = 0L, is_transcript = FALSE,
                boilerplate_chars = 0L, boilerplate_spans = NULL)
  if(!isTRUE(get_cfg("segment_body"))) return(whole)
  flags <- NULL
  if(isTRUE(get_cfg("detect_boilerplate"))){
    flags <- boilerplate_flags()
    if(is.null(flags)){
      alert_add(step, "note", "Boilerplate detector inactive",
                c("shared.detect_boilerplate is true but this run has no cache/boilerplate/flags.txt (step 01 writes it).",
                  "The text is cut as before the detector existed. Rerun step 01 to cut repeated cover and wrapper text."))
    }
  }
  res <- segment_body_text(
    text,
    phrases = get_cfg("publisher_phrases"),
    boilerplate = flags)
  body_dir <- run_path("cache", "text_body")
  dir.create(body_dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_file(res$body, file.path(body_dir, paste0(safe_cache_name(pdf_path), ".txt")))
  res
}

# Unreadable PDFs (setting shared.on_unreadable_pdf: stop or skip).
# With "skip", the launcher reads every PDF once before step 01
# (preflight_unreadable_pdfs); a file that neither embedded text nor OCR can
# read is listed in config/skipped_pdfs.txt (absolute paths) and an alert names
# it. Steps 01, 04, 06 and 08 drop those files from their PDF lists, and step 07
# only sees files that have cached text, so every step works on the same corpus.
skipped_pdfs_file <- function() run_path("config", "skipped_pdfs.txt")

skipped_pdf_paths <- function(){
  f <- skipped_pdfs_file()
  if(!file.exists(f)) return(character())
  x <- readLines(f, warn = FALSE)
  normalizePath(x[nzchar(x)], mustWork = FALSE)
}

# Removes skipped PDFs from a vector of PDF paths (class and order are kept).
drop_skipped_pdfs <- function(paths){
  skipped <- skipped_pdf_paths()
  if(length(skipped) == 0 || length(paths) == 0) return(paths)
  paths[!normalizePath(as.character(paths), mustWork = FALSE) %in% skipped]
}

# Reads every PDF through the shared text cache (so later steps reuse the text)
# and records the ones that cannot be read. Returns the skipped paths.
preflight_unreadable_pdfs <- function(pdf_root, ocr_threshold){
  found <- list.files(pdf_root, pattern = "\\.pdf$", recursive = TRUE, full.names = TRUE, all.files = TRUE)
  found <- found[!dir.exists(found)]
  found <- found[order(tolower(found), method = "radix")]
  skipped <- character()
  reasons <- character()
  for(f in found){
    err <- tryCatch({
      extract_text_cached(f, "preflight", "ocr", ocr_threshold)
      NULL
    }, error = function(e) conditionMessage(e))
    if(!is.null(err)){
      skipped <- c(skipped, normalizePath(f, mustWork = FALSE))
      reasons <- c(reasons, err)
    }
  }
  writeLines(skipped, skipped_pdfs_file())
  if(length(skipped) > 0){
    message("FAILOVER [preflight] ", length(skipped), " unreadable PDF(s) skipped (on_unreadable_pdf = skip)")
    alert_add("preflight", "failover",
              paste0(length(skipped), " unreadable PDF(s) skipped; the run continues without them"),
              c("Setting: `on_unreadable_pdf` = `skip` (set it to `stop` to halt the run instead)",
                paste0("Skipped: `", basename(skipped), "` (", reasons, ")"),
                "Every step works on the remaining PDFs. The list is in config/skipped_pdfs.txt of the run folder."))
  }
  invisible(skipped)
}

# TRUE when the tesseract package (a Suggests package) is installed.
tesseract_available <- function() requireNamespace("tesseract", quietly = TRUE)

# OCRs the given pages (default: every page) of a PDF at SEG_OCR_DPI and returns one
# string per page.
ocr_pdf_pages <- function(pdf_path, pages = NULL){
  
  ocr_dir <- tempfile("ocr_")
  dir.create(ocr_dir)
  on.exit(unlink(ocr_dir, recursive = TRUE), add = TRUE)
  
  # Unreadable even for OCR: stop with a message that names the file.
  n_pages <- tryCatch(
    pdftools::pdf_info(pdf_path)$pages,
    error = function(e){
      stop("Cannot read ", basename(pdf_path), ": the embedded text and OCR both failed (",
           conditionMessage(e), "). Repair or remove the file and rerun.", call. = FALSE)
    }
  )
  
  # tesseract is a Suggests package: needed only for PDFs with no usable text layer.
  if(!tesseract_available()){
    stop("Cannot OCR ", basename(pdf_path), ": the embedded text is missing or unusable and the ",
         "tesseract package is not installed. Install it with install.packages(\"tesseract\") ",
         "(it needs the libtesseract system library) and rerun.", call. = FALSE)
  }
  engine <- tesseract::tesseract("eng", options = list(tessedit_pageseg_mode = SEG_OCR_PAGESEG_MODE))
  if(is.null(pages)) pages <- seq_len(n_pages)
  vapply(
    pages,
    function(p){
      png_file <- pdftools::pdf_convert(
        pdf_path,
        pages = p,
        dpi = SEG_OCR_DPI,
        filenames = file.path(ocr_dir, "page_%04d.%s"),
        verbose = FALSE
      )
      on.exit(unlink(png_file), add = TRUE)
      tesseract::ocr(png_file, engine = engine)
    },
    character(1)
  )
}

# OCRs every page of a PDF and returns the text as one string.
ocr_pdf_text <- function(pdf_path){
  paste(ocr_pdf_pages(pdf_path), collapse = " ")
}


# ------------------------------------------------------------
# Progress reporting (console only; never touches outputs)
# ------------------------------------------------------------
# Usage:
#   progress_start("08", c("stage label" = est_seconds, ...))  # prints the estimate
#   progress_step("stage label")        # at the start of each stage
#   progress_item(i, n, "label")        # item i of n inside the current stage
#   progress_tick(k, K, "label")        # finer ticks inside the current item
#   progress_replan(c(...))             # replace the estimates for the stages after the current one
#   progress_done()
# The bar is the share of ESTIMATED total seconds completed, so it moves roughly
# in step with wall-clock time. The remaining-time figure is the estimate for the
# unfinished work, scaled by how fast the run has actually been going.
.progress <- new.env(parent = emptyenv())

format_elapsed <- function(secs){
  secs <- round(as.numeric(secs))
  sprintf("%02d:%02d:%02d", secs %/% 3600, (secs %% 3600) %/% 60, secs %% 60)
}

progress_elapsed <- function(){
  as.numeric(difftime(Sys.time(), .progress$t0, units = "secs"))
}

progress_print_plan <- function(title){
  est <- .progress$est
  cat(sprintf("\n%s\n", title))
  for(i in seq_along(est)){
    cat(sprintf("  %d. %-52s ~%s\n", i, names(est)[i], format_elapsed(est[i])))
  }
  cat(sprintf("  Total estimated run time: ~%s\n", format_elapsed(sum(est))))
  cat("  Assumes the machine is not busy with other heavy work. The remaining-time\n")
  cat("  figure is revised as the run proceeds.\n")
}

progress_start <- function(script, stage_secs){
  .progress$script <- script
  .progress$est <- stage_secs
  .progress$total <- length(stage_secs)
  .progress$step <- 0L
  .progress$within <- 0
  .progress$span <- c(0, 1)
  .progress$stage_secs_actual <- rep(NA_real_, length(stage_secs))
  .progress$stage_t0 <- 0
  .progress$t0 <- Sys.time()
  progress_print_plan(sprintf("[%s] ESTIMATED RUN TIME", script))
  invisible(NULL)
}

# Replaces the estimates for stages after the current one; the current and earlier
# stages take their measured durations.
progress_replan <- function(stage_secs){
  if(is.null(.progress$est)){ return(invisible(NULL)) }
  step <- .progress$step
  est <- .progress$est
  actual <- .progress$stage_secs_actual
  actual[step] <- progress_elapsed() - .progress$stage_t0
  est[seq_len(step)] <- actual[seq_len(step)]
  est[(step + 1L):length(est)] <- stage_secs[(step + 1L):length(est)]
  .progress$est <- est
  progress_print_plan(sprintf("[%s] REVISED ESTIMATE (after text extraction)", .progress$script))
  invisible(NULL)
}

progress_line <- function(label, indent = ""){
  est <- .progress$est
  step <- max(.progress$step, 1L)
  done_est <- sum(est[seq_len(step - 1L)]) + est[step] * .progress$within
  total_est <- sum(est)
  pct <- min(99, 100 * done_est / total_est)
  elapsed <- progress_elapsed()
  # Scale remaining work by observed speed once enough work has completed.
  speed <- if(done_est >= 30) elapsed / done_est else 1
  remaining <- max(0, (total_est - done_est) * speed)
  n_bar <- round(20 * pct / 100)
  cat(sprintf("%s[%s %s %3.0f%% | step %d/%d | elapsed %s | remaining ~%s] %s\n",
              indent, .progress$script, paste0("[", strrep("#", n_bar), strrep("-", 20 - n_bar), "]"),
              pct, step, .progress$total, format_elapsed(elapsed), format_elapsed(remaining), label))
}

progress_step <- function(label){
  now <- progress_elapsed()
  if(.progress$step > 0L){
    .progress$stage_secs_actual[.progress$step] <- now - .progress$stage_t0
  }
  .progress$step <- .progress$step + 1L
  .progress$stage_t0 <- now
  .progress$within <- 0
  .progress$span <- c(0, 1)
  cat("\n")
  progress_line(label)
  invisible(NULL)
}

progress_item <- function(i, n, label = "", show = TRUE){
  .progress$span <- c((i - 1) / n, i / n)
  .progress$within <- .progress$span[1]
  if(!show){ return(invisible(NULL)) }
  progress_line(sprintf("item %d/%d %s", i, n, label), indent = "  ")
  invisible(NULL)
}

progress_tick <- function(k, K, label = ""){
  if(is.null(.progress$est) || .progress$step < 1L){ return(invisible(NULL)) }
  span <- .progress$span
  .progress$within <- span[1] + (span[2] - span[1]) * k / K
  progress_line(sprintf("%s %d/%d", label, k, K), indent = "    ")
  invisible(NULL)
}

progress_done <- function(){
  now <- progress_elapsed()
  cat(sprintf("\n[%s [%s] 100%% | complete | elapsed %s]\n", .progress$script, strrep("#", 20), format_elapsed(now)))
  invisible(NULL)
}

# Cosine similarity between the rows of x and the rows of y (a vector counts as
# one row). A zero row gets similarity 0 with every row.
cosine_similarity_matrix <- function(x, y = x){
  as_rows <- function(m){
    m <- if(is.matrix(m)) m else matrix(m, nrow = 1)
    storage.mode(m) <- "double"
    norms <- sqrt(rowSums(m^2))
    m / ifelse(norms == 0, 1, norms)
  }
  tcrossprod(as_rows(x), as_rows(y))
}

# Splits text into word windows of `chunk_words`, each overlapping the previous by
# `overlap` words (the last window may be shorter). Text of at most `chunk_words`
# words stays whole. Used by steps 01 and 08 to cut documents for the embedder
# and by step 06 to embed each document as the mean of its windows.
split_text_windows <- function(text, chunk_words, overlap){
  words <- unlist(strsplit(text, "\\s+"))
  words <- words[nzchar(words)]
  n <- length(words)
  if(n == 0) return(character(0))
  if(n <= chunk_words) return(paste(words, collapse = " "))
  starts <- seq(1, n, by = max(1, chunk_words - overlap))
  vapply(starts, function(s) paste(words[s:min(n, s + chunk_words - 1)], collapse = " "), character(1))
}

# Step 01's theme for every PDF it analysed (discovery mode): file_name, theme,
# relevance (the share of the PDF's chunks that lean to that theme, 0 to 1) and
# cache_file (the name of its text file in cache/text). A PDF with too little text
# for step 01 has no theme and is not returned. Stops if the file is missing or
# does not cover expected_files.
read_scout_document_themes <- function(run, expected_files = NULL){
  path <- file.path(run, "01_scout", "csv", "SCOUT_Document_Reconnaissance.csv")
  if(!file.exists(path)){
    stop("Step 01 document themes not found; run step 01 first: ", path, call. = FALSE)
  }
  recon <- utils::read.csv(path, stringsAsFactors = FALSE)
  needed <- c("file_name", "main_theme", "theme_strength_percent")
  if(!all(needed %in% names(recon)) || anyDuplicated(recon$file_name)){
    stop("Invalid step 01 document themes: ", path, call. = FALSE)
  }
  recon <- recon[!is.na(recon$main_theme), , drop = FALSE]
  if(!is.null(expected_files) && any(!expected_files %in% recon$file_name)){
    stop("Step 01 document themes do not cover every PDF; rerun step 01.", call. = FALSE)
  }
  data.frame(
    file_name = recon$file_name,
    theme = recon$main_theme,
    relevance = recon$theme_strength_percent / 100,
    cache_file = if("file_path" %in% names(recon)) paste0(safe_cache_name(recon$file_path), ".txt") else NA_character_,
    stringsAsFactors = FALSE
  )
}

# The PDFs step 01 analysed, from its assignments (supplied mode) or its themes
# (discovery mode). A PDF with too little text is left out of both.
scout_analysed_files <- function(run){
  assignments <- load_supplied_assignments(run)
  if(!is.null(assignments)) assignments$file_name else read_scout_document_themes(run)$file_name
}

# Drops the leading folder part (up to the last "_") that all names share; text
# files are named by their PDF's full path.
strip_shared_prefix <- function(x){
  if(length(x) < 2L) return(x)
  chars <- strsplit(x, "")
  n <- min(lengths(chars))
  same <- vapply(seq_len(n), function(i) length(unique(vapply(chars, `[`, "", i))) == 1L, logical(1))
  k <- if(all(same)) n else which(!same)[1] - 1L
  prefix <- substr(x[1], 1L, k)
  substring(x, nchar(sub("[^_]*$", "", prefix)) + 1L)
}

# Says which documents step 06 or 07 leaves out because step 01 did not analyse
# them (console and alert.md). `skipped` and `n_total` count documents.
note_unanalysed_documents <- function(step, skipped, n_total){
  if(!length(skipped)) return(invisible(FALSE))
  detail <- paste0(length(skipped), " of ", n_total, " documents left out: ", paste(sort(skipped), collapse = ", "))
  message("Step ", step, " leaves out documents step 01 did not analyse (too little text): ", detail)
  alert_add(step, "note", "Documents step 01 did not analyse are left out", c(
    detail,
    "Step 01 drops a PDF with fewer than `scout_min_chars` characters of text, or none left in chunks after its filters."))
}


# Unit vectors step 07 compares quotes with, written by step 01 to
# 01_scout/scout/document_centres.rds. `theme` has one row per PDF (named by
# file): the centre of the PDF's theme, NA when it has none. `document` has one
# row per PDF: its own mean chunk embedding.
write_document_centres <- function(path, theme, document){
  stopifnot(identical(rownames(theme), rownames(document)))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(theme = theme, document = document), path)
}

read_document_centres <- function(run, expected_files = NULL){
  path <- file.path(run, "01_scout", "scout", "document_centres.rds")
  if(!file.exists(path)){
    stop("Step 01 document centres not found; rerun step 01: ", path, call. = FALSE)
  }
  centres <- readRDS(path)
  if(!is.list(centres) || !all(c("theme", "document") %in% names(centres)) ||
     !identical(rownames(centres$theme), rownames(centres$document))){
    stop("Invalid step 01 document centres: ", path, call. = FALSE)
  }
  if(!is.null(expected_files) && any(!expected_files %in% rownames(centres$document))){
    stop("Step 01 document centres do not cover every PDF; rerun step 01.", call. = FALSE)
  }
  centres
}

# Stage timings (seconds, elapsed). `acc` collects the inner stages of name_all_themes() and is
# reset with timing_take() so each merge trial is measured alone; `run` holds the step-level totals.
.timing <- new.env(parent = emptyenv())
.timing$acc <- list()
.timing$run <- list()

timing_add <- function(stage, secs, into = "acc"){
  cur <- .timing[[into]]
  cur[[stage]] <- (if(is.null(cur[[stage]])) 0 else cur[[stage]]) + secs
  .timing[[into]] <- cur
  invisible(NULL)
}

# Evaluates `expr` and records its elapsed time under `stage`.
timed <- function(stage, expr, into = "acc"){
  t0 <- proc.time()[["elapsed"]]
  on.exit(timing_add(stage, proc.time()[["elapsed"]] - t0, into))
  expr
}

# Returns the accumulated inner timings (rounded) and clears them.
timing_take <- function(into = "acc"){
  out <- lapply(.timing[[into]], round, 2)
  .timing[[into]] <- list()
  out
}
