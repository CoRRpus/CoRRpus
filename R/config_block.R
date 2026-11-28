# ============================================================
# R/config_block.R
# Pure helpers for step 04 and steps 06 and 07: theme and reading-type normalizing,
# resolve_themes(), the files: entry of a PDF, the file list of a PDF folder and
# resolve_files() (that list with the researcher's files: overrides applied).
#
# Needs R/utils.R (drop_skipped_pdfs), R/file_metadata.R (infer_file_metadata) and,
# for resolve_themes(), supplied_theme_terms() from R/supplied_themes.R. Loaded with source() from the project root.
# ============================================================

# Normalizes a theme or reading-type block to a named list of character vectors
# (scalars become one-item lists; empty blocks stay empty).
normalize_keyword_block <- function(block, block_name){
  if(!is.list(block) || is.null(names(block))) stop_config_block(block_name, " Invalid")
  out <- list()
  for(key in names(block)){
    clean_key <- trimws(key)
    if(!nzchar(clean_key)) stop_config_block(block_name, " Contains Blank Key")
    value <- block[[key]]
    items <- if(is.null(value)) character()
      else if(is.list(value) || is.character(value)) as.character(unlist(value))
      else stop_config_block(block_name, " Invalid Value For Key: ", clean_key)
    items <- trimws(items)
    out[[clean_key]] <- as.list(items[nzchar(items)])
  }
  out
}

# The themes a run uses, as a named list of term lists, and where they came from.
# `config` is the run's loaded config (its themes key);
# `draft_themes` is the themes block of step 01's draft codebook.
#   supplied: config$themes is non-empty (step 01 scored those themes).
#   draft:    step 01's draft themes.
# Returns list(themes, source, draft) where `draft` is the normalized draft.
resolve_themes <- function(config, draft_themes){
  draft <- normalize_keyword_block(draft_themes, "themes")
  if(length(config$themes) > 0){
    terms <- supplied_theme_terms(config$themes)
    return(list(themes = normalize_keyword_block(terms, "supplied themes"),
                source = "supplied", draft = draft))
  }
  list(themes = draft, source = "draft", draft = draft)
}

infer_file_entry <- function(rel_path){
  meta <- infer_file_metadata(rel_path)
  entry <- list(
    file = rel_path,
    short_cite = meta$short_cite,
    metadata_source = "filename_inference"
  )
  if(meta$year_label == "n.d."){
    entry["year"] <- list(NULL)
    entry$year_label <- meta$year_label
  } else {
    entry$year <- as.integer(meta$year_label)
  }
  entry
}

build_files_from_corpus <- function(pdf_root){
  if(!dir.exists(pdf_root)) stop_config_block("PDF Root Missing: ", pdf_root)
  found <- list.files(pdf_root, pattern = "\\.pdf$", recursive = TRUE, all.files = TRUE)
  found <- found[!dir.exists(file.path(pdf_root, found))]
  found <- found[file.path(pdf_root, found) %in% drop_skipped_pdfs(file.path(pdf_root, found))]
  if(length(found) == 0) stop_config_block("No PDFs Found In: ", pdf_root)
  # Case-insensitive code-point order, as the Python version sorted.
  found <- found[order(tolower(file.path(pdf_root, found)), method = "radix")]
  lapply(found, infer_file_entry)
}

# The folder of the corpus PDFs as a path: relative paths are taken from the project root.
pdf_root_path <- function(pdf_root_dir){
  if(is.null(pdf_root_dir) || !nzchar(trimws(pdf_root_dir))) stop_config_block("shared.pdf_root_dir Missing In Run Config")
  if(grepl("^(/|~|[A-Za-z]:)", pdf_root_dir)) pdf_root_dir else file.path(getwd(), pdf_root_dir)
}

# One entry per PDF under pdf_root (short_cite and year inferred from the file name), with the
# researcher's files: overrides applied. `overrides` is the config's files: list: entries with
# `file` (the PDF's path under pdf_root_dir) and `short_cite` and/or `year`, which replace the
# inferred values. An entry naming a PDF that does not exist stops; one naming a PDF that was
# skipped as unreadable is ignored.
resolve_files <- function(pdf_root, overrides = list()){
  files <- build_files_from_corpus(pdf_root)
  keys <- vapply(files, function(e) e$file, "")
  for(o in overrides){
    if(!is.list(o) || is.null(o$file) || !nzchar(o$file)) stop_config_block("files: An Entry Has No file")
    i <- match(o$file, keys)
    if(is.na(i)){
      if(file.exists(file.path(pdf_root, o$file))) next
      stop_config_block("files: No PDF Named ", o$file, " Under pdf_root_dir")
    }
    if(!is.null(o$short_cite) && nzchar(o$short_cite)) files[[i]]$short_cite <- as.character(o$short_cite)
    if(!is.null(o$year) && !is.na(o$year)){
      year <- suppressWarnings(as.integer(o$year))
      if(is.na(year)) stop_config_block("files: year Of ", o$file, " Is Not A Number: ", o$year)
      files[[i]]$year <- year
      files[[i]]$year_label <- NULL
    }
  }
  files
}

stop_config_block <- function(...) stop(..., call. = FALSE)
