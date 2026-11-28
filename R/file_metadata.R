# ============================================================
# R/file_metadata.R
# Citation label and publication year of a PDF: from the config's files: list
# when it has an entry for the file, else inferred from the file name.
#
# Used by step 06 (run_reading_map). Step 04 (R/config_block.R) uses
# infer_file_metadata() too. Step 08 keeps its own copy, so its independence holds.
# Loaded with source("R/file_metadata.R") from the project root; needs R/utils.R
# (normalize_file_key) and stringr.
# ============================================================

# File-name inference, used only when the config has no short_cite or year for a
# file. A year is 15xx to 20xx (not preceded or followed by a digit), or "n.d.". Step 00 also
# accepts years from 1500; step 08 keeps its own copy of the year pattern.
YEAR_OR_ND_PATTERN <- "(?i)(?<![0-9])(1[5-9]|20)\\d{2}(?![0-9])|(?<![a-z])n\\.?d\\.?(?![a-z])"
# With no author text before the year, the label is the file name's first words.
FALLBACK_AUTHOR_WORDS <- 3

#' Leading file code of a file name
#'
#' @param x File names or paths.
#' @return The leading code in lower case (for example "l1r2"), or NA.
#' @noRd
extract_file_code <- function(x){

  x |>
    basename() |>
    tools::file_path_sans_ext() |>
    stringr::str_extract("^L\\d+R\\d+") |>
    stringr::str_to_lower()

}

#' First year or "n.d." in a text
#'
#' @param x One string.
#' @return The first 15xx to 20xx year, "n.d." for an undated marker, else NA.
#' @noRd
extract_year_from_text <- function(x){

  if(is.null(x) || is.na(x) || !nzchar(x)){
    return(NA_character_)
  }

  year <- stringr::str_extract(x, YEAR_OR_ND_PATTERN)

  if(is.na(year)){
    return(NA_character_)
  }

  if(stringr::str_detect(stringr::str_to_lower(year), "n")){
    return("n.d.")
  }

  year

}

#' Citation label and year inferred from a file name
#'
#' Builds a label like "Smith et al. (2019)". Used by step 04 (the files: block)
#' and by step 06 when the config has no short_cite or year for the file.
#' The author part is the text before the year (or before "n.d."); when that is
#' empty it is the first FALLBACK_AUTHOR_WORDS words of the name; a year letter
#' (1992a) stays in the label. The first year or "n.d." marker in the name counts.
#'
#' @param file_name A file name or path.
#' @return A list: `short_cite` (one string) and `year_label` (the year as text,
#'   without a letter, or "n.d.").
#' @noRd
infer_file_metadata <- function(file_name){

  short_name <- file_name |>
    basename() |>
    tools::file_path_sans_ext() |>
    stringr::str_replace_all("[_]+", " ") |>
    stringr::str_replace_all("\\s+", " ") |>
    stringr::str_squish()

  year_label <- extract_year_from_text(short_name)

  if(!is.na(year_label) && year_label != "n.d."){

    author_part <- short_name |>
      stringr::str_replace(
        paste0("(?<![0-9])", year_label, "(?![0-9]).*$"),
        ""
      ) |>
      stringr::str_squish()

  } else {

    author_part <- short_name |>
      stringr::str_replace("(?i)\\bn\\.?d\\.?\\b.*$", "") |>
      stringr::str_squish()

  }

  if(is.na(author_part) || !nzchar(author_part)){

    author_part <- short_name |>
      stringr::str_split("\\s+") |>
      unlist() |>
      head(FALLBACK_AUTHOR_WORDS) |>
      paste(collapse = " ")

  }

  author_part <- author_part |>
    stringr::str_replace_all("[^A-Za-z0-9& ]", " ") |>
    stringr::str_replace_all("\\s+", " ") |>
    stringr::str_squish()

  # Normalize "et al" to "et al." and any-case "and" to lower case.
  author_part <- author_part |>
    stringr::str_replace("(?i)\\bet al\\b", "et al.") |>
    stringr::str_replace("(?i)\\band\\b", "and")

  if(is.na(year_label)){
    year_label <- "n.d."
  }

  # Keep a letter after the year (1992a) so same-author, same-year files differ.
  cite_year <- year_label
  if(year_label != "n.d."){
    suffix <- stringr::str_match(
      short_name,
      paste0("(?<![0-9])", year_label, "([a-z])(?![A-Za-z0-9])")
    )[, 2]
    if(!is.na(suffix)){
      cite_year <- paste0(year_label, suffix)
    }
  }

  list(
    short_cite = paste0(author_part, " (", cite_year, ")"),
    year_label = year_label
  )

}

#' The files: list, or an empty list
#'
#' @param files The config's files: entries (a list of lists), or NULL.
#' @return `files` if it is a list, else an empty list.
#' @noRd
get_config_files_safe <- function(files){

  if(!is.list(files)){
    return(list())
  }

  files

}

#' The config entry for a PDF
#'
#' Matches first by normalized file name, then by file code (both must have one).
#'
#' @param file_name A file name or path.
#' @param config_files List of entries, each with a `file` element.
#' @return The matching entry, or NULL.
#' @noRd
match_file_metadata <- function(file_name, config_files){

  if(length(config_files) == 0){
    return(NULL)
  }

  current_full_key <- normalize_file_key(file_name)
  current_file_code <- extract_file_code(file_name)

  for(entry in config_files){

    if(is.null(entry$file)){
      next
    }

    entry_full_key <- normalize_file_key(entry$file)
    entry_file_code <- extract_file_code(entry$file)

    # First choice: normalized file names match.
    if(!is.na(entry_full_key) &&
       !is.na(current_full_key) &&
       entry_full_key == current_full_key){
      return(entry)
    }

    # Second choice: file codes (like L1R1) match; both must have one.
    if(!is.na(entry_file_code) &&
       !is.na(current_file_code) &&
       entry_file_code == current_file_code){
      return(entry)
    }

  }

  NULL

}
