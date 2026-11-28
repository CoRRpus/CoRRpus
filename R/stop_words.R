# The stop-word list shared by steps 01 and 08.

#' Load the stop words
#'
#' Reads the stop-word file (`stopwords/stopwords.txt`, setting `stop_words_file`; a path
#' that does not exist is looked up among the files shipped in `inst/`) and adds
#' the course's own words (setting `extra_stop_words`). Entries are lower-cased and
#' whitespace-squished; blank lines and duplicates are dropped. A multi-word entry stays
#' one entry.
#'
#' @param path Path of the stop-word file, one entry per line.
#' @param extra Course-specific entries (a character vector or a list of strings).
#' @return A character vector of unique stop-word entries.
#' @noRd
load_stop_words <- function(path, extra = character(0)){
  path <- shipped_path(path)
  if(!is.character(path) || length(path) != 1L || !file.exists(path)){
    stop("Stop-word file not found: ", paste(path, collapse = ", "), call. = FALSE)
  }
  words <- c(readLines(path, warn = FALSE, encoding = "UTF-8"), as.character(unlist(extra)))
  words <- stringr::str_squish(stringr::str_to_lower(words))
  unique(words[nzchar(words)])
}
