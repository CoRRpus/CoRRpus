# Repairs for defects in a PDF's embedded text layer.
#
# Two defects are repaired here. Both come from the PDF, not from this pipeline:
#   - Dropped ligatures. Some fonts store ff, fi, fl, ffi and ffl as one glyph with
#     no Unicode value, and the text layer keeps only an f ("ofcers" for "officers").
#   - Unmapped fonts. A CID font with no Unicode map gives each glyph's index in
#     place of its character, which reads as a shifted alphabet ("WKH" for "the").
#     The characters cannot be trusted, so the page is read again with OCR.

LIGATURES <- c("ffi", "ffl", "ff", "fi", "fl")
LIGATURE_MIN_CHARS <- 3L              # shorter damaged words are too ambiguous
# A text is repaired only when repairs are at least this many per 10,000 words and there
# are at least LIGATURE_MIN_REPAIRS of them. A text with real damage has 11 or more per
# 10,000 words in the test corpora; clean texts reach 5 or fewer, from real words
# that are not in the word list ("fared" read as "flared", "rife" as "rifle").
LIGATURE_MIN_RATE <- 10
LIGATURE_MIN_REPAIRS <- 3L
UNMAPPED_FONT_SHIFTS <- setdiff(1:60, 32L) # 32 maps lower case to upper case: an all-caps page, not a damaged one
UNMAPPED_FONT_MIN_HITS <- 3L          # shifted function words needed on a page
UNMAPPED_FONT_MIN_SHARE <- 0.005      # and their share of the page's tokens
UNMAPPED_FONT_MIN_TYPES <- 2L         # different shifted function words needed
# Three letters or more: a shifted two-letter word is often an ordinary word ("it" shifted by 5 is "do").
UNMAPPED_FONT_WORDS <- c("the", "and", "that", "with", "was", "for", "which", "from", "this", "have", "were", "their", "are", "not")

.english_words_cache <- new.env(parent = emptyenv())

# The word list, read once per session. NULL (with a warning) when the file is missing.
english_words <- function(path = "resources/english_words.txt"){
  path <- shipped_path(path)
  if(is.null(.english_words_cache[[path]])){
    if(!file.exists(path)){
      warning("Word list ", path, " not found; dropped ligatures are not restored.", call. = FALSE)
      return(NULL)
    }
    .english_words_cache[[path]] <- readLines(path, warn = FALSE, encoding = "UTF-8")
  }
  .english_words_cache[[path]]
}

# Every spelling of `word` with one of its f letters read as a ligature. The text layer
# leaves a ligature glyph as a single f ("ofcers" for "officers", "efective" for
# "effective", "unifes" for "unifies").
.ligature_candidates <- function(word){
  at <- gregexpr("f", word, fixed = TRUE)[[1]]
  if(at[1] == -1L) return(character(0))
  unique(unlist(lapply(at, function(i){
    paste0(substr(word, 1L, i - 1L), LIGATURES, substring(word, i + 1L))
  })))
}

# Puts back the ff, fi, fl, ffi and ffl that a PDF's text layer reduced to an f. A word
# that is not in `words` is repaired only when exactly one way of reading one of its f
# letters as a ligature gives a word that is in `words`; an ambiguous or unmatched word
# is left alone, as are words in all capitals (acronyms). The case of the first letter
# is kept. The whole text is left as extracted unless the repairs reach
# LIGATURE_MIN_RATE per 10,000 words (see above).
restore_dropped_ligatures <- function(text, words = english_words()){
  if(is.null(words) || !length(text) || all(is.na(text))) return(text)
  pattern <- paste0("\\b[A-Za-z]{", LIGATURE_MIN_CHARS, ",}\\b")
  all_tokens <- unlist(stringr::str_extract_all(text, pattern))
  tokens <- unique(all_tokens)
  tokens <- tokens[!grepl("^[A-Z]+$", tokens)]
  lower <- stringr::str_to_lower(tokens)
  damaged <- tokens[!lower %in% words]
  cands <- lapply(stringr::str_to_lower(damaged), .ligature_candidates)
  all_cands <- as.character(unlist(cands))
  if(!length(all_cands)) return(text)
  is_word <- all_cands %in% words
  owner <- rep(seq_along(cands), lengths(cands))
  hits <- split(all_cands[is_word], factor(owner[is_word], levels = seq_along(cands)))
  fixes <- vapply(hits, function(h) if(length(unique(h)) == 1L) h[1] else NA_character_, character(1))
  keep <- !is.na(fixes)
  if(!any(keep)) return(text)
  damaged <- damaged[keep]; fixes <- unname(fixes[keep])
  n_repairs <- sum(all_tokens %in% damaged)
  n_words <- length(unlist(stringr::str_extract_all(text, "\\b[A-Za-z]+\\b")))
  if(n_repairs < LIGATURE_MIN_REPAIRS || n_repairs / n_words * 1e4 < LIGATURE_MIN_RATE) return(text)
  fixes <- ifelse(grepl("^[A-Z]", damaged), paste0(stringr::str_to_upper(substr(fixes, 1, 1)), substring(fixes, 2)), fixes)
  stringr::str_replace_all(text, stats::setNames(fixes, paste0("\\b", damaged, "\\b")))
}

# TRUE for each page whose text looks like an unmapped font: the page holds at least
# UNMAPPED_FONT_MIN_HITS words that are function words ("the", "and", ...) written in
# the alphabet shifted by one fixed amount, at least UNMAPPED_FONT_MIN_TYPES different
# ones, and they are at least UNMAPPED_FONT_MIN_SHARE of the page's tokens. Text that merely contains such strings by chance does not
# reach both limits.
pdf_unmapped_font_pages <- function(page_text){
  shifted <- lapply(UNMAPPED_FONT_SHIFTS, function(k){
    vapply(UNMAPPED_FONT_WORDS, function(w) intToUtf8(utf8ToInt(w) - k), character(1))
  })
  vapply(page_text, function(p){
    tokens <- unlist(strsplit(p, "[[:space:][:cntrl:]]+"))
    tokens <- stringr::str_remove_all(tokens, "^[\"'(\\[]+|[\"'.,;:!?)\\]]+$")
    tokens <- tokens[nzchar(tokens)]
    if(length(tokens) < PDF_PAGE_MIN_WORDS) return(FALSE)
    best <- lapply(shifted, function(s) tokens[tokens %in% s])
    hits <- vapply(best, length, integer(1))
    types <- vapply(best, function(b) length(unique(b)), integer(1))
    ok <- hits >= UNMAPPED_FONT_MIN_HITS & types >= UNMAPPED_FONT_MIN_TYPES & hits / length(tokens) >= UNMAPPED_FONT_MIN_SHARE
    any(ok)
  }, logical(1), USE.NAMES = FALSE)
}
