# ============================================================
# R/boilerplate.R
# Repeated boilerplate that differs by source (cover pages, download stamps, wrapper
# lines) and a guard that stops it naming a theme.
#
# Detector: a word sequence that opens or closes a large share of the documents is
# boilerplate. bp_scan() finds those sequences once per run, from all documents;
# bp_apply() removes them from one document body. Both work on the body that
# segment_body_text() has already cut, after publisher_phrases.
#
# Guard: phrase_edge_stats() measures how much of a candidate theme phrase sits in the
# first or last 1% of each document; phrase_is_edge_boilerplate() rejects the phrases
# that sit there in at least 3 documents.
#
# Loaded with source("R/boilerplate.R") from the project root. No dependency on config.
# ============================================================

# TUNING: fixed, not settings. Chosen on five test corpora: requiring at least 5 documents stops
# ordinary body text being cut, and the cover, wrapper and JSTOR text is still cut.
.BP_K <- 5L              # words per sequence
.BP_WINDOW <- 3000L      # characters scanned at each end of a body
.BP_SHARE <- 0.2         # a sequence must open or close at least this share of documents ...
.BP_MIN_DOCS <- 5L       # ... and at least this many (4 still cut an ordinary phrase)
.BP_GAP <- 25L           # tokens bridged between flagged runs inside one end window
# Generic headings and bare numbers are not boilerplate on their own. They are trimmed from the
# leading edge of a flagged run ("3 Contents Select a chapter title ..." keeps "3 Contents").
# Trailing edges are not trimmed: a cover ends "... reading list Contents 1 Contents".
.BP_HEADING_WORDS <- c("contents", "table", "of", "chapter", "chapters", "introduction", "preface",
                       "abstract", "references", "notes", "index", "appendix", "part", "book", "0")

.BP_EDGE <- 0.01         # first and last share of a document counted as its edge
.BP_EDGE_SHARE <- 0.5    # a phrase is rejected when at least this share of its occurrences are at an edge ...
.BP_EDGE_MIN_DOCS <- 3L  # ... in at least this many documents (the pipeline's own minimum corpus size)

# ------------------------------------------------------------
# Detector
# ------------------------------------------------------------

# Whitespace tokens of `x`: the originals, and lower-case copies with every digit run as "0"
# so a changing page number, year or document number still matches.
bp_tokens <- function(x){
  tok <- strsplit(x, "[[:space:]]+")[[1]]
  tok <- tok[nzchar(tok)]
  list(raw = tok, norm = tolower(gsub("[0-9]+", "0", tok)))
}

# Token positions inside the first and last `window` characters (a token counts when it lies
# wholly inside). Short texts have only a head.
bp_edge_index <- function(raw, window){
  len <- nchar(raw) + 1L
  end_pos <- cumsum(len)
  total <- if(length(end_pos)) end_pos[length(end_pos)] else 0L
  head_idx <- which(end_pos <= window)
  tail_idx <- setdiff(which(end_pos - len >= total - window), head_idx)
  list(head = head_idx, tail = tail_idx)
}

# The k-word sequences that start at each of the first length(idx) - k + 1 positions of the
# contiguous token range `idx`.
bp_keys <- function(norm, idx, k){
  if(length(idx) < k) return(character(0))
  starts <- idx[seq_len(length(idx) - k + 1L)]
  do.call(paste, c(lapply(seq_len(k) - 1L, function(j) norm[starts + j]), sep = " "))
}

# Flagged sequences for a corpus. `bodies` is a character vector of document bodies (after the
# segmentation cuts and publisher_phrases). A sequence counts once per document, from either end.
# Returns a sorted character vector with attribute doc_freq (documents per sequence, named).
# Nothing is flagged below `min_docs` documents.
bp_scan <- function(bodies, k = .BP_K, window = .BP_WINDOW, share = .BP_SHARE, min_docs = .BP_MIN_DOCS){
  none <- structure(character(0), doc_freq = stats::setNames(integer(0), character(0)))
  n <- length(bodies)
  if(n < min_docs) return(none)
  per_doc <- lapply(bodies, function(x){
    tok <- bp_tokens(x)
    e <- bp_edge_index(tok$raw, window)
    unique(c(bp_keys(tok$norm, e$head, k), bp_keys(tok$norm, e$tail, k)))
  })
  keys <- unlist(per_doc, use.names = FALSE)
  if(!length(keys)) return(none)
  df <- table(keys)
  df <- df[df >= max(share * n, min_docs)]
  df <- df[order(names(df))]
  structure(names(df), doc_freq = stats::setNames(as.integer(df), names(df)))
}

# Removes the flagged sequences from the first and last window of one body.
# Marked runs lose their leading heading words, runs separated by at most `gap` tokens inside one
# end window are joined (the variable title inside a cover), and the joined runs lose their
# leading heading words again. A text with nothing flagged is returned untouched.
# Returns list(body, spans, chars_removed); spans has one row per removed run.
bp_apply <- function(body, flags, k = .BP_K, window = .BP_WINDOW, gap = .BP_GAP){
  none <- list(body = body, spans = bp_empty_spans(), chars_removed = 0L)
  if(!length(flags) || !nzchar(body)) return(none)
  tok <- bp_tokens(body)
  n <- length(tok$norm)
  if(n < k) return(none)
  e <- bp_edge_index(tok$raw, window)
  freq <- attr(flags, "doc_freq")
  mark <- logical(n)
  docs <- rep(NA_integer_, n)
  for(region in c("head", "tail")){
    idx <- e[[region]]
    if(length(idx) < k) next
    keys <- bp_keys(tok$norm, idx, k)
    hit <- which(keys %in% flags)
    starts <- idx[seq_len(length(idx) - k + 1L)][hit]
    for(j in seq_along(hit)){
      rng <- starts[j]:(starts[j] + k - 1L)
      mark[rng] <- TRUE
      if(!is.null(freq)) docs[rng] <- pmax(docs[rng], freq[[keys[hit[j]]]], na.rm = TRUE)
    }
  }
  if(!any(mark)) return(none)
  mark <- bp_trim_lead(mark, tok$norm)
  for(region in c("head", "tail")){
    marked <- e[[region]][mark[e[[region]]]]
    if(length(marked) < 2L) next
    gaps <- diff(marked)
    for(q in which(gaps > 1L & gaps - 1L <= gap)) mark[(marked[q] + 1L):(marked[q + 1L] - 1L)] <- TRUE
  }
  mark <- bp_trim_lead(mark, tok$norm)
  if(!any(mark)) return(none)
  runs <- rle(mark)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L
  rows <- lapply(which(runs$values), function(j){
    r <- starts[j]:ends[j]
    text <- paste(tok$raw[r], collapse = " ")
    data.frame(
      from = starts[j], to = ends[j],
      where = if(starts[j] %in% e$head) "head" else "tail",
      n_words = length(r), n_chars = nchar(text),
      text = substr(text, 1L, 200L),
      docs_with_sequence = if(all(is.na(docs[r]))) NA_integer_ else max(docs[r], na.rm = TRUE),
      stringsAsFactors = FALSE)
  })
  new_body <- paste(tok$raw[!mark], collapse = " ")
  list(body = new_body, spans = do.call(rbind, rows), chars_removed = nchar(body) - nchar(new_body))
}

bp_empty_spans <- function(){
  data.frame(from = integer(), to = integer(), where = character(), n_words = integer(),
             n_chars = integer(), text = character(), docs_with_sequence = integer(),
             stringsAsFactors = FALSE)
}

# Unmarks heading words and bare numbers at the start of each marked run.
bp_trim_lead <- function(mark, norm){
  if(!any(mark)) return(mark)
  runs <- rle(mark)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L
  for(j in which(runs$values)){
    s <- starts[j]
    while(s <= ends[j] && norm[s] %in% .BP_HEADING_WORDS){
      mark[s] <- FALSE
      s <- s + 1L
    }
  }
  mark
}

# The flag set is saved in the run folder so steps 06 and 08, which run in their own
# processes, cut the same text as step 01. One line per sequence: document count, tab, sequence.
bp_write_flags <- function(flags, path){
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  freq <- attr(flags, "doc_freq")
  n_docs <- if(is.null(freq)) rep(NA_integer_, length(flags)) else unname(freq[flags])
  writeLines(if(length(flags)) paste0(n_docs, "\t", flags) else character(0), path, useBytes = TRUE)
  invisible(path)
}

# Returns the flag set (with doc_freq), or NULL when the file does not exist.
bp_read_flags <- function(path){
  if(!file.exists(path)) return(NULL)
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(lines)]
  parts <- regmatches(lines, regexpr("\t", lines), invert = TRUE)
  n_docs <- suppressWarnings(as.integer(vapply(parts, `[`, "", 1L)))
  flags <- vapply(parts, `[`, "", 2L)
  structure(flags, doc_freq = stats::setNames(n_docs, flags))
}

# ------------------------------------------------------------
# Naming guard
# ------------------------------------------------------------

# Text as the keyphrase tokenizer sees it: lower case, letters and apostrophes, one space between words.
bp_norm_letters <- function(x){
  trimws(gsub("[[:space:]]+", " ", gsub("[^\\p{L}' ]", " ", tolower(x), perl = TRUE)))
}

# For each phrase: occurrences, documents that contain it, and the share of its occurrences in the
# first or last `edge` of a document's characters. `doc_texts` are the analysed bodies, one per
# document in reading order, already passed through bp_norm_letters() (done once by the caller).
# Whole-word matches only. edge_share is NA when the phrase never occurs.
phrase_edge_stats <- function(phrases, doc_texts, edge = .BP_EDGE){
  padded <- paste0(" ", doc_texts, " ")
  lens <- nchar(padded)
  out <- lapply(phrases, function(p){
    q <- bp_norm_letters(p)
    if(!nzchar(q)) return(data.frame(phrase = p, occurrences = 0L, docs = 0L, edge_share = NA_real_,
                                     stringsAsFactors = FALSE))
    needle <- paste0(" ", q, " ")
    rel <- lapply(seq_along(padded), function(d){
      m <- gregexpr(needle, padded[d], fixed = TRUE)[[1]]
      if(m[1] == -1L) numeric(0) else (as.numeric(m) - 1) / lens[d]
    })
    all_rel <- unlist(rel)
    data.frame(phrase = p, occurrences = length(all_rel), docs = sum(lengths(rel) > 0L),
               edge_share = if(length(all_rel)) mean(all_rel <= edge | all_rel >= 1 - edge) else NA_real_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# TRUE for each row of phrase_edge_stats() that the guard rejects.
phrase_is_edge_boilerplate <- function(stats, edge_share = .BP_EDGE_SHARE, min_docs = .BP_EDGE_MIN_DOCS){
  !is.na(stats$edge_share) & stats$edge_share >= edge_share & stats$docs >= min_docs
}

# ------------------------------------------------------------
# Alert text (pure, so it can be tested without a run folder)
# ------------------------------------------------------------

# `spans`: audit rows with file_name, n_words, n_chars and text. `total_chars`: characters of
# analysed text in the corpus, for the share.
bp_alert_details <- function(spans, n_docs, total_chars){
  if(is.null(spans) || nrow(spans) == 0L) return(character(0))
  touched <- length(unique(spans$file_name))
  common <- sort(table(substr(gsub("[0-9]+", "0", spans$text), 1L, 80L)), decreasing = TRUE)
  common <- utils::head(common, 3L)
  c(sprintf("%d words (%d characters) removed from %d of %d documents, %.2f%% of the analysed text.",
            sum(spans$n_words), sum(spans$n_chars), touched, n_docs,
            if(total_chars > 0) 100 * sum(spans$n_chars) / total_chars else 0),
    paste0("Most common: \"", names(common), "\" (", as.integer(common), " cuts)"),
    "Every cut is listed in 01_scout/csv/SCOUT_Boilerplate_Audit.csv.")
}

# `rejected`: rows with cluster, phrase, docs and edge_share.
edge_alert_details <- function(rejected){
  if(is.null(rejected) || nrow(rejected) == 0L) return(character(0))
  c(paste0("Rejected as a theme name: \"", rejected$phrase, "\" (theme ", rejected$cluster, ", ",
           rejected$docs, " documents, ", round(100 * rejected$edge_share), "% of occurrences in the first or last 1% of a document)"),
    "These phrases sit at the start or end of documents (cover pages, running heads, footers). Listed in 01_scout/csv/SCOUT_Phrase_Edge_Rejections.csv.",
    "If a cover differs in every document, or the corpus is too small for the boilerplate detector, the cover words can still affect keyword scores.")
}
