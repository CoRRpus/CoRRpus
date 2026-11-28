# ============================================================
# R/chunk_filter.R
# Drops chunks that are not argument text: reference lists, contents lists and
# acknowledgments. Body segmentation cuts such text at the ends of a document; this
# catches what sits elsewhere (a journal page that opens with the previous article's
# references, a contents page, a preface that thanks people). Step 01 applies it after
# chunking and lists every drop in SCOUT_Chunks_Dropped.csv.
#
# TUNING: fixed, not settings. Checked on 21,000 chunks from five test corpora: every chunk it flags is a reference list,
# contents list or acknowledgment; the looser one-cue acknowledgment rule also hit
# fiction ("I am grateful to ..." in dialogue), so two cues are required.
# Loaded with source("R/chunk_filter.R") from the project root. No dependency on config.
# ============================================================

# Author-date entries: "Baars, B. J. (1997)." and "Author. 1997. Title."
.CF_REF_PAREN <- "\\((1[5-9]|20)\\d{2}[a-z]?(/\\d{4})?\\)\\."
.CF_REF_DOT <- "\\. (1[5-9]|20)\\d{2}[a-z]?\\. "
.CF_REF_MIN <- 5L
# Contents entries: "Book I 3", "Book I · Chapter 2 12", "Chapter 4 79"
.CF_TOC <- "\\b(Book|BOOK|Chapter|CHAPTER|Part|PART) [IVXLC0-9]+\\.?( \u00b7 (Chapter|CHAPTER) [IVXLC0-9]+)? \\d{1,3}\\b"
.CF_TOC_MIN <- 5L
.CF_ACK <- paste0("(?i)acknowledg(e)?ments? (is|are) made|",
                  "\\b(I|we) (am|are) (deeply |especially |most |also )?(grateful|indebted) to|",
                  "used here by permission|originally (appeared|published) in")
.CF_ACK_MIN <- 2L

# One reason per chunk: "reference_list", "contents_list", "acknowledgments", or "" to keep.
chunk_drop_reason <- function(texts){
  refs <- stringr::str_count(texts, .CF_REF_PAREN) + stringr::str_count(texts, .CF_REF_DOT)
  toc <- stringr::str_count(texts, .CF_TOC)
  ack <- stringr::str_count(texts, .CF_ACK)
  ifelse(refs >= .CF_REF_MIN, "reference_list",
         ifelse(toc >= .CF_TOC_MIN, "contents_list",
                ifelse(ack >= .CF_ACK_MIN, "acknowledgments", "")))
}
