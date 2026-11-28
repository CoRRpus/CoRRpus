# ============================================================
# R/quote_extraction.R
# Step 07: picks the most citable quotes from each article's extracted text.
#
# Per article: clean the text -> split into sentences -> build 1-2 sentence
# candidates -> audit document quality -> drop debris (boilerplate, layout/OCR
# damage, incoherent prose, wrong length) -> rank the rest by embedding
# similarity to the centre of the theme step 01 gave the article (its own centre
# if it has no theme) -> keep a diverse pool. That similarity is the only score;
# there are no word lists or weights.
#
# run_quote_extraction()   reads the text files and step 01's themes, writes the
#                          CSVs, PDF report and effective config
# resolve_quote_params()   the quote: settings (and the embedding settings) as one
#                          list, `params`, that every filter below takes
# rank_quote_candidates()  similarity ranking, diverse pool and document-quality
#                          labels (the embedding function is an argument)
# prepare_one_file()       one text file -> its quality row and candidates passing
#                          every structural filter
#
# Loaded with source("R/quote_extraction.R") from the project root, after
# R/utils.R. The caller attaches yaml, stringr, dplyr, purrr, readr, tibble and
# glue, and sources R/supplied_themes.R (run_quote_extraction reads step 01's
# themes through it). Reads and writes only inside the run folder, run_dir().
# ============================================================

# Every check below takes a character vector and returns one value per text, so a regex is
# compiled once per call, not once per text. A one-text call is the same computation.

# Per text: TRUE if it matches any pattern; all FALSE for an empty list (an empty alternation
# would match everything).
matches_any_pattern <- function(x, patterns, ignore_case = TRUE) {
  if (length(patterns) == 0) return(rep(FALSE, length(x)))
  str_detect(x, regex(paste(patterns, collapse = "|"), ignore_case = ignore_case))
}

# Per text: TRUE if any of `checks` flags it. Each check takes a character vector and returns a
# logical vector; a check sees only the texts the earlier checks did not flag.
any_check <- function(x, checks) {
  flagged <- rep(FALSE, length(x))
  todo <- seq_along(x)
  for (check in checks) {
    if (length(todo) == 0) break
    hit <- check(x[todo]) %in% TRUE
    flagged[todo[hit]] <- TRUE
    todo <- todo[!hit]
  }
  flagged
}

# ============================================================
# FIXED CONVENTIONS (not settings: nothing here is swept or exposed in the YAML)
# Definitions used by the screening and scoring functions below. Changing one
# moves which passages count as clean prose, so they are not user settings.
# ============================================================

# Largest sentence window the candidate gates were built for.
MAX_SENTENCE_WINDOW_LIMIT <- 2L

# Merged columns: a full stop closing a 3+ letter word, then a lowercase word.
# The listed abbreviations are not counted as sentence ends.
LOWERCASE_AFTER_STOP_PATTERN <- "\\b(?!(?:etc|fig|figs|vol|ibid|approx)\\.)[a-z]{3,}\\.\\s+[a-z]{2,}"

# Token-shape rules behind the prose-coherence penalties.
NO_VOWEL_MIN_CHARS <- 4                               # a word this long with no vowel
MALFORMED_TOKEN_PATTERNS <- c("-{2,}", "'{2,}", "[A-Za-z]-$")  # "--", "''", trailing hyphen
STRAY_SHORT_TOKEN_PATTERN <- "^[A-Za-z]{1,2}$"        # 1-2 letters, unless a function word
TITLE_CASE_PATTERN <- "^[A-Z][a-z]+$"

# Column-collision signs in prose_fracture_metrics (English, case-sensitive).
CLAUSE_STARTER_PATTERN <- "\\b(However|Although|While|Because|Consequently|Therefore|Thus|Given|First|Second|Third|Finally|In addition|Moreover|Furthermore|This|These|That|The|A|An)\\b"
MID_SENTENCE_HEADING_PATTERN <- "\\b(abstract|introduction|background|method|methods|methodology|sample|measures|findings|results|discussion|conclusion|conclusions|summary|references|appendix|table|figure)\\b\\s*[:.-]"

# Character screen: symbols outside this class count toward max_symbol; the
# bar, the replacement character and four spaced single letters always reject.
SURFACE_SYMBOL_PATTERN <- "[^A-Za-z0-9 .,;:'\"()\\-\u2013\u2014%]"
SURFACE_REJECT_PATTERNS <- c("\\|", "\ufffd",
                             "\\b[a-zA-Z]{1}\\s+[a-zA-Z]{1}\\s+[a-zA-Z]{1}\\s+[a-zA-Z]{1}\\b")

# Sentence boundary: end punctuation, white space, then a capital, digit or quote.
SENTENCE_BOUNDARY_PATTERN <- "(?<=[.!?])\\s+(?=[A-Z0-9\"'])"

# quote_similarity compares only words longer than this many letters.
SIMILARITY_MIN_WORD_CHARS <- 4L

# ============================================================
# SHARED HELPERS
# ============================================================

safe_chr <- function(x, default = NA_character_) {
  if (is.null(x) || length(x) == 0) default else as.character(x)
}

safe_int <- function(x, default = NA_integer_) {
  if (is.null(x) || length(x) == 0) default else suppressWarnings(as.integer(x))
}

# numerator / denominator, or 0 where the denominator is missing or zero.
bounded_ratio <- function(numerator, denominator) {
  ratio <- numerator / denominator
  ratio[is.na(denominator) | denominator == 0] <- 0
  ratio
}

# ============================================================
# ARTICLE LOOKUP FROM YAML FILE LIST
# ============================================================

# One row per files: entry of the config: file_key (the entry's relative PDF path in
# cache-name form, e.g. L1_Galvin_nd), short_cite, year. Used to label quotes
# with a citation. Step 01 names each cache text file from the full PDF path, so
# a text file belongs to the entry whose file_key ends its name.
build_article_lookup <- function(files) {
  if (is.null(files)) {
    return(tibble(
      file_key = character(),
      short_cite = character(),
      year = integer(),
      pdf_file = character()
    ))
  }
  
  map_dfr(files, function(item) {
    pdf_file <- safe_chr(item$file)
    short_cite <- safe_chr(item$short_cite)
    year <- safe_int(item$year)
    
    tibble(
      file_key = safe_cache_name(pdf_file),
      short_cite = short_cite,
      year = year,
      pdf_file = pdf_file
    )
  }) %>%
    filter(!is.na(file_key), file_key != "")
}


# ============================================================
# ARTICLE LABELING
# ============================================================

# Pulls a key like L2R69_2009 from the filename; else the bare filename.
parse_article_key_from_rawfile <- function(path) {
  fname <- basename(path)
  
  m <- str_match(fname, "([A-Z][0-9]R[0-9]+[A-Za-z]?)_([0-9]{4})")
  
  if (!is.na(m[1, 1])) {
    return(paste0(m[1, 2], "_", m[1, 3]))
  }
  
  str_remove(fname, "\\.txt$")
}

# Display label: short_cite from the YAML if found, else "L2R69 (2009)",
# else the key itself.
parse_article_label <- function(path, article_lookup) {
  key <- parse_article_key_from_rawfile(path)
  stem <- str_remove(basename(path), "\\.txt$")
  
  # The longest matching file_key wins, so "Brown_Hale_nd" is not read as "Hale_nd".
  hit <- article_lookup %>%
    filter(stem == file_key | endsWith(stem, paste0("_", file_key))) %>%
    arrange(desc(nchar(file_key))) %>%
    slice(1)
  
  if (nrow(hit) == 1 && !is.na(hit$short_cite) && hit$short_cite != "") {
    return(hit$short_cite)
  }
  
  m <- str_match(key, "([A-Z][0-9]R[0-9]+[A-Za-z]?)_([0-9]{4})")
  
  if (!is.na(m[1, 1])) {
    return(paste0(m[1, 2], " (", m[1, 3], ")"))
  }
  
  key
}


# ============================================================
# TUNING: TEXT CLEANING
# Pattern lists of text deleted before sentence splitting. The corpus's page
# headers, journal and article titles are in the running_head_patterns list.
# ============================================================

# Drops "NAME:" speaker labels: any all-caps run of 3-36 characters before a
# colon (so also headings like "ABSTRACT:").
remove_transcript_speaker_labels <- function(txt) {
  txt %>%
    str_replace_all(
      regex("\\b[A-Z][A-Z .'-]{2,35}:\\s+", ignore_case = FALSE),
      ""
    )
}

# Drops the corpus's running page headers (the running_head_patterns list, empty
# by default), season-year stamps, clock times, and every standalone 1-3 digit
# number (aimed at page numbers, but numbers in prose are removed too).
remove_page_artifacts <- function(txt, params) {
  # running_head_patterns (YAML): page headers, journal and article titles of one corpus
  for (p in params$running_head_patterns) txt <- str_replace_all(txt, regex(p, ignore_case = TRUE), " ")
  txt %>%
    str_replace_all(
      regex("\\bSpring\\s+[0-9]{4}\\b|\\bFall\\s+[0-9]{4}\\b|\\bWinter\\s+[0-9]{4}\\b|\\bSummer\\s+[0-9]{4}\\b", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all("\\s+[0-9]{1,3}\\s+", " ") %>%
    str_replace_all("\\b[0-9]{1,2}:[0-9]{2}\\b", " ")
}

# Drops database and publisher notices (EBSCO, copyright, download stamps).
remove_obvious_boilerplate <- function(txt) {
  txt %>%
    str_replace_all(
      regex("EBSCOhost:.*?terms-of-use\\.", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("EBSCO Publishing:.*?Account:ehost\\.", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("All rights reserved\\..*?permission from the publisher.*?", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("Copyright of .*? individual use\\.", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("Permission to post .*?(granted|from).*?\\.", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("Course Management System granted.*?\\.", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("Downloaded by \\[.*?\\].*?[0-9]{4}", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("printed on [0-9/ :APM]+ UTC.*?", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("For permission.*?contact.*?\\.", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("This article was downloaded by.*?\\.", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("\u00a9\\s*by\\s*CCC.*?(?=[A-Z][a-z]+\\s+[A-Z][a-z]+|The word|This article|In this|While|Although)", ignore_case = TRUE),
      " "
    ) %>%
    str_replace_all(
      regex("\u00a9\\s*[0-9]{4}\\s*[^.]{0,100}", ignore_case = TRUE),
      " "
    ) %>%
    str_squish()
}

# Full cleaning pass: rejoin hyphenated line breaks, flatten to one line,
# then apply the three removers above.
clean_raw_text <- function(txt, params) {
  txt %>%
    str_replace_all("\\r", "\n") %>%
    str_replace_all("-\\s*\\n\\s*", "") %>%
    str_replace_all("\\n+", " ") %>%
    remove_transcript_speaker_labels() %>%
    remove_obvious_boilerplate() %>%
    remove_page_artifacts(params) %>%
    str_replace_all("\\s+", " ") %>%
    str_squish()
}


# ============================================================
# TUNING: BOILERPLATE AND REFERENCE FILTERS
# Phrase list (YAML boilerplate_phrases) and cutoff that reject metadata and
# citation-heavy quotes.
# ============================================================

# TRUE if the quote contains any listed boilerplate/metadata phrase
# (case-insensitive substring match, no word boundaries).
is_bad_candidate <- function(x, params) {
  matches_any_pattern(x, params$boilerplate_phrases)
}

# TRUE if the quote has 4+ citation-like marks ("(2009)", "pp.", "et al.").
has_too_many_citations_or_refs <- function(x) {
  citation_like_count <- str_count(x, "\\([0-9]{4}[a-z]?\\)") +
    str_count(x, "\\bpp?\\.\\s*[0-9]+") +
    str_count(x, "\\b[A-Z][a-z]+,\\s+[A-Z]\\.\\s*\\([0-9]{4}\\)") +
    str_count(x, "\\b[A-Z][a-z]+\\s+&\\s+[A-Z][a-z]+\\b") +
    str_count(x, "\\bet\\s+al\\.?\\b") +
    str_count(x, "\\bIbid\\.?\\b")
  
  citation_like_count >= 4
}


# ============================================================
# TUNING: LAYOUT / EXTRACTION CONTAMINATION FILTERS
# Pattern lists and cutoffs that flag PDF-layout debris in a quote.
# Several lists hold headings, names, and garbled strings from this corpus.
# ============================================================

# TRUE for bullet glyphs, "Table/Figure N", or listed list-heading phrases.
has_bullet_or_list_artifact <- function(x, params) {
  listed <- if (length(params$list_artifact_phrases) > 0) {
    str_detect(x, regex(paste0("\\b(", paste(params$list_artifact_phrases, collapse = "|"), ")\\b"), ignore_case = TRUE))
  } else {
    rep(FALSE, length(x))
  }
  str_detect(x, "[\u2022\uf0b7\uf0fc\uf0b5\u25aa\u25e6\u25cf\u25a0\u25a1]+") |
    str_detect(x, regex("\\b(Table|Figure)\\s+[0-9]+\\b", ignore_case = TRUE)) |
    listed
}

# Garbled characters from bad font decoding (e.g. "WKH" is a shifted "the").
has_mojibake_artifact <- function(x, params) {
  matches_any_pattern(x, params$mojibake_patterns)
}

# TRUE if 2+ "word- word" line-break hyphens remain.
has_excessive_hyphenation_artifact <- function(x) {
  hyphen_breaks <- str_count(x, "\\b[A-Za-z]{2,}-\\s+[A-Za-z]{2,}\\b")
  hyphen_breaks >= 2
}

# TRUE if 5+ numbers appear together with a table or methods term.
has_table_artifact <- function(x, params) {
  number_count <- str_count(x, "\\b[0-9]+(\\.[0-9]+)?\\b")
  table_term_count <- if (length(params$table_terms) == 0) 0L else str_count(
    x,
    regex(paste0("\\b(", paste(params$table_terms, collapse = "|"), ")\\b"), ignore_case = TRUE)
  )
  
  number_count >= 5 & table_term_count >= 1
}

# TRUE if a listed all-caps heading appears (case-sensitive).
has_heading_artifact <- function(x, params) {
  matches_any_pattern(x, params$heading_patterns, ignore_case = FALSE)
}

# TRUE for a "The Title Words:" opening, a "By First Last" byline, or a listed
# author or document name (YAML title_author_patterns, case-insensitive). The
# two generic shapes are case-sensitive: matched ignoring case they hit any
# "by <word>" and any "The ...:" in ordinary prose.
has_title_or_author_scaffold <- function(x, params) {
  str_detect(x, "^The [A-Z][A-Za-z]+( [A-Z][A-Za-z]+)*:") |
    str_detect(x, "\\bBy [A-Z][A-Za-z.'-]+ [A-Z]") |
    matches_any_pattern(x, params$title_author_patterns)
}

# Text from two page columns merged together: a sentence end followed by a
# lowercase word (the other column's line continues there), listed known
# garbled passages, or 45+ words with few sentence breaks and either dense
# commas/function words or many 1-2 letter words.
has_multi_column_artifact <- function(x, params) {
  shape <- vapply(str_split(x, "\\s+"), function(words) {
    words <- words[nzchar(words)]
    c(length(words), mean(nchar(words) <= 2))
  }, numeric(2))
  word_count <- shape[1, ]
  short_word_ratio <- shape[2, ]
  sentence_like_punctuation <- str_count(x, "[.!?]")
  comma_count <- str_count(x, ",")
  
  common_word_count <- str_count(
    x,
    regex("\\b(the|and|of|to|in|for|with|that|this|is|are|was|were)\\b", ignore_case = TRUE)
  )
  
  has_strange_ordering <- matches_any_pattern(x, params$column_merge_patterns)
  
  # "answers. capacity and": a full stop closing a 3+ letter word, then a
  # lowercase word. Ellipses, closing quotes and abbreviations are excluded.
  lowercase_after_stop <- str_detect(x, LOWERCASE_AFTER_STOP_PATTERN)
  
  # Structural signs that need no listed strings.
  odd_density <- (
    word_count > 45 &
      sentence_like_punctuation <= 1 &
      comma_count >= 3 &
      common_word_count >= 20
  )
  
  short_word_noise <- (
    short_word_ratio > 0.16 &
      word_count > 45 &
      sentence_like_punctuation <= 2
  )
  
  # A text with no words is never flagged.
  (lowercase_after_stop | has_strange_ordering | odd_density | short_word_noise) & word_count > 0
}


# ============================================================
# PROSE-COHERENCE SCORING
# 0-100 score of how much a quote reads like normal prose (higher = better).
# ============================================================

# Words of each text, as a list with one character vector per text.
tokenize_words_for_coherence <- function(x) {
  x %>%
    str_replace_all("[\u201c\u201d]", "\"") %>%
    str_replace_all("[\u2018\u2019]", "'") %>%
    str_extract_all("\\b[A-Za-z][A-Za-z'\\-]*\\b")
}

# The words of all texts as one vector, with `idx` giving the text each belongs to.
flatten_words <- function(tokens) {
  list(words = as.character(unlist(tokens, use.names = FALSE)),
       idx = rep.int(seq_along(tokens), lengths(tokens)))
}

# Per text, the mean of a per-word flag. It uses mean() itself, so a text scored alone or in
# a batch gets the same value to the last bit.
mean_by_text <- function(flag, idx, n) {
  vapply(split(flag, factor(idx, levels = seq_len(n))), mean, numeric(1), USE.NAMES = FALSE)
}


# 0-100 score of how much each text reads like normal prose. Starts at 100 and subtracts
# penalties for a low letter share, odd tokens, few function words, odd sentence length,
# title-case runs, punctuation problems, and several weak signs together. A text with no
# characters or no words scores 0.
prose_coherence_score <- function(x) {
  x <- str_squish(x)
  n <- length(x)
  chars <- nchar(x)

  tokens <- tokenize_words_for_coherence(x)
  word_count <- lengths(tokens)
  flat <- flatten_words(tokens)
  words <- flat$words
  idx <- flat$idx
  lower_words <- str_to_lower(words)

  common_function_words <- coherence_function_words()

  alpha_ratio <- bounded_ratio(str_count(x, "[A-Za-z]"), chars)
  sentence_count <- pmax(1, str_count(x, "[.!?]"))
  avg_sentence_words <- word_count / sentence_count

  function_word_ratio <- mean_by_text(lower_words %in% common_function_words, idx, n)
  one_letter_ratio <- mean_by_text(nchar(words) == 1, idx, n)
  no_vowel_long_ratio <- mean_by_text(nchar(words) >= NO_VOWEL_MIN_CHARS & !str_detect(lower_words, "[aeiouy]"), idx, n)

  # Malformed tokens: "--", "''", trailing hyphen, or a stray 1-2 letter
  # word that is not a function word.
  malformed_token_ratio <- mean_by_text(
    str_detect(words, MALFORMED_TOKEN_PATTERNS[1]) |
      str_detect(words, MALFORMED_TOKEN_PATTERNS[2]) |
      str_detect(words, MALFORMED_TOKEN_PATTERNS[3]) |
      str_detect(words, STRAY_SHORT_TOKEN_PATTERN) & !(lower_words %in% common_function_words),
    idx, n
  )

  title_case_ratio <- mean_by_text(str_detect(words, TITLE_CASE_PATTERN), idx, n)

  # TUNING: cutoffs and penalty sizes from here to the end of the function.
  open_paren <- str_count(x, fixed("("))
  close_paren <- str_count(x, fixed(")"))
  open_quote <- str_count(x, "\"")
  punctuation_balance_problem <- abs(open_paren - close_paren) >= 2 |
    (open_quote %% 2 == 1 & open_quote >= 3)

  excessive_punctuation <- bounded_ratio(str_count(x, "[,;:]"), pmax(1, sentence_count)) > 8
  few_sentence_endings <- word_count >= 55 & sentence_count <= 1
  too_many_sentence_endings <- word_count >= 20 & bounded_ratio(sentence_count, word_count) > 0.14

  # fragment_signal counts how many weak warning signs are present.
  fragment_signal <- 0
  fragment_signal <- fragment_signal + ifelse(one_letter_ratio > 0.035, 1, 0)
  fragment_signal <- fragment_signal + ifelse(no_vowel_long_ratio > 0.035, 1, 0)
  fragment_signal <- fragment_signal + ifelse(malformed_token_ratio > 0.10, 1, 0)
  fragment_signal <- fragment_signal + ifelse(avg_sentence_words > 70, 1, 0)
  fragment_signal <- fragment_signal + ifelse(avg_sentence_words < 6 & word_count >= 25, 1, 0)
  fragment_signal <- fragment_signal + ifelse(title_case_ratio > 0.42 & word_count >= 20, 1, 0)
  fragment_signal <- fragment_signal + ifelse(punctuation_balance_problem, 1, 0)
  fragment_signal <- fragment_signal + ifelse(excessive_punctuation, 1, 0)
  fragment_signal <- fragment_signal + ifelse(few_sentence_endings, 1, 0)
  fragment_signal <- fragment_signal + ifelse(too_many_sentence_endings, 1, 0)

  score <- 100

  # Character and token normality.
  score <- score - ifelse(alpha_ratio < 0.62, 30, 0)
  score <- score - ifelse(alpha_ratio >= 0.62 & alpha_ratio < 0.70, 12, 0)
  score <- score - pmin(28, one_letter_ratio * 280)
  score <- score - pmin(24, no_vowel_long_ratio * 320)
  score <- score - pmin(22, malformed_token_ratio * 160)

  # Few function words ("the", "of", ...) suggests headings, OCR fragments,
  # or reordered columns.
  score <- score - ifelse(function_word_ratio < 0.18 & word_count >= 25, 24, 0)
  score <- score - ifelse((function_word_ratio >= 0.18 & function_word_ratio < 0.23) & word_count >= 25, 10, 0)

  # Sentence shape.
  score <- score - ifelse(avg_sentence_words > 80, 24, 0)
  score <- score - ifelse(avg_sentence_words > 65 & avg_sentence_words <= 80, 12, 0)
  score <- score - ifelse(avg_sentence_words < 6 & word_count >= 25, 16, 0)
  score <- score - ifelse(few_sentence_endings, 12, 0)
  score <- score - ifelse(too_many_sentence_endings, 12, 0)

  # Layout-like title-case chunks and punctuation imbalance.
  score <- score - ifelse(title_case_ratio > 0.50 & word_count >= 20, 20, 0)
  score <- score - ifelse((title_case_ratio > 0.40 & title_case_ratio <= 0.50) & word_count >= 20, 10, 0)
  score <- score - ifelse(punctuation_balance_problem, 10, 0)
  score <- score - ifelse(excessive_punctuation, 10, 0)

  # Several weak signs together cost extra, even if none is severe alone.
  score <- score - ifelse(fragment_signal >= 4, 18, 0)
  score <- score - ifelse(fragment_signal == 3, 10, 0)

  score <- pmax(0, pmin(100, score))
  score[chars == 0 | word_count == 0] <- 0
  score
}


has_low_prose_coherence <- function(x, params) {
  prose_coherence_score(x) < params$min_prose_coherence_score
}



# ============================================================
# PROSE-FRACTURE / COLUMN-COLLISION SCORING
# 0-100 score of how much a quote looks like stitched-together columns or
# lines (higher = worse).
# ============================================================

# TUNING: function-word list used by both the coherence and fracture scores.
coherence_function_words <- function() {
  c(
    "the", "a", "an", "and", "or", "but", "if", "then", "than", "that",
    "this", "these", "those", "there", "their", "they", "them", "it",
    "its", "is", "are", "was", "were", "be", "been", "being", "to",
    "of", "in", "on", "for", "from", "with", "by", "as", "at", "into",
    "about", "over", "under", "between", "through", "because", "while",
    "although", "however", "therefore", "not", "no", "can", "could",
    "should", "would", "may", "might", "must", "will", "shall", "do",
    "does", "did", "have", "has", "had", "we", "our", "you", "your",
    "he", "she", "his", "her", "who", "which", "what", "when", "where",
    "why", "how", "as", "also", "only", "even", "both", "either", "neither"
  )
}

# Per text, the longest run of consecutive content words (4+ letters, not function words);
# long runs suggest words spliced from different lines. `lower_words` holds the words of all
# texts and `idx` the text each belongs to; a run never crosses from one text to the next.
max_content_word_run <- function(lower_words, idx, n) {
  longest <- numeric(n)
  content <- !(lower_words %in% coherence_function_words()) & nchar(lower_words) >= 4
  if (!any(content)) return(longest)

  runs <- rle(idx * 2L + content)
  is_content <- runs$values %% 2L == 1L
  by_text <- tapply(runs$lengths[is_content], runs$values[is_content] %/% 2L, max)
  longest[as.integer(names(by_text))] <- by_text
  longest
}

# Adds points for impossible word pairs, orphan letter fragments, long
# content-word runs, hyphen breaks, run-on structure, and mid-text headings.
# Returns one row per text with the score (0-100, higher is worse) and quote_is_catastrophic
# (1 or 0). A text with no words scores 100 and is catastrophic.
prose_fracture_metrics <- function(x, params) {
  x <- str_squish(x)
  n <- length(x)
  tokens <- tokenize_words_for_coherence(x)
  word_count <- lengths(tokens)
  flat <- flatten_words(tokens)

  # TUNING: word pairs that rarely occur in clean English
  # (e.g. "should of", "the for", "it exist").
  impossible_bigram_patterns <- c(
    "\\b(can|could|should|would|will|must|may|might)\\s+(also\\s+)?(to|of|for|from|with|in|on|at|by|the|a|an)\\b",
    "\\b(the|a|an|this|that|these|those|our|their)\\s+(of|for|from|with|and|or|but|to)\\b",
    "\\b(of|for|from|with|in|on|at|by|to|through|between|under|over|against)\\s+(of|for|from|with|in|on|at|by|to|through|against)\\b",
    "\\b(against|for|of|to|in|on|with|from|by)\\s+the\\s+(of|for|from|with|in|on|at|by|to)\\b",
    "\\b(it|he|she|this|that)\\s+(exist|reflect|indicate|suggest|depend|provide|require|remain|represent|demonstrate|emphasize|include|create|construct|allow|enable|affect|shape)\\b",
    "\\b(was|were|is|are|be|been|being)\\s+(product|protect|construct|demonstrate|provide|require|suggest|indicate|reflect|depend)\\b"
  )

  impossible_bigram_count <- str_count(
    str_to_lower(x),
    regex(paste(impossible_bigram_patterns, collapse = "|"), ignore_case = TRUE)
  )

  # TUNING: patterns for stray single letters left when extraction splits
  # or clips words. The second pattern also matches "a" or "I" before any
  # 3+ letter word.
  orphan_fragment_patterns <- c(
    "\\b[bcdfghjklmnpqrstvwxyz]\\s+(the|a|an|and|of|to|in|for|with|from)\\b",
    "\\b([A-Za-z])\\s+([a-z]{3,})\\b",
    "\\b([a-z]{1,2})\\s+([a-z]{1,2})\\s+([a-z]{4,})\\b"
  )

  orphan_fragment_count <- str_count(
    str_to_lower(x),
    regex(paste(orphan_fragment_patterns, collapse = "|"), ignore_case = TRUE)
  )

  content_run_max <- max_content_word_run(str_to_lower(flat$words), flat$idx, n)
  hyphen_breaks <- str_count(x, "\\b[A-Za-z]{2,}-\\s+[A-Za-z]{2,}\\b")

  # TUNING: cutoffs and point values from here to the end of the function.
  # Column-collision signs: long text with few sentence breaks, many
  # commas/semicolons, and many clause-opening words.
  sentence_count <- pmax(1, str_count(x, "[.!?]"))
  comma_semicolon_count <- str_count(x, "[,;:]")
  avg_sentence_words <- word_count / sentence_count

  clause_starter_count <- str_count(x, regex(CLAUSE_STARTER_PATTERN, ignore_case = FALSE))

  column_collision_count <- 0
  column_collision_count <- column_collision_count + ifelse(word_count >= 45 & sentence_count <= 1 & comma_semicolon_count >= 3, 1, 0)
  column_collision_count <- column_collision_count + ifelse(word_count >= 60 & avg_sentence_words >= 60 & clause_starter_count >= 5, 1, 0)
  column_collision_count <- column_collision_count + ifelse(content_run_max >= 7, 1, 0)
  column_collision_count <- column_collision_count + ifelse(hyphen_breaks >= 2, 1, 0)

  mid_sentence_heading_count <- str_count(x, regex(MID_SENTENCE_HEADING_PATTERN, ignore_case = TRUE))

  sentence_splice_signal <- 0
  sentence_splice_signal <- sentence_splice_signal + ifelse(avg_sentence_words > 75, 1, 0)
  sentence_splice_signal <- sentence_splice_signal + ifelse(word_count >= 45 & str_count(x, "[.!?]") == 0, 1, 0)
  sentence_splice_signal <- sentence_splice_signal + ifelse(comma_semicolon_count >= 7 & sentence_count <= 2, 1, 0)

  score <- 0
  score <- score + pmin(35, impossible_bigram_count * 18)
  score <- score + pmin(30, orphan_fragment_count * 6)
  score <- score + ifelse(content_run_max >= 9, 24, ifelse(content_run_max >= 7, 15, ifelse(content_run_max >= 6, 8, 0)))
  score <- score + pmin(18, hyphen_breaks * 5)
  score <- score + pmin(26, column_collision_count * 13)
  score <- score + pmin(20, mid_sentence_heading_count * 8)
  score <- score + pmin(18, sentence_splice_signal * 8)

  # Several weak signs together cost extra.
  weak_signal_count <-
    ifelse(impossible_bigram_count >= 1, 1, 0) +
    ifelse(orphan_fragment_count >= 3, 1, 0) +
    ifelse(content_run_max >= 6, 1, 0) +
    ifelse(hyphen_breaks >= 2, 1, 0) +
    ifelse(column_collision_count >= 1, 1, 0) +
    ifelse(mid_sentence_heading_count >= 1, 1, 0) +
    ifelse(sentence_splice_signal >= 1, 1, 0)

  score <- score + ifelse(weak_signal_count >= 4, 18, ifelse(weak_signal_count == 3, 10, 0))
  score <- pmax(0, pmin(100, score))

  # Catastrophic if any one of these holds.
  quote_is_catastrophic <- score >= params$catastrophic_prose_fracture_score |
    (score >= params$min_prose_fracture_score_to_pass & word_count >= 35) |
    (impossible_bigram_count >= 2) |
    (orphan_fragment_count >= 8) |
    (content_run_max >= 10) |
    (column_collision_count >= 2 & score >= 45)

  no_words <- word_count == 0
  score[no_words] <- 100
  quote_is_catastrophic[no_words] <- TRUE

  cbind(score = score, quote_is_catastrophic = as.numeric(quote_is_catastrophic))
}

prose_fracture_score <- function(x, params) {
  unname(prose_fracture_metrics(x, params)[, "score"])
}

has_severe_prose_fracture <- function(x, params) {
  prose_fracture_score(x, params) >= params$min_prose_fracture_score_to_pass
}

has_catastrophic_prose_fracture <- function(x, params) {
  unname(prose_fracture_metrics(x, params)[, "quote_is_catastrophic"]) == 1
}


# TRUE if 2+ listed clipped-word fragments appear (e.g. "ilitary").
# The shipped list includes "he", so two uses of the word "he" trigger it.
has_fragmented_missing_letters <- function(x, params) {
  if (length(params$clipped_word_fragments) == 0) return(rep(FALSE, length(x)))
  str_count(x, regex(paste(params$clipped_word_fragments, collapse = "|"), ignore_case = TRUE)) >= 2
}

# Author bios, URLs, cover pages, and endnote-style source citations.
has_front_matter_or_back_matter <- function(x, params) {
  matches_any_pattern(x, params$front_matter_patterns)
}

has_low_semantic_flow <- function(x) {
  word_count <- vapply(str_split(x, "\\s+"), function(words) sum(nzchar(words)), integer(1))
  flagged <- rep(FALSE, length(x))

  # Texts under 35 words are never flagged.
  long <- which(word_count >= 35)
  if (length(long) == 0) return(flagged)
  x <- x[long]

  sentence_count <- pmax(1, str_count(x, "[.!?]"))
  avg_sentence_words <- word_count[long] / sentence_count

  broken_pieces <- str_count(x, "\\b[A-Za-z]{2,}-\\s+[A-Za-z]{2,}\\b") +
    str_count(x, "\\?") +
    str_count(x, "\\[ \\]") +
    str_count(x, "\\.\\.\\.\\.") +
    str_count(x, "\\s-\\s")

  # Long sentences pass unless they also show 2+ broken pieces.
  flagged[long] <- avg_sentence_words > 70 & broken_pieces >= 2
  flagged
}

# TRUE if any layout filter above flags the quote.
is_layout_contaminated_candidate <- function(x, params) {
  x <- str_squish(x)

  any_check(x, list(
    function(z) has_bullet_or_list_artifact(z, params),
    function(z) has_mojibake_artifact(z, params),
    has_excessive_hyphenation_artifact,
    function(z) has_table_artifact(z, params),
    function(z) has_heading_artifact(z, params),
    function(z) has_title_or_author_scaffold(z, params),
    function(z) has_multi_column_artifact(z, params),
    function(z) has_fragmented_missing_letters(z, params),
    function(z) has_front_matter_or_back_matter(z, params),
    has_low_semantic_flow
  ))
}


# ============================================================
# CLEAN-PROSE CHECK
# Character screen plus the combined prose test.
# ============================================================

# Character-level screen. Also rejects "|", the "�" replacement character, and 4 spaced single letters.
passes_prose_surface_screen <- function(x, min_alpha, max_symbol, max_digit,
                                        junk_run_pattern) {
  chars <- nchar(x)

  alpha_ratio <- bounded_ratio(str_count(x, "[A-Za-z]"), chars)
  symbol_ratio <- bounded_ratio(str_count(x, SURFACE_SYMBOL_PATTERN), chars)
  digit_ratio <- bounded_ratio(str_count(x, "[0-9]"), chars)

  matches_any <- function(patterns) {
    Reduce(`|`, lapply(patterns, function(pattern) str_detect(x, pattern)))
  }

  chars > 0 &
    alpha_ratio >= min_alpha &
    symbol_ratio <= max_symbol &
    digit_ratio <= max_digit &
    !matches_any(junk_run_pattern) &
    !matches_any(SURFACE_REJECT_PATTERNS)
}

# TRUE only if the quote passes the character screen,
# both prose scores, the boilerplate filter, and all layout filters.
is_clean_prose_candidate <- function(x, params) {
  x <- str_squish(x)

  # TUNING: character cutoffs (letter, symbol, digit shares).
  clean <- passes_prose_surface_screen(
    x, min_alpha = 0.65, max_symbol = 0.08, max_digit = 0.16,
    junk_run_pattern = c("[_]{2,}", "[=]{2,}", "[~]{2,}")
  )

  # Each test runs only on the texts that passed the ones before it.
  keep_if <- function(clean, passes) {
    left <- which(clean)
    clean[left] <- passes(x[left])
    clean
  }
  clean <- keep_if(clean, function(z) !has_low_prose_coherence(z, params))
  clean <- keep_if(clean, function(z) !has_severe_prose_fracture(z, params))
  clean <- keep_if(clean, function(z) !is_bad_candidate(z, params))
  keep_if(clean, function(z) !is_layout_contaminated_candidate(z, params))
}



# ============================================================
# TUNING: FINAL QUOTE QUALITY VETO
# Hard-coded cutoffs of the final veto.
# ============================================================

has_final_candidate_quality_problem <- function(x, params) {
  x <- str_squish(x)

  # Both checks are structural but reuse the YAML pattern lists.
  any_check(x, list(
    function(z) has_layout_contaminated_candidate_final(z, params),
    function(z) has_severe_prose_fracture(z, params)
  ))
}

# Final-stage layout veto: reuses several layout filters and adds URL,
# long-broken-sentence, and title-case-density checks.
has_layout_contaminated_candidate_final <- function(x, params) {
  x <- str_squish(x)
  
  word_count <- str_count(x, "\\S+")
  sentence_count <- pmax(1, str_count(x, "[.!?]"))
  avg_sentence_words <- word_count / sentence_count
  
  hyphen_breaks <- str_count(x, "\\b[A-Za-z]{2,}-\\s+[A-Za-z]{2,}\\b")
  bracket_blanks <- str_count(x, "\\[ \\]")
  lone_question_marks <- str_count(x, "\\?")
  url_like <- if (length(params$url_markers) > 0) {
    str_detect(x, regex(paste0("\\b(", paste(params$url_markers, collapse = "|"), ")\\b"), ignore_case = TRUE))
  } else {
    rep(FALSE, length(x))
  }
  title_case_chunks <- str_count(x, "\\b[A-Z][a-z]+\\s+[A-Z][a-z]+\\s+[A-Z][a-z]+\\b")
  
  # Missing leading letters / OCR fragments.
  missing_letter_signal <- has_fragmented_missing_letters(x, params)
  
  # Very long single sentence with several broken indicators.
  long_broken_sentence <- avg_sentence_words > 65 &
    (hyphen_breaks + bracket_blanks + lone_question_marks) >= 2
  
  # Excessive title/heading phrase density.
  heading_density <- if (length(params$heading_density_terms) > 0) {
    title_case_chunks >= 4 &
      word_count < 90 &
      str_detect(x, regex(paste0("\\b(", paste(params$heading_density_terms, collapse = "|"), ")\\b"), ignore_case = TRUE))
  } else {
    rep(FALSE, length(x))
  }
  
  flagged <- url_like | missing_letter_signal | long_broken_sentence | heading_density
  left <- which(!flagged)
  flagged[left] <- any_check(x[left], list(
    function(z) has_front_matter_or_back_matter(z, params),
    function(z) has_multi_column_artifact(z, params),
    function(z) has_mojibake_artifact(z, params),
    function(z) has_table_artifact(z, params),
    function(z) has_bullet_or_list_artifact(z, params)
  ))
  flagged
}

# ============================================================
# PER-TEXT RESULT CACHE
# The same candidate text goes through these checks in the window gate, the
# per-quote gate and both scoring tiers. Each check depends only on the text
# (and on the run's params), so its result is computed once per text.
# ============================================================

# One value per text, as the list of rows a cache stores: the elements of a vector, or the
# rows of a matrix.
as_result_rows <- function(result) {
  if (is.matrix(result)) lapply(seq_len(nrow(result)), function(i) result[i, ]) else as.list(result)
}

# The reverse: a vector, or a matrix with one row per text.
from_result_rows <- function(rows) {
  if (length(rows[[1]]) > 1L) do.call(rbind, unname(rows)) else unlist(rows, use.names = FALSE)
}

# Wraps a check that takes a character vector so each distinct text is computed once; the
# texts a call has not seen go to the check together. With `name`, the check takes
# (x, params) and caches in params$memo[[name]], so a run's results never leak into a run
# with other settings. Without `name`, the check takes only the texts and uses one cache
# shared by all runs (its result depends on the text alone). A check returns a vector, or a
# matrix with one row per text.
memoise_by_text <- function(f, name = NULL) {
  force(f)
  shared <- new.env(hash = TRUE, parent = emptyenv())
  function(x, params = NULL) {
    extra <- if (is.null(name)) list() else list(params)
    call_f <- function(texts) do.call(f, c(list(texts), extra))
    if (!is.character(x) || length(x) == 0L) return(call_f(x))
    cache <- if (is.null(name)) shared else params$memo[[name]]
    # The text is the environment key, and R limits names to 10000 bytes.
    storable <- !is.na(x) & nzchar(x) & nchar(x, "bytes") <= 10000L
    rows <- vector("list", length(x))
    if (any(storable)) {
      keys <- x[storable]
      texts <- unique(keys)
      unseen <- texts[!vapply(texts, exists, logical(1), envir = cache, inherits = FALSE, USE.NAMES = FALSE)]
      if (length(unseen)) {
        computed <- as_result_rows(call_f(unseen))
        for (i in seq_along(unseen)) assign(unseen[i], list(computed[[i]]), envir = cache)
      }
      rows[storable] <- lapply(mget(keys, envir = cache), `[[`, 1)
    }
    if (!all(storable)) rows[!storable] <- as_result_rows(call_f(x[!storable]))
    from_result_rows(rows)
  }
}

# The checks that are cached, with their params$memo names.
MEMOISED_QUOTE_CHECKS <- c("prose_fracture_metrics", "is_layout_contaminated_candidate",
                           "has_final_candidate_quality_problem", "is_clean_prose_candidate")

prose_coherence_score <- memoise_by_text(prose_coherence_score)
prose_fracture_metrics <- memoise_by_text(prose_fracture_metrics, "prose_fracture_metrics")
is_layout_contaminated_candidate <- memoise_by_text(is_layout_contaminated_candidate, "is_layout_contaminated_candidate")
has_final_candidate_quality_problem <- memoise_by_text(has_final_candidate_quality_problem, "has_final_candidate_quality_problem")
is_clean_prose_candidate <- memoise_by_text(is_clean_prose_candidate, "is_clean_prose_candidate")


# ============================================================
# SENTENCE AND QUOTE CANDIDATE GENERATION
# ============================================================

sentence_split <- function(txt) {
  str_split(txt, SENTENCE_BOUNDARY_PATTERN)[[1]] %>%
    str_squish() %>%
    discard(~ .x == "")
}

# Sliding windows of 1..max_sentence_window consecutive sentences. Multi-sentence
# windows are kept only if they are not layout-contaminated and pass the final
# quality veto.
make_quote_windows <- function(sentences, params) {
  n <- length(sentences)
  if (n == 0) return(character())

  max_window <- max(1, as.integer(params$max_sentence_window))

  # Every (start, length) pair, in start order and then length order.
  start <- rep(seq_len(n), each = max_window)
  size <- rep(seq_len(max_window), times = n)
  fits <- start + size - 1 <= n
  start <- start[fits]
  size <- size[fits]

  candidate <- sentences[start]
  for (k in seq_len(max_window)[-1]) {
    longer <- size >= k
    candidate[longer] <- paste(candidate[longer], sentences[start[longer] + k - 1])
  }

  multi <- which(size >= 2)
  dropped <- rep(FALSE, length(candidate))
  dropped[multi] <- any_check(candidate[multi], list(
    function(z) is_layout_contaminated_candidate(z, params),
    function(z) has_final_candidate_quality_problem(z, params)
  ))

  unique(str_squish(candidate[!dropped]))
}


# ============================================================
# DIVERSITY SELECTION
# ============================================================

# Word overlap, 0-1: shared / all distinct words longer than 4 letters.
quote_similarity <- function(a, b) {
  aw <- str_split(str_to_lower(a), "\\W+")[[1]]
  bw <- str_split(str_to_lower(b), "\\W+")[[1]]
  
  aw <- aw[nchar(aw) > SIMILARITY_MIN_WORD_CHARS]
  bw <- bw[nchar(bw) > SIMILARITY_MIN_WORD_CHARS]
  
  if (length(aw) == 0 || length(bw) == 0) return(0)
  
  length(intersect(aw, bw)) / length(unique(c(aw, bw)))
}

# Greedy pick in order of theme_similarity: skips any quote whose word overlap
# with an already-picked quote is at or above similarity_threshold.
select_diverse_quotes <- function(df, n, similarity_threshold) {
  df <- arrange(df, desc(theme_similarity))
  keep <- integer()

  for (i in seq_len(nrow(df))) {
    if (length(keep) >= n) break
    overlaps <- map_dbl(df$quote[keep], ~ quote_similarity(df$quote[i], .x))
    if (length(keep) == 0 || max(overlaps, na.rm = TRUE) < similarity_threshold) {
      keep <- c(keep, i)
    }
  }

  df[keep, ]
}


# ============================================================
# STRUCTURAL FILTERS FOR ONE ARTICLE
# ============================================================

# Every filter depends only on the quote text, so they run in sequence and each
# sees only the quotes that passed the earlier ones (cheap filters first). Returns
# the candidates that pass all of them (an empty tibble if none).
gate_quote_candidates <- function(path, article_key, article_label, candidates, params) {
  tibble(
    source_file = file.path("cache", basename(params$text_dir), basename(path)),
    article_key = article_key,
    article = article_label,
    quote = candidates
  ) %>%
    mutate(word_count = str_count(quote, "\\S+")) %>%
    filter(
      word_count >= params$min_quote_words,
      word_count <= params$max_quote_words
    ) %>%
    filter(!has_too_many_citations_or_refs(quote)) %>%
    filter(!is_bad_candidate(quote, params)) %>%
    mutate(prose_coherence_score = prose_coherence_score(quote)) %>%
    filter(prose_coherence_score >= params$min_prose_coherence_score) %>%
    mutate(prose_fracture_score = prose_fracture_score(quote, params)) %>%
    filter(prose_fracture_score < params$min_prose_fracture_score_to_pass) %>%
    filter(!has_catastrophic_prose_fracture(quote, params)) %>%
    filter(!is_layout_contaminated_candidate(quote, params)) %>%
    filter(!has_final_candidate_quality_problem(quote, params)) %>%
    filter(is_clean_prose_candidate(quote, params))
}

# Reads one text file and returns list(quality, candidates): the quotes that pass
# every per-quote filter, and one row counting the windows generated and kept.
prepare_one_file <- function(path, article_lookup, params) {
  article_label <- parse_article_label(path, article_lookup)
  article_key <- parse_article_key_from_rawfile(path)

  clean <- clean_raw_text(read_file(path), params)

  windows <- make_quote_windows(sentence_split(clean), params)

  kept <- if (length(windows) == 0) {
    tibble()
  } else {
    gate_quote_candidates(path, article_key, article_label, windows, params)
  }

  list(
    quality = tibble(
      source_file = file.path("cache", basename(params$text_dir), basename(path)),
      article_key = article_key,
      article = article_label,
      total_candidates = length(windows),
      candidates_passing_filters = nrow(kept)
    ),
    candidates = kept
  )
}



cosine_to_centres <- function(embeddings, centres) {
  unit <- embeddings / pmax(sqrt(rowSums(embeddings^2)), .Machine$double.eps)
  rowSums(unit * centres)
}


# ============================================================
# REPORT WRITER
# ============================================================

# The PDF holds article headers, quote text, and a one-line note when an
# article has fewer than final_n quotes. Similarities and audit columns stay
# in the CSVs.

wrap_pdf_lines <- function(text, width = 92) {
  text <- as.character(text)
  text <- stringr::str_squish(text)
  if (is.na(text) || !nzchar(text)) return(character())
  strwrap(text, width = width, simplify = TRUE)
}

# Note printed under an article with fewer than final_n quotes; NA if full.
quote_short_reason <- function(qrow, n_quotes, final_n) {
  failure_reason <- if ("failure_reason" %in% names(qrow)) as.character(qrow$failure_reason[[1]]) else NA_character_
  failure_reason <- ifelse(is.na(failure_reason) || !nzchar(failure_reason), NA_character_, failure_reason)
  
  if (n_quotes > 0 && n_quotes < final_n) {
    return(glue("Only {n_quotes} reliable quote candidate(s) were available after filtering."))
  }
  
  if (n_quotes >= final_n) {
    return(NA_character_)
  }
  
  if (!is.na(failure_reason)) {
    return(glue("No reliable quote candidates were available after filtering: {failure_reason}."))
  }
  
  "No reliable quote candidates were available after filtering."
}


pdf_start_page <- function(page_state) {
  graphics::par(mar = c(0, 0, 0, 0), family = "sans")
  graphics::plot.new()
  graphics::plot.window(
    xlim = c(0, page_state$page_width),
    ylim = c(0, page_state$page_height),
    xaxs = "i",
    yaxs = "i"
  )
  invisible(page_state)
}


pdf_add_text <- function(page_state, text, size = 10, font = 1, line_gap = 0.23, before = 0, after = 0) {
  if (!page_state$page_open) {
    grDevices::cairo_pdf(
      file = page_state$output_file,
      width = page_state$page_width,
      height = page_state$page_height,
      onefile = TRUE,
      paper = "special"
    )
    page_state$page_open <- TRUE
    page_state$y <- page_state$top_margin
    pdf_start_page(page_state)
  }
  
  lines <- as.character(text)
  lines <- lines[!is.na(lines)]
  needed <- before + length(lines) * line_gap + after
  
  if ((page_state$y - needed) < page_state$bottom_margin) {
    pdf_start_page(page_state)
    page_state$y <- page_state$top_margin
  }
  
  page_state$y <- page_state$y - before
  for (ln in lines) {
    graphics::text(
      x = page_state$left_margin,
      y = page_state$y,
      labels = ln,
      adj = c(0, 1),
      cex = size / 10,
      font = font,
      family = "sans"
    )
    page_state$y <- page_state$y - line_gap
  }
  page_state$y <- page_state$y - after
  page_state
}

write_quote_report_pdf <- function(final_df, quality_df, output_file, final_n) {
  if (file.exists(output_file)) {
    file.remove(output_file)
  }
  
  page_state <- list(
    output_file = output_file,
    page_width = 8.5,
    page_height = 11,
    left_margin = 0.65,
    right_margin = 0.65,
    top_margin = 10.35,
    bottom_margin = 0.65,
    y = 10.35,
    page_open = FALSE
  )
  
  grDevices::cairo_pdf(
    file = output_file,
    width = page_state$page_width,
    height = page_state$page_height,
    onefile = TRUE
  )
  page_state$page_open <- TRUE
  pdf_start_page(page_state)
  
  all_articles <- quality_df %>%
    arrange(article) %>%
    pull(article) %>%
    unique()
  
  for (article_id in all_articles) {
    qrow <- quality_df %>% filter(article == article_id) %>% slice(1)
    article_quotes <- final_df %>%
      filter(article == article_id) %>%
      arrange(final_rank) %>%
      slice_head(n = final_n)
    
    header_lines <- wrap_pdf_lines(glue("{article_id}:"), width = 86)
    page_state <- pdf_add_text(page_state, header_lines, size = 12, font = 2, line_gap = 0.27, before = 0.12, after = 0.10)
    basis <- if (identical(qrow$scoring_basis[1], "theme_centroid")) "the theme's centre" else "the article's own centre (no theme assigned)"
    note <- paste0("Document theme: ", qrow$main_theme[1], " (", qrow$assignment_status[1],
                   "). Quotes are ranked by similarity to ", basis, ". Individual quote alignment requires review.")
    page_state <- pdf_add_text(page_state, wrap_pdf_lines(note, width = 88), size = 9,
      font = 3, line_gap = 0.22, after = 0.10)
    
    if (nrow(article_quotes) == 0) {
      reason <- quote_short_reason(qrow, n_quotes = 0, final_n = final_n)
      reason_lines <- wrap_pdf_lines(reason, width = 88)
      page_state <- pdf_add_text(page_state, reason_lines, size = 9.5, font = 3, line_gap = 0.22, before = 0.03, after = 0.18)
      next
    }
    
    for (i in seq_len(nrow(article_quotes))) {
      q <- article_quotes[i, ]
      quote_text <- glue('{i}. "{q$quote}"')
      quote_lines <- wrap_pdf_lines(quote_text, width = 88)
      page_state <- pdf_add_text(page_state, quote_lines, size = 9.5, font = 1, line_gap = 0.22, before = 0.03, after = 0.09)
    }
    
    if (nrow(article_quotes) < final_n) {
      reason <- quote_short_reason(qrow, n_quotes = nrow(article_quotes), final_n = final_n)
      reason_lines <- wrap_pdf_lines(reason, width = 88)
      page_state <- pdf_add_text(page_state, reason_lines, size = 9.5, font = 3, line_gap = 0.22, before = 0.02, after = 0.18)
    } else {
      page_state <- pdf_add_text(page_state, "", size = 9.5, line_gap = 0.10, before = 0, after = 0.08)
    }
  }
  
  grDevices::dev.off()
}



# ============================================================
# SETTINGS
# ============================================================

# Top-level settings run_quote_extraction() needs from the step-07 config; each
# must be present. `quote` is the quote: block (see QUOTE_BLOCK_SETTINGS).
QUOTE_SETTINGS <- c(
  "segment_body", "embedding_model", "embedding_batch_size",
  "quote_embedding_cache_dir", "on_no_candidates", "quote"
)

#' Check the step-07 settings
#'
#' @param settings List with the keys in QUOTE_SETTINGS.
#' @return `settings`, with `on_no_candidates` validated ("stop" or "continue").
#' @noRd
check_quote_settings <- function(settings) {
  missing <- setdiff(QUOTE_SETTINGS, names(settings))
  if (length(missing) > 0) {
    stop("Step 07 settings missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  settings$on_no_candidates <- check_failover_setting(
    "on_no_candidates", settings$on_no_candidates, c("stop", "continue")
  )
  settings
}

# One setting of the quote: block, logged for the effective config. A key missing
# from the block stops the run.
quote_setting <- function(quote_cfg, name) {
  if (!name %in% names(quote_cfg)) {
    stop("Setting 'quote.", name, "' is missing from the run's execution_config.yaml ",
         "and from pipeline_defaults().", call. = FALSE)
  }
  record_cfg(paste0("quote.", name), quote_cfg[[name]], cfg_source(paste0("quote.", name)))
}

quote_int_setting <- function(quote_cfg, name) {
  val <- suppressWarnings(as.integer(quote_setting(quote_cfg, name)))
  if (length(val) == 0 || is.na(val[1])) stop("Setting 'quote.", name, "' must be a whole number.", call. = FALSE)
  val[1]
}

quote_num_setting <- function(quote_cfg, name) {
  val <- suppressWarnings(as.numeric(quote_setting(quote_cfg, name)))
  if (length(val) == 0 || is.na(val[1])) stop("Setting 'quote.", name, "' must be a number.", call. = FALSE)
  val[1]
}

# A text-pattern list from the quote: block, as a character vector of regular
# expressions (empty entries dropped). An empty list switches its filter off.
quote_pattern_list <- function(quote_cfg, name) {
  out <- as.character(unlist(quote_setting(quote_cfg, name), use.names = FALSE))
  out[!is.na(out) & nzchar(out)]
}

#' Resolve the settings every quote filter reads into one list
#'
#' Every setting of the quote: block comes from the run's config (filled from
#' `pipeline_defaults()` by `load_run_config()`); a key missing from it stops the
#' run. The scalar settings and pattern lists are logged for the effective config.
#' A text-pattern list is a setting like any other, so a run can replace it for
#' its own corpus; an empty list switches its filter off.
#'
#' @param settings Checked step-07 settings (see `check_quote_settings()`).
#' @return A list `params`: the quote: settings under their own names, plus
#'   `text_dir` (the run's cache folder of article texts), `embedding_model`,
#'   `embedding_batch_size`, `embedding_cache_dir`, `memo` (the per-run result
#'   caches of the cached checks) and `model` (an environment holding the
#'   embedding model once it loads).
#' @noRd
resolve_quote_params <- function(settings) {
  quote_cfg <- settings$quote %||% list()
  if (!is.list(quote_cfg)) quote_cfg <- list()

  params <- list(
    phase1_quotes_per_article = quote_int_setting(quote_cfg, "phase1_quotes_per_article"),
    final_quotes_per_article = quote_int_setting(quote_cfg, "final_quotes_per_article"),
    min_quote_words = quote_int_setting(quote_cfg, "min_quote_words"),
    max_quote_words = quote_int_setting(quote_cfg, "max_quote_words"),
    max_sentence_window = quote_int_setting(quote_cfg, "max_sentence_window"),
    diversity_similarity_threshold = quote_num_setting(quote_cfg, "diversity_similarity_threshold"),
    min_prose_coherence_score = quote_num_setting(quote_cfg, "min_prose_coherence_score"),
    min_prose_fracture_score_to_pass = quote_num_setting(quote_cfg, "min_prose_fracture_score_to_pass"),
    catastrophic_prose_fracture_score = quote_num_setting(quote_cfg, "catastrophic_prose_fracture_score")
  )
  if (params$max_sentence_window > MAX_SENTENCE_WINDOW_LIMIT) {
    stop("Setting 'quote.max_sentence_window' is ", params$max_sentence_window, "; ",
         "the quote gates support at most ", MAX_SENTENCE_WINDOW_LIMIT, ".", call. = FALSE)
  }

  pattern_lists <- c("boilerplate_phrases", "list_artifact_phrases", "mojibake_patterns",
                     "heading_patterns", "title_author_patterns", "column_merge_patterns",
                     "running_head_patterns", "clipped_word_fragments", "front_matter_patterns",
                     "table_terms", "url_markers", "heading_density_terms")
  params[pattern_lists] <- lapply(pattern_lists, function(name) quote_pattern_list(quote_cfg, name))

  params$text_dir <- run_path("cache", if (isTRUE(settings$segment_body)) "text_body" else "text")
  params$embedding_model <- settings$embedding_model
  params$embedding_batch_size <- as.integer(settings$embedding_batch_size)
  params$embedding_cache_dir <- as.character(settings$quote_embedding_cache_dir)
  params$memo <- lapply(
    stats::setNames(MEMOISED_QUOTE_CHECKS, MEMOISED_QUOTE_CHECKS),
    function(name) new.env(hash = TRUE, parent = emptyenv())
  )
  params$model <- new.env(parent = emptyenv())
  params
}


# ============================================================
# SIMILARITY TO THE THEME CENTRE
# ============================================================

# One embedding row per text, through the project-level embedding cache; the
# model loads only when the cache misses.
encode_quote_texts <- function(texts, params) {
  encode_with_embedding_cache(
    texts, params$embedding_batch_size, params$embedding_model,
    paste("sbert", as.character(utils::packageVersion("sbert"))),
    params$embedding_cache_dir, "quote_candidate_embeddings",
    function(x, batch_size) {
      if (is.null(params$model$loaded)) {
        params$model$loaded <- sbert::load_model(params$embedding_model, threads = "auto")
      }
      encode_logged(x, params$model$loaded, as.integer(batch_size))
    }
  )
}

# sbert::encode() in slices of whole batches, so every batch holds the same texts as in one
# call and the matrix is identical, with a progress line after each slice.
encode_logged <- function(x, model, batch_size, rows_per_log = 1000L) {
  if (length(x) == 0L) return(sbert::encode(x, model = model, batch_size = batch_size))
  # About rows_per_log texts per progress line, rounded up to whole batches.
  slice <- batch_size * max(1L, ceiling(rows_per_log / batch_size))
  starts <- seq(1L, length(x), by = slice)
  started <- Sys.time()
  message("Encoding ", length(x), " texts...")
  out <- lapply(starts, function(s) {
    rows <- s:min(s + slice - 1L, length(x))
    res <- sbert::encode(x[rows], model = model, batch_size = batch_size)
    if (length(starts) > 1L) {
      message("  encoded ", max(rows), " of ", length(x), " (",
              format(round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1)), " min)")
    }
    res
  })
  if (length(out) == 1L) out[[1]] else do.call(rbind, out)
}

# One row per text file: its theme, how it was assigned, and the unit vector its
# quotes are compared with (rows named by text file). `document_themes` has
# file_name, cache_file, main_theme and assignment_status; `document_centres` is
# step 01's list(theme, document) of matrices.
build_quote_anchors <- function(document_themes, document_centres, text_files) {
  idx <- match(basename(text_files), document_themes$cache_file)
  if (anyNA(idx)) {
    stop("No step 01 theme for text file(s): ", paste(basename(text_files)[is.na(idx)], collapse = ", "),
         "; rerun step 01.", call. = FALSE)
  }
  docs <- document_themes[idx, ]
  theme_centre <- document_centres$theme[docs$file_name, , drop = FALSE]
  has_theme <- docs$main_theme != UNASSIGNED_THEME & stats::complete.cases(theme_centre)

  centres <- document_centres$document[docs$file_name, , drop = FALSE]
  centres[has_theme, ] <- theme_centre[has_theme, ]
  centres <- centres / pmax(sqrt(rowSums(centres^2)), .Machine$double.eps)
  rownames(centres) <- docs$cache_file

  list(
    table = tibble(
      cache_file = docs$cache_file,
      main_theme = docs$main_theme,
      assignment_status = docs$assignment_status,
      scoring_basis = ifelse(has_theme, "theme_centroid", "document_centroid")
    ),
    centres = centres
  )
}

# Step 01's theme for every PDF, from the supplied-theme assignments when the run
# used supplied themes, else from the discovery-mode reconnaissance CSV.
read_quote_document_themes <- function() {
  supplied_assignments <- load_supplied_assignments(run_dir())
  if (is.null(supplied_assignments)) {
    d <- read_scout_document_themes(run_dir())
    data.frame(
      file_name = d$file_name, cache_file = d$cache_file, main_theme = d$theme,
      assignment_status = "step_01_assignment", stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      file_name = supplied_assignments$file_name, cache_file = supplied_assignments$cache_file,
      main_theme = supplied_assignments$main_theme,
      assignment_status = supplied_assignments$assignment_status, stringsAsFactors = FALSE
    )
  }
}

# Adds main_theme, assignment_status and scoring_basis (from `anchors`) after `article`.
add_quote_theme_columns <- function(df, anchors) {
  idx <- match(basename(df$source_file), anchors$table$cache_file)
  df %>%
    mutate(
      main_theme = anchors$table$main_theme[idx],
      assignment_status = anchors$table$assignment_status[idx],
      scoring_basis = anchors$table$scoring_basis[idx]
    ) %>%
    relocate(main_theme, assignment_status, scoring_basis, .after = article)
}


# ============================================================
# RANKING
# ============================================================

#' Rank the candidates and label each article by what it yielded
#'
#' @param candidates_df Candidates passing every structural filter (from
#'   `prepare_one_file()`), with `source_file`, `article_key`, `article`, `quote`,
#'   `word_count`, `prose_coherence_score` and `prose_fracture_score`.
#' @param quality_df One row per article from `prepare_one_file()`.
#' @param anchors From `build_quote_anchors()`.
#' @param params From `resolve_quote_params()`.
#' @param embed Function of a character vector returning one embedding row per
#'   text; the default uses the run's embedding model.
#' @return List with `quality` (the document-quality table, with theme columns,
#'   `quotes_selected`, `document_quality` and `failure_reason`) and `phase1`
#'   (the diverse pool per article, ranked, empty when nothing survived).
#' @noRd
rank_quote_candidates <- function(candidates_df, quality_df, anchors, params,
                                  embed = function(texts) encode_quote_texts(texts, params)) {
  quality_df <- add_quote_theme_columns(quality_df, anchors)

  phase1_df <- tibble()
  if (nrow(candidates_df) > 0) {
    message("Embedding ", nrow(candidates_df), " candidate quotes...")
    embeddings <- embed(candidates_df$quote)
    candidates_df <- candidates_df %>%
      add_quote_theme_columns(anchors) %>%
      mutate(
        theme_similarity = cosine_to_centres(
          embeddings,
          anchors$centres[match(basename(source_file), anchors$table$cache_file), , drop = FALSE]
        )
      )
    rm(embeddings)

    phase1_df <- candidates_df %>%
      (function(d) split(d, factor(d$source_file, levels = unique(d$source_file))))() %>%
      map_dfr(function(d) {
        select_diverse_quotes(d, n = params$phase1_quotes_per_article,
                              similarity_threshold = params$diversity_similarity_threshold) %>%
          mutate(phase1_rank = row_number())
      }) %>%
      select(
        source_file, article_key, article, main_theme, assignment_status, scoring_basis,
        phase1_rank, theme_similarity, word_count, prose_coherence_score, prose_fracture_score, quote
      )
  }

  final_n <- params$final_quotes_per_article
  selected_n <- if (nrow(phase1_df) > 0) count(phase1_df, source_file, name = "n_selected") else tibble(source_file = character(), n_selected = integer())
  quality_df <- quality_df %>%
    left_join(selected_n, by = "source_file") %>%
    mutate(
      quotes_selected = pmin(coalesce(n_selected, 0L), final_n),
      document_quality = case_when(
        total_candidates == 0 ~ "no_text_candidates",
        quotes_selected == 0 ~ "no_quotes_after_filters",
        quotes_selected < final_n ~ "marginal_text_quality",
        TRUE ~ "usable_text"
      ),
      failure_reason = case_when(
        total_candidates == 0 ~ "no sentence-window candidates were generated",
        quotes_selected == 0 ~ "none of the candidates survived the per-quote filters",
        quotes_selected < final_n ~ "partial quote report allowed with fewer than target clean quotes",
        TRUE ~ "enough quotes passed the per-quote filters"
      )
    ) %>%
    select(-n_selected)

  list(quality = quality_df, phase1 = phase1_df)
}


# ============================================================
# RUN
# ============================================================

#' Run step 07: extract and rank the quotes of every article
#'
#' Reads the article texts in `cache/text` (or `cache/text_body`) and step 01's
#' themes and centres, and writes `quote_phase1_candidates.csv`,
#' `quote_document_quality.csv`, `quote_final_top_quotes.csv`,
#' `quote_final_report.pdf` and `07_effective_config.yaml` into `<run>/07_quotes/`.
#'
#' @details Called by [run_pipeline()], which creates the run folder, writes the run's
#' config and runs each step in its own R process. It is not meant to be called directly: it
#' needs the run folder (see [run_dir()]) and the embedding model. See the package vignette
#' for an end-to-end run.
#'
#' @param settings List with the keys in QUOTE_SETTINGS.
#' @param files The config's `files:` list, used to label quotes with a citation.
#' @return Invisibly, the path of the output folder. Stops when no candidate
#'   survives and `on_no_candidates` is "stop".
#' @examples
#' \dontrun{
#' # Needs the embedding model; runs step 07 of a run folder.
#' run_pipeline(input = "pdfs", output_dir = "runs", steps = "07")
#' }
#' @export
run_quote_extraction <- function(settings, files = list()) {
  settings <- check_quote_settings(settings)
  params <- resolve_quote_params(settings)

  if (!requireNamespace("sbert", quietly = TRUE)) {
    stop("Package sbert is required (install.packages(\"sbert\")); building its dependency tok needs a Rust toolchain.", call. = FALSE)
  }
  if (!onnxr::onnx_is_installed()) {
    stop("ONNX Runtime is not installed. Run sbert::install_runtime(cuda = FALSE) once.", call. = FALSE)
  }

  message("QUOTE YAML quote overrides active: ", length(names(settings$quote)))

  output_dir <- run_path("07_quotes")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  phase1_output_csv <- file.path(output_dir, "quote_phase1_candidates.csv")
  quality_output_csv <- file.path(output_dir, "quote_document_quality.csv")
  final_output_csv <- file.path(output_dir, "quote_final_top_quotes.csv")
  final_report_pdf <- file.path(output_dir, "quote_final_report.pdf")
  effective_config_yaml <- file.path(output_dir, "07_effective_config.yaml")
  final_n <- params$final_quotes_per_article

  message("Loaded run config: ", run_path("config", "execution_config.yaml"))
  document_themes <- read_quote_document_themes()

  article_lookup <- build_article_lookup(files)
  message("YAML file records found: ", nrow(article_lookup))

  raw_files <- list.files(params$text_dir, pattern = "\\.txt$", full.names = TRUE, recursive = TRUE)
  if (length(raw_files) == 0) {
    stop("No raw text files found in text_dir: ", params$text_dir)
  }
  message("Raw text files found: ", length(raw_files))
  analysed_text <- basename(raw_files) %in% document_themes$cache_file
  note_unanalysed_documents("07", strip_shared_prefix(basename(raw_files))[!analysed_text], length(raw_files))
  raw_files <- raw_files[analysed_text]

  # Each article's quotes are ranked by cosine similarity to the centre of the
  # theme step 01 gave its PDF. An article with no theme (Unassigned) is ranked
  # against its own centre instead and is labelled document_centroid.
  document_centres <- read_document_centres(run_dir(), document_themes$file_name)
  anchors <- build_quote_anchors(document_themes, document_centres, raw_files)
  message("Articles ranked against a theme centre: ", sum(anchors$table$scoring_basis == "theme_centroid"),
          " of ", nrow(anchors$table))

  message("Starting QUOTE extraction: structural filters, then similarity to the theme centre...")

  prepared <- map(raw_files, prepare_one_file, article_lookup = article_lookup, params = params)
  quality_df <- map_dfr(prepared, "quality")
  candidates_df <- map_dfr(prepared, "candidates")

  message("Candidates passing every structural filter: ", nrow(candidates_df))

  ranked <- rank_quote_candidates(candidates_df, quality_df, anchors, params)
  quality_df <- ranked$quality
  phase1_df <- ranked$phase1

  write_csv(quality_df, quality_output_csv)

  message("Document quality audit written to: ", quality_output_csv)

  if (nrow(phase1_df) == 0) {
    warning("No quote candidates survived the filters. Writing empty final outputs.")

    empty_final <- tibble(
      source_file = character(),
      article_key = character(),
      article = character(),
      main_theme = character(),
      assignment_status = character(),
      scoring_basis = character(),
      final_rank = integer(),
      theme_similarity = numeric(),
      word_count = integer(),
      quote = character()
    )

    write_csv(empty_final %>% select(-final_rank) %>% mutate(
      phase1_rank = integer(), prose_coherence_score = numeric(), prose_fracture_score = numeric()
    ), phase1_output_csv)
    write_csv(empty_final, final_output_csv)

    write_quote_report_pdf(
      final_df = empty_final,
      quality_df = quality_df,
      output_file = final_report_pdf,
      final_n = final_n
    )

    if (identical(settings$on_no_candidates, "continue")) {
      failover_event("07", "on_no_candidates", settings$on_no_candidates,
                     "No quote candidates survived the filters; empty outputs written and step 07 ended without error")
      write_effective_config(effective_config_yaml, "07_quote_extraction.R")
      if (interactive()) stop("QUOTE completed with no reliable quote candidates.")
      return(invisible(output_dir))
    }
    stop("QUOTE completed with no reliable quote candidates. [on_no_candidates = stop]")
  }

  write_csv(phase1_df, phase1_output_csv)

  message("Candidate pool written to: ", phase1_output_csv)

  final_df <- phase1_df %>%
    filter(phase1_rank <= final_n) %>%
    mutate(final_rank = phase1_rank) %>%
    select(
      source_file, article_key, article, main_theme, assignment_status, scoring_basis,
      final_rank, theme_similarity, word_count, quote
    )

  write_csv(final_df, final_output_csv)

  # Summary for alert.md: articles ranked against their own centre.
  own_centre <- quality_df %>%
    filter(scoring_basis == "document_centroid") %>%
    arrange(article)
  if (nrow(own_centre) > 0) {
    alert_add("07", "note",
              paste0(nrow(own_centre), " of ", nrow(quality_df), " articles had no theme; quotes ranked against the article's own centre"), c(
      "Meaning: step 01 left these articles Unassigned, so there was no theme centre to rank against. Their quotes are the passages closest to the article's own average meaning, not to any theme",
      paste0("Articles: ", paste(own_centre$article, collapse = "; "))))
  }

  write_quote_report_pdf(
    final_df = final_df,
    quality_df = quality_df,
    output_file = final_report_pdf,
    final_n = final_n
  )

  message("QUOTE complete.")
  message("Final quote CSV written to: ", final_output_csv)
  message("Final quote PDF report written to: ", final_report_pdf)

  write_effective_config(effective_config_yaml, "07_quote_extraction.R")
  invisible(output_dir)
}
