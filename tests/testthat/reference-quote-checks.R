# Frozen copy of the per-text quote checks as they were before they were vectorised.
# test-quote-extraction.R sources it into its own environment and compares the vectorised
# functions with these on every window of a sample text. Do not edit: its point is to stay
# the original, one text at a time, with no result cache.

matches_any_pattern <- function(x, patterns, ignore_case = TRUE) {
  length(patterns) > 0 &&
    str_detect(x, regex(paste(patterns, collapse = "|"), ignore_case = ignore_case))
}

bounded_ratio <- function(numerator, denominator) {
  if (is.na(denominator) || denominator == 0) return(0)
  numerator / denominator
}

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
  str_detect(x, "[•▪◦●■□]+") ||
    str_detect(x, regex("\\b(Table|Figure)\\s+[0-9]+\\b", ignore_case = TRUE)) ||
    (length(params$list_artifact_phrases) > 0 &&
       str_detect(x, regex(paste0("\\b(", paste(params$list_artifact_phrases, collapse = "|"), ")\\b"), ignore_case = TRUE)))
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
  
  number_count >= 5 && table_term_count >= 1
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
  str_detect(x, "^The [A-Z][A-Za-z]+( [A-Z][A-Za-z]+)*:") ||
    str_detect(x, "\\bBy [A-Z][A-Za-z.'-]+ [A-Z]") ||
    matches_any_pattern(x, params$title_author_patterns)
}

# Text from two page columns merged together: a sentence end followed by a
# lowercase word (the other column's line continues there), listed known
# garbled passages, or 45+ words with few sentence breaks and either dense
# commas/function words or many 1-2 letter words.
has_multi_column_artifact <- function(x, params) {
  words <- str_split(x, "\\s+")[[1]]
  words <- words[nzchar(words)]
  word_count <- length(words)
  
  if (word_count == 0) return(FALSE)
  
  short_word_ratio <- mean(nchar(words) <= 2)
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
    word_count > 45 &&
      sentence_like_punctuation <= 1 &&
      comma_count >= 3 &&
      common_word_count >= 20
  )
  
  short_word_noise <- (
    short_word_ratio > 0.16 &&
      word_count > 45 &&
      sentence_like_punctuation <= 2
  )
  
  lowercase_after_stop || has_strange_ordering || odd_density || short_word_noise
}

tokenize_words_for_coherence <- function(x) {
  x %>%
    str_replace_all("[“”]", "\"") %>%
    str_replace_all("[‘’]", "'") %>%
    str_extract_all("\\b[A-Za-z][A-Za-z'\\-]*\\b") %>%
    .[[1]]
}


# Starts at 100 and subtracts penalties for a low letter share, odd tokens,
# few function words, odd sentence length, title-case runs, punctuation
# problems, and several weak signs together.
# Returns the score plus each component measure.
prose_coherence_metrics <- function(x) {
  x <- str_squish(x)
  chars <- nchar(x)

  if (chars == 0) {
    return(list(
      score = 0,
      word_count = 0,
      sentence_count = 0,
      alpha_ratio = 0,
      function_word_ratio = 0,
      one_letter_ratio = 1,
      no_vowel_long_ratio = 1,
      malformed_token_ratio = 1,
      title_case_ratio = 1,
      avg_sentence_words = 999,
      punctuation_balance_problem = TRUE,
      fragment_signal = 1
    ))
  }

  words <- tokenize_words_for_coherence(x)
  word_count <- length(words)

  if (word_count == 0) {
    return(list(
      score = 0,
      word_count = 0,
      sentence_count = 0,
      alpha_ratio = 0,
      function_word_ratio = 0,
      one_letter_ratio = 1,
      no_vowel_long_ratio = 1,
      malformed_token_ratio = 1,
      title_case_ratio = 1,
      avg_sentence_words = 999,
      punctuation_balance_problem = TRUE,
      fragment_signal = 1
    ))
  }

  lower_words <- str_to_lower(words)

  common_function_words <- coherence_function_words()

  alpha_ratio <- bounded_ratio(str_count(x, "[A-Za-z]"), chars)
  sentence_count <- max(1, str_count(x, "[.!?]"))
  avg_sentence_words <- word_count / sentence_count

  function_word_ratio <- mean(lower_words %in% common_function_words)
  one_letter_ratio <- mean(nchar(words) == 1)
  no_vowel_long_ratio <- mean(nchar(words) >= NO_VOWEL_MIN_CHARS & !str_detect(lower_words, "[aeiouy]"))

  # Malformed tokens: "--", "''", trailing hyphen, or a stray 1-2 letter
  # word that is not a function word.
  malformed_token_ratio <- mean(
    str_detect(words, MALFORMED_TOKEN_PATTERNS[1]) |
      str_detect(words, MALFORMED_TOKEN_PATTERNS[2]) |
      str_detect(words, MALFORMED_TOKEN_PATTERNS[3]) |
      str_detect(words, STRAY_SHORT_TOKEN_PATTERN) & !(lower_words %in% common_function_words)
  )

  title_case_ratio <- mean(str_detect(words, TITLE_CASE_PATTERN))

  # TUNING: cutoffs and penalty sizes from here to the end of the function.
  open_paren <- str_count(x, fixed("("))
  close_paren <- str_count(x, fixed(")"))
  open_quote <- str_count(x, "\"")
  punctuation_balance_problem <- abs(open_paren - close_paren) >= 2 ||
    (open_quote %% 2 == 1 && open_quote >= 3)

  excessive_punctuation <- bounded_ratio(str_count(x, "[,;:]"), max(1, sentence_count)) > 8
  few_sentence_endings <- word_count >= 55 && sentence_count <= 1
  too_many_sentence_endings <- word_count >= 20 && bounded_ratio(sentence_count, word_count) > 0.14

  # fragment_signal counts how many weak warning signs are present.
  fragment_signal <- 0
  fragment_signal <- fragment_signal + ifelse(one_letter_ratio > 0.035, 1, 0)
  fragment_signal <- fragment_signal + ifelse(no_vowel_long_ratio > 0.035, 1, 0)
  fragment_signal <- fragment_signal + ifelse(malformed_token_ratio > 0.10, 1, 0)
  fragment_signal <- fragment_signal + ifelse(avg_sentence_words > 70, 1, 0)
  fragment_signal <- fragment_signal + ifelse(avg_sentence_words < 6 && word_count >= 25, 1, 0)
  fragment_signal <- fragment_signal + ifelse(title_case_ratio > 0.42 && word_count >= 20, 1, 0)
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
  score <- score - ifelse(function_word_ratio < 0.18 && word_count >= 25, 24, 0)
  score <- score - ifelse(function_word_ratio >= 0.18 & function_word_ratio < 0.23 && word_count >= 25, 10, 0)

  # Sentence shape.
  score <- score - ifelse(avg_sentence_words > 80, 24, 0)
  score <- score - ifelse(avg_sentence_words > 65 & avg_sentence_words <= 80, 12, 0)
  score <- score - ifelse(avg_sentence_words < 6 && word_count >= 25, 16, 0)
  score <- score - ifelse(few_sentence_endings, 12, 0)
  score <- score - ifelse(too_many_sentence_endings, 12, 0)

  # Layout-like title-case chunks and punctuation imbalance.
  score <- score - ifelse(title_case_ratio > 0.50 && word_count >= 20, 20, 0)
  score <- score - ifelse(title_case_ratio > 0.40 & title_case_ratio <= 0.50 && word_count >= 20, 10, 0)
  score <- score - ifelse(punctuation_balance_problem, 10, 0)
  score <- score - ifelse(excessive_punctuation, 10, 0)

  # Several weak signs together cost extra, even if none is severe alone.
  score <- score - ifelse(fragment_signal >= 4, 18, 0)
  score <- score - ifelse(fragment_signal == 3, 10, 0)

  score <- max(0, min(100, score))

  list(
    score = score,
    word_count = word_count,
    sentence_count = sentence_count,
    alpha_ratio = alpha_ratio,
    function_word_ratio = function_word_ratio,
    one_letter_ratio = one_letter_ratio,
    no_vowel_long_ratio = no_vowel_long_ratio,
    malformed_token_ratio = malformed_token_ratio,
    title_case_ratio = title_case_ratio,
    avg_sentence_words = avg_sentence_words,
    punctuation_balance_problem = punctuation_balance_problem,
    fragment_signal = fragment_signal
  )
}


prose_coherence_score <- function(x) {
  prose_coherence_metrics(x)$score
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

# Longest run of consecutive content words (4+ letters, not function words);
# long runs suggest words spliced from different lines.
max_content_word_run <- function(words) {
  if (length(words) == 0) return(0)

  lower_words <- str_to_lower(words)
  fw <- coherence_function_words()

  content <- !(lower_words %in% fw) & nchar(lower_words) >= 4

  if (!any(content)) return(0)

  max(rle(content)$lengths[rle(content)$values], na.rm = TRUE)
}

prose_fracture_metrics <- function(x, params) {
  x <- str_squish(x)
  words <- tokenize_words_for_coherence(x)
  word_count <- length(words)

  if (word_count == 0) {
    return(list(
      score = 100,
      impossible_bigram_count = 999,
      orphan_fragment_count = 999,
      content_run_max = 999,
      hyphen_breaks = 999,
      column_collision_count = 999,
      mid_sentence_heading_count = 999,
      sentence_splice_signal = 999,
      quote_is_catastrophic = TRUE
    ))
  }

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

  content_run_max <- max_content_word_run(words)
  hyphen_breaks <- str_count(x, "\\b[A-Za-z]{2,}-\\s+[A-Za-z]{2,}\\b")

  # TUNING: cutoffs and point values from here to the end of the function.
  # Column-collision signs: long text with few sentence breaks, many
  # commas/semicolons, and many clause-opening words.
  sentence_count <- max(1, str_count(x, "[.!?]"))
  comma_semicolon_count <- str_count(x, "[,;:]")
  avg_sentence_words <- word_count / sentence_count

  clause_starter_count <- str_count(x, regex(CLAUSE_STARTER_PATTERN, ignore_case = FALSE))

  column_collision_count <- 0
  column_collision_count <- column_collision_count + ifelse(word_count >= 45 && sentence_count <= 1 && comma_semicolon_count >= 3, 1, 0)
  column_collision_count <- column_collision_count + ifelse(word_count >= 60 && avg_sentence_words >= 60 && clause_starter_count >= 5, 1, 0)
  column_collision_count <- column_collision_count + ifelse(content_run_max >= 7, 1, 0)
  column_collision_count <- column_collision_count + ifelse(hyphen_breaks >= 2, 1, 0)

  mid_sentence_heading_count <- str_count(x, regex(MID_SENTENCE_HEADING_PATTERN, ignore_case = TRUE))

  sentence_splice_signal <- 0
  sentence_splice_signal <- sentence_splice_signal + ifelse(avg_sentence_words > 75, 1, 0)
  sentence_splice_signal <- sentence_splice_signal + ifelse(word_count >= 45 && str_count(x, "[.!?]") == 0, 1, 0)
  sentence_splice_signal <- sentence_splice_signal + ifelse(comma_semicolon_count >= 7 && sentence_count <= 2, 1, 0)

  score <- 0
  score <- score + min(35, impossible_bigram_count * 18)
  score <- score + min(30, orphan_fragment_count * 6)
  score <- score + ifelse(content_run_max >= 9, 24, ifelse(content_run_max >= 7, 15, ifelse(content_run_max >= 6, 8, 0)))
  score <- score + min(18, hyphen_breaks * 5)
  score <- score + min(26, column_collision_count * 13)
  score <- score + min(20, mid_sentence_heading_count * 8)
  score <- score + min(18, sentence_splice_signal * 8)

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
  score <- max(0, min(100, score))

  # Catastrophic if any one of these holds.
  quote_is_catastrophic <- score >= params$catastrophic_prose_fracture_score ||
    (score >= params$min_prose_fracture_score_to_pass && word_count >= 35) ||
    (impossible_bigram_count >= 2) ||
    (orphan_fragment_count >= 8) ||
    (content_run_max >= 10) ||
    (column_collision_count >= 2 && score >= 45)

  list(
    score = score,
    impossible_bigram_count = impossible_bigram_count,
    orphan_fragment_count = orphan_fragment_count,
    content_run_max = content_run_max,
    hyphen_breaks = hyphen_breaks,
    column_collision_count = column_collision_count,
    mid_sentence_heading_count = mid_sentence_heading_count,
    sentence_splice_signal = sentence_splice_signal,
    quote_is_catastrophic = quote_is_catastrophic
  )
}

prose_fracture_score <- function(x, params) {
  prose_fracture_metrics(x, params)$score
}

has_severe_prose_fracture <- function(x, params) {
  prose_fracture_score(x, params) >= params$min_prose_fracture_score_to_pass
}

has_catastrophic_prose_fracture <- function(x, params) {
  prose_fracture_metrics(x, params)$quote_is_catastrophic
}

has_fragmented_missing_letters <- function(x, params) {
  matches <- if (length(params$clipped_word_fragments) == 0) 0L else
    str_count(x, regex(paste(params$clipped_word_fragments, collapse = "|"), ignore_case = TRUE))
  matches >= 2
}

# Author bios, URLs, cover pages, and endnote-style source citations.
has_front_matter_or_back_matter <- function(x, params) {
  matches_any_pattern(x, params$front_matter_patterns)
}

has_low_semantic_flow <- function(x) {
  words <- str_split(x, "\\s+")[[1]]
  words <- words[nzchar(words)]
  word_count <- length(words)
  
  if (word_count < 35) return(FALSE)
  
  sentence_count <- max(1, str_count(x, "[.!?]"))
  avg_sentence_words <- word_count / sentence_count
  
  broken_pieces <- str_count(x, "\\b[A-Za-z]{2,}-\\s+[A-Za-z]{2,}\\b") +
    str_count(x, "\\?") +
    str_count(x, "\\[ \\]") +
    str_count(x, "\\.\\.\\.\\.") +
    str_count(x, "\\s-\\s")
  
  # Long sentences pass unless they also show 2+ broken pieces.
  avg_sentence_words > 70 && broken_pieces >= 2
}

# TRUE if any layout filter above flags the quote.
is_layout_contaminated_candidate <- function(x, params) {
  x <- str_squish(x)
  
  has_bullet_or_list_artifact(x, params) ||
    has_mojibake_artifact(x, params) ||
    has_excessive_hyphenation_artifact(x) ||
    has_table_artifact(x, params) ||
    has_heading_artifact(x, params) ||
    has_title_or_author_scaffold(x, params) ||
    has_multi_column_artifact(x, params) ||
    has_fragmented_missing_letters(x, params) ||
    has_front_matter_or_back_matter(x, params) ||
    has_low_semantic_flow(x)
}

passes_prose_surface_screen <- function(x, min_alpha, max_symbol, max_digit,
                                        junk_run_pattern) {
  chars <- nchar(x)

  if (chars == 0) return(FALSE)

  alpha_ratio <- bounded_ratio(str_count(x, "[A-Za-z]"), chars)
  symbol_ratio <- bounded_ratio(str_count(x, SURFACE_SYMBOL_PATTERN), chars)
  digit_ratio <- bounded_ratio(str_count(x, "[0-9]"), chars)

  if (alpha_ratio < min_alpha) return(FALSE)
  if (symbol_ratio > max_symbol) return(FALSE)
  if (digit_ratio > max_digit) return(FALSE)

  if (any(str_detect(x, junk_run_pattern))) return(FALSE)
  if (any(str_detect(x, SURFACE_REJECT_PATTERNS))) return(FALSE)

  TRUE
}

# TRUE only if the quote passes the character screen,
# both prose scores, the boilerplate filter, and all layout filters.
is_clean_prose_candidate <- function(x, params) {
  x <- str_squish(x)

  # TUNING: character cutoffs (letter, symbol, digit shares).
  if (!passes_prose_surface_screen(
    x, min_alpha = 0.65, max_symbol = 0.08, max_digit = 0.16,
    junk_run_pattern = c("[_]{2,}", "[=]{2,}", "[~]{2,}")
  )) return(FALSE)

  if (has_low_prose_coherence(x, params)) return(FALSE)
  if (has_severe_prose_fracture(x, params)) return(FALSE)
  
  if (is_bad_candidate(x, params)) return(FALSE)
  if (is_layout_contaminated_candidate(x, params)) return(FALSE)
  
  TRUE
}

has_final_candidate_quality_problem <- function(x, params) {
  x <- str_squish(x)

  # Both checks are structural but reuse the YAML pattern lists.
  has_layout_contaminated_candidate_final(x, params) ||
    has_severe_prose_fracture(x, params)
}

# Final-stage layout veto: reuses several layout filters and adds URL,
# long-broken-sentence, and title-case-density checks.
has_layout_contaminated_candidate_final <- function(x, params) {
  x <- str_squish(x)
  
  word_count <- str_count(x, "\\S+")
  sentence_count <- max(1, str_count(x, "[.!?]"))
  avg_sentence_words <- word_count / sentence_count
  
  hyphen_breaks <- str_count(x, "\\b[A-Za-z]{2,}-\\s+[A-Za-z]{2,}\\b")
  bracket_blanks <- str_count(x, "\\[ \\]")
  lone_question_marks <- str_count(x, "\\?")
  url_like <- length(params$url_markers) > 0 &&
    str_detect(x, regex(paste0("\\b(", paste(params$url_markers, collapse = "|"), ")\\b"), ignore_case = TRUE))
  title_case_chunks <- str_count(x, "\\b[A-Z][a-z]+\\s+[A-Z][a-z]+\\s+[A-Z][a-z]+\\b")
  
  # Missing leading letters / OCR fragments.
  missing_letter_signal <- has_fragmented_missing_letters(x, params)
  
  # Very long single sentence with several broken indicators.
  long_broken_sentence <- avg_sentence_words > 65 &&
    (hyphen_breaks + bracket_blanks + lone_question_marks) >= 2
  
  # Excessive title/heading phrase density.
  heading_density <- title_case_chunks >= 4 &&
    word_count < 90 &&
    length(params$heading_density_terms) > 0 &&
    str_detect(x, regex(paste0("\\b(", paste(params$heading_density_terms, collapse = "|"), ")\\b"), ignore_case = TRUE))
  
  url_like ||
    missing_letter_signal ||
    long_broken_sentence ||
    heading_density ||
    has_front_matter_or_back_matter(x, params) ||
    has_multi_column_artifact(x, params) ||
    has_mojibake_artifact(x, params) ||
    has_table_artifact(x, params) ||
    has_bullet_or_list_artifact(x, params)
}

make_quote_windows <- function(sentences, params) {
  n <- length(sentences)
  if (n == 0) return(character())

  max_window <- max(1, as.integer(params$max_sentence_window))
  windows <- character()

  for (i in seq_len(n)) {
    for (w in seq_len(min(max_window, n - i + 1))) {
      candidate <- paste(sentences[i:(i + w - 1)], collapse = " ")

      if (w >= 2 &&
          (is_layout_contaminated_candidate(candidate, params) ||
           has_final_candidate_quality_problem(candidate, params))) {
        next
      }

      windows <- c(windows, candidate)
    }
  }

  unique(str_squish(windows))
}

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
    filter(!map_lgl(quote, has_too_many_citations_or_refs)) %>%
    filter(!map_lgl(quote, is_bad_candidate, params = params)) %>%
    mutate(prose_coherence_score = map_dbl(quote, prose_coherence_score)) %>%
    filter(prose_coherence_score >= params$min_prose_coherence_score) %>%
    mutate(prose_fracture_score = map_dbl(quote, prose_fracture_score, params = params)) %>%
    filter(prose_fracture_score < params$min_prose_fracture_score_to_pass) %>%
    filter(!map_lgl(quote, has_catastrophic_prose_fracture, params = params)) %>%
    filter(!map_lgl(quote, is_layout_contaminated_candidate, params = params)) %>%
    filter(!map_lgl(quote, has_final_candidate_quality_problem, params = params)) %>%
    filter(map_lgl(quote, is_clean_prose_candidate, params = params))
}

