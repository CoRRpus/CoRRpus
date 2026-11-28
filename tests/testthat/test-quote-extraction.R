suppressPackageStartupMessages({
  library(stringr); library(dplyr); library(purrr); library(readr); library(tibble); library(glue)
})
source_r("utils.R")
source_r("defaults.R")
source_r("quote_extraction.R")

run_folder <- tempfile("quote_run_")
dir.create(file.path(run_folder, "cache", "text"), recursive = TRUE)
Sys.setenv(QRP_RUN_DIR = run_folder)

defaults <- pipeline_defaults()$step_07_quotes
make_settings <- function(quote = list()) {
  list(segment_body = FALSE, embedding_model = "none", embedding_batch_size = 8L,
       quote_embedding_cache_dir = "", on_no_candidates = "stop",
       quote = utils::modifyList(defaults$quote, quote))
}
make_params <- function(quote = list()) {
  utils::capture.output(p <- resolve_quote_params(make_settings(quote)))
  p
}

good <- paste(
  "Teachers described how the new curriculum changed the way they planned their weekly lessons,",
  "because the students asked more questions about the examples than they had in earlier years."
)
filler <- "Short note."

test_that("check_quote_settings stops on a missing key or a bad fallback", {
  s <- make_settings()
  expect_equal(check_quote_settings(s)$on_no_candidates, "stop")
  expect_error(check_quote_settings(s[names(s) != "embedding_model"]), "embedding_model")
  s$on_no_candidates <- "ignore"
  expect_error(check_quote_settings(s), "on_no_candidates")
})

test_that("resolve_quote_params reads the quote block and stops on bad values", {
  p <- make_params(list(min_quote_words = 7L, boilerplate_phrases = list("All rights reserved", "")))
  expect_equal(p$min_quote_words, 7L)
  expect_equal(p$boilerplate_phrases, "All rights reserved")
  expect_equal(p$text_dir, file.path(run_folder, "cache", "text"))
  expect_error(make_params(list(max_sentence_window = 3L)), "at most 2")
  s <- make_settings()
  s$quote$min_quote_words <- NULL
  expect_error(resolve_quote_params(s), "min_quote_words")
  s <- make_settings(list(min_quote_words = "many"))
  expect_error(resolve_quote_params(s), "whole number")
})

test_that("segment_body switches the text folder", {
  s <- make_settings()
  s$segment_body <- TRUE
  utils::capture.output(p <- resolve_quote_params(s))
  expect_equal(basename(p$text_dir), "text_body")
})

test_that("cached checks do not leak between params", {
  lenient <- make_params(list(min_prose_coherence_score = 0))
  strict <- make_params(list(min_prose_coherence_score = 101))
  expect_true(is_clean_prose_candidate(good, lenient))
  expect_false(is_clean_prose_candidate(good, strict))
  # Asking again answers from each run's own cache.
  expect_true(is_clean_prose_candidate(good, lenient))
  expect_false(is_clean_prose_candidate(good, strict))
})

test_that("make_quote_windows builds 1- and 2-sentence windows", {
  sentences <- c(good, "The head of department later confirmed that the timetable would stay the same through the autumn term.")
  one <- make_quote_windows(sentences, make_params(list(max_sentence_window = 1L)))
  two <- make_quote_windows(sentences, make_params(list(max_sentence_window = 2L)))
  expect_length(one, 2)
  expect_length(two, 3)
  expect_equal(two[2], paste(sentences, collapse = " "))
  expect_equal(make_quote_windows(character(), make_params()), character())
})

test_that("a cached check answers a batch with repeats, blanks and very long texts", {
  p <- make_params(list(min_prose_coherence_score = 0))
  very_long <- paste(rep(good, 80), collapse = " ")
  expect_gt(nchar(very_long, "bytes"), 10000)
  texts <- c(good, good, "", very_long, "!!! ??? ###", very_long)
  expect_identical(is_clean_prose_candidate(texts, p), c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(is_clean_prose_candidate(character(), p), logical())
  expect_equal(dim(prose_fracture_metrics(character(), p)), c(0L, 2L))
})

# The vectorised checks run on all the windows of a text at once. The frozen per-text
# versions (reference-quote-checks.R, run one text at a time) must give the same answer for
# every window.
test_that("the vectorised checks equal the per-text checks on every window", {
  reference <- new.env(parent = environment())
  sys.source("reference-quote-checks.R", envir = reference)

  # Each params object has its own result cache, so the two settings below do not share answers.
  p <- make_params(list(clipped_word_fragments = list("\\bilitary\\b", "\\buestion\\b")))
  p_listed <- make_params(list(
    clipped_word_fragments = list("\\bilitary\\b", "\\buestion\\b"),
    title_author_patterns = c(as.list(defaults$quote$title_author_patterns), list("Smith and Jones")),
    heading_density_terms = list("policy", "report"),
    list_artifact_phrases = list("key findings", "next steps"),
    column_merge_patterns = list("the of the")
  ))

  sentences <- c(
    good,
    "The head of department later confirmed that the timetable would stay the same through the autumn term.",
    "\u2022 First bullet point in the list of items to review.",
    "See Table 3 for the full results of the survey responses from the respondents.",
    "More details are available at www.example.com and http://example.org/page for readers.",
    "The sam- ple was divided into three- part groups for the long- term study of the area.",
    "WKH VWXGHQWV DVNHG PRUH TXHVWLRQV DERXW WKH H[DPSOHV ZDV ZKLFK.",
    "INTRODUCTION: this paper reports the findings. DISCUSSION: background and method follow.",
    "Results were 12 34 56 78 90 for the sample, and the table of 5 groups shows the mean amount.",
    "He said \"this is open and she replied \"no\" and then \"maybe\" after the long (pause.",
    "the for it exist should of to the of and with of the in of for from the and",
    "Water Energy Policy Report Growth Market Trade Labour Capital Industry Output Prices Wages Rents.",
    "A a b c d e f g h i j k l m n o p q r s t u v w x y z of the and to in for with.",
    "The military question was raised by the ilitary staff, and the uestion stayed open.",
    "Copyright of this journal belongs to the publisher. All rights reserved.",
    "Smith and Jones described the key findings and the next steps in the policy report.",
    "By John Smith Q The Great Debate: A Study of the Modern Teaching Profession.",
    "Teachers who attend such sessions often say, quietly, that what changed was not the content but the pace.",
    paste(rep("a long run on sentence with commas, semicolons; and more, and more", 9), collapse = " "),
    "Short note.", "", "   ", "word", "Is it? Yes! No.... Maybe ? [ ] ok", "12345 67890 !!!! ####",
    paste(rep(good, 80), collapse = " ")
  )

  # Word-shuffled texts add fractured prose of every length.
  set.seed(6418)
  pool <- unlist(strsplit(paste(sentences[1:20], collapse = " "), " +"))
  shuffled <- vapply(seq_len(150), function(i) {
    w <- sample(pool, sample(8:90, 1))
    stops <- sample(c(TRUE, FALSE), length(w), replace = TRUE, prob = c(0.05, 0.95))
    paste0(w, ifelse(stops, ".", ""), collapse = " ")
  }, character(1))

  n <- length(sentences)
  windows <- unique(c(sentences, paste(sentences[-n], sentences[-1]), shuffled))

  one_by_one <- function(fn, ..., type = logical(1)) {
    vapply(windows, function(w) fn(w, ...), type, USE.NAMES = FALSE)
  }
  compare <- function(params) {
    expect_identical(is_bad_candidate(windows, params),
                     one_by_one(reference$is_bad_candidate, params))
    expect_identical(has_too_many_citations_or_refs(windows),
                     one_by_one(reference$has_too_many_citations_or_refs))
    expect_identical(has_multi_column_artifact(windows, params),
                     one_by_one(reference$has_multi_column_artifact, params))
    expect_identical(has_low_semantic_flow(windows),
                     one_by_one(reference$has_low_semantic_flow))
    expect_identical(is_layout_contaminated_candidate(windows, params),
                     one_by_one(reference$is_layout_contaminated_candidate, params))
    expect_identical(has_layout_contaminated_candidate_final(windows, params),
                     one_by_one(reference$has_layout_contaminated_candidate_final, params))
    expect_identical(has_catastrophic_prose_fracture(windows, params),
                     one_by_one(reference$has_catastrophic_prose_fracture, params))
    expect_identical(has_final_candidate_quality_problem(windows, params),
                     one_by_one(reference$has_final_candidate_quality_problem, params))
    expect_identical(is_clean_prose_candidate(windows, params),
                     one_by_one(reference$is_clean_prose_candidate, params))
    expect_identical(prose_coherence_score(windows),
                     one_by_one(reference$prose_coherence_score, type = numeric(1)))
    expect_identical(prose_fracture_score(windows, params),
                     one_by_one(reference$prose_fracture_score, params, type = numeric(1)))
  }
  compare(p)
  compare(p_listed)

  # The comparison means something only if the checks flag some windows and pass others.
  for (check in list(
    reference$is_layout_contaminated_candidate, reference$has_final_candidate_quality_problem,
    reference$is_clean_prose_candidate, reference$has_catastrophic_prose_fracture
  )) {
    flagged <- one_by_one(check, p_listed)
    expect_true(any(flagged) && !all(flagged))
  }

  # The window builder and the per-quote gate give the same table as the per-text versions.
  for (max_window in 1:2) {
    pw <- make_params(list(max_sentence_window = max_window))
    expect_identical(make_quote_windows(sentences, pw), reference$make_quote_windows(sentences, pw))
  }
  gate_with <- function(gate_fn, params) {
    gate_fn("cache/text/x.txt", "x", "X", make_quote_windows(sentences, params), params)
  }
  pg <- make_params(list(min_quote_words = 5L))
  gated <- gate_with(gate_quote_candidates, pg)
  expect_gt(nrow(gated), 0)
  expect_identical(gated, gate_with(reference$gate_quote_candidates, pg))
})

test_that("prepare_one_file keeps clean quotes and filters boilerplate", {
  p <- make_params(list(min_quote_words = 10L, boilerplate_phrases = list("All rights reserved")))
  path <- file.path(run_folder, "cache", "text", "L1_Smith_2010.txt")
  writeLines(paste(good, "All rights reserved by the publisher of this particular journal issue today.", filler), path)
  lookup <- build_article_lookup(list(list(file = "L1/Smith_2010.pdf", short_cite = "Smith (2010)", year = 2010)))
  out <- prepare_one_file(path, lookup, p)
  expect_equal(out$quality$article, "Smith (2010)")
  expect_equal(out$quality$source_file, file.path("cache", "text", "L1_Smith_2010.txt"))
  expect_true(out$quality$total_candidates >= 3)
  expect_true(good %in% out$candidates$quote)
  expect_false(any(str_detect(out$candidates$quote, "All rights reserved")))
})

test_that("build_article_lookup keeps one row per file with a cache-form key", {
  lookup <- build_article_lookup(list(list(file = "a b/C d.pdf", short_cite = "C (2001)", year = "2001"), list(file = NULL)))
  expect_equal(lookup$file_key, "a_b_C_d")
  expect_equal(lookup$year, 2001L)
  expect_equal(nrow(build_article_lookup(NULL)), 0)
})

centres_theme <- matrix(c(1, 0, 0, 1, NA, NA), ncol = 2, byrow = TRUE, dimnames = list(c("a.pdf", "b.pdf", "c.pdf"), NULL))
centres_doc <- matrix(c(1, 1, 1, 1, 0, 3), ncol = 2, byrow = TRUE, dimnames = list(c("a.pdf", "b.pdf", "c.pdf"), NULL))
themes <- data.frame(
  file_name = c("a.pdf", "b.pdf", "c.pdf"), cache_file = c("a.txt", "b.txt", "c.txt"),
  main_theme = c("T1", UNASSIGNED_THEME, "T2"), assignment_status = "step_01_assignment"
)

test_that("build_quote_anchors uses the theme centre, else the article's own", {
  a <- build_quote_anchors(themes, list(theme = centres_theme, document = centres_doc), c("x/a.txt", "x/b.txt", "x/c.txt"))
  expect_equal(a$table$scoring_basis, c("theme_centroid", "document_centroid", "document_centroid"))
  expect_equal(unname(a$centres["a.txt", ]), c(1, 0))
  # An article's own centre is rescaled to unit length.
  expect_equal(unname(a$centres["c.txt", ]), c(0, 1))
  expect_error(build_quote_anchors(themes, list(theme = centres_theme, document = centres_doc), "x/zzz.txt"), "rerun step 01")
})

test_that("rank_quote_candidates ranks by similarity and labels each article", {
  anchors <- build_quote_anchors(themes, list(theme = centres_theme, document = centres_doc), c("x/a.txt", "x/b.txt", "x/c.txt"))
  p <- make_params(list(phase1_quotes_per_article = 2L, final_quotes_per_article = 2L,
                        diversity_similarity_threshold = 0.99))
  candidates <- tibble(
    source_file = c("cache/text/a.txt", "cache/text/a.txt", "cache/text/a.txt", "cache/text/b.txt"),
    article_key = c("a", "a", "a", "b"), article = c("A", "A", "A", "B"),
    quote = c("alpha beta gamma", "delta epsilon zeta", "eta theta iota", "kappa lambda mu"),
    word_count = 3L, prose_coherence_score = 90, prose_fracture_score = 5
  )
  quality <- tibble(
    source_file = c("cache/text/a.txt", "cache/text/b.txt", "cache/text/c.txt"),
    article_key = c("a", "b", "c"), article = c("A", "B", "C"),
    total_candidates = c(3L, 1L, 0L), candidates_passing_filters = c(3L, 1L, 0L)
  )
  # Embeddings: a's three quotes lie at 0, 45 and 80 degrees from its theme centre (1, 0).
  angles <- c(0, 45, 80, 0) * pi / 180
  embed <- function(texts) cbind(cos(angles), sin(angles))
  out <- rank_quote_candidates(candidates, quality, anchors, p, embed = embed)
  a_rows <- out$phase1[out$phase1$article == "A", ]
  expect_equal(a_rows$phase1_rank, 1:2)
  expect_equal(a_rows$quote, c("alpha beta gamma", "delta epsilon zeta"))
  expect_equal(unname(a_rows$theme_similarity), cos(c(0, 45) * pi / 180))
  expect_equal(out$quality$document_quality, c("usable_text", "marginal_text_quality", "no_text_candidates"))
  expect_equal(out$quality$quotes_selected, c(2L, 1L, 0L))
  # The same inputs give the same result.
  expect_identical(rank_quote_candidates(candidates, quality, anchors, p, embed = embed), out)
})

test_that("rank_quote_candidates handles an empty candidate table", {
  anchors <- build_quote_anchors(themes, list(theme = centres_theme, document = centres_doc), c("x/a.txt", "x/b.txt", "x/c.txt"))
  quality <- tibble(source_file = "cache/text/a.txt", article_key = "a", article = "A",
                    total_candidates = 4L, candidates_passing_filters = 0L)
  out <- rank_quote_candidates(candidates_df = tibble(), quality_df = quality, anchors, make_params(),
                               embed = function(texts) stop("not called"))
  expect_equal(nrow(out$phase1), 0)
  expect_equal(out$quality$document_quality, "no_quotes_after_filters")
})

test_that("encode_logged gives the matrix of one call, with progress lines for several slices", {
  skip_if_not_installed("sbert")
  # Stand-in: a row depends on the batch it is in, so changed batch boundaries would show.
  fake <- function(text, model = NULL, batch_size = 32L, ...) {
    batch <- (seq_along(text) - 1L) %/% batch_size
    cbind(nchar(text), batch_size, as.integer(table(batch)[as.character(batch)]))[seq_along(text), , drop = FALSE]
  }
  testthat::local_mocked_bindings(encode = fake, .package = "sbert")
  x <- strrep("a", 1:23)
  whole <- fake(x, batch_size = 4L)
  expect_message(out <- encode_logged(x, NULL, 4L, rows_per_log = 6L), "encoded 23 of 23")
  expect_identical(dim(out), dim(whole))
  expect_identical(out[, 1], whole[, 1])
  expect_identical(out[, 3], whole[, 3])
  expect_identical(nrow(encode_logged(character(0), NULL, 4L)), 0L)
})
