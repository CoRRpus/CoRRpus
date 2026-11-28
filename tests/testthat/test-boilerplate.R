source_r("utils.R")
source_r("boilerplate.R")

set.seed(5387)
bp_vocab <- unique(replicate(900, paste(sample(letters, 7, replace = TRUE), collapse = "")))

# Prose-like filler of random pseudo-words: no 5-word sequence repeats across documents.
bp_words <- function(n) paste(sample(bp_vocab, n, replace = TRUE), collapse = " ")

bp_cover <- function(i){
  sprintf("CoRRpus / HUMANITIES 10 H10-%02d %s Translated by %s Fall %d reading list Contents 1 Contents",
          i, bp_words(3), bp_words(2), sample(2026:2029, 1))
}

# n documents; the first `with_cover` open with a cover that has a different title in each.
bp_docs <- function(n, with_cover = 0L, words = 900L, head = NULL, tail = NULL){
  docs <- vapply(seq_len(n), function(i){
    paste(c(if(i <= with_cover) bp_cover(i), if(!is.null(head)) head(i), bp_words(words),
            if(!is.null(tail)) tail(i)), collapse = " ")
  }, "")
  stats::setNames(docs, paste0("doc", seq_len(n)))
}

test_that("bp_scan flags a cover in 6 of 20 documents and ignores one in 4 of 20", {
  expect_gt(length(bp_scan(bp_docs(20, with_cover = 6))), 0L)
  expect_length(bp_scan(bp_docs(20, with_cover = 4)), 0L)
})

test_that("bp_scan flags nothing in 30 documents of distinct text", {
  expect_length(bp_scan(bp_docs(30)), 0L)
})

test_that("bp_scan flags nothing below 5 documents even when all carry the cover", {
  expect_length(bp_scan(bp_docs(4, with_cover = 4)), 0L)
  expect_gt(length(bp_scan(bp_docs(5, with_cover = 5))), 0L)
})

test_that("digits are normalised, so numbered and dated covers match as one sequence", {
  flags <- bp_scan(bp_docs(10, with_cover = 10))
  expect_true("corrpus / humanities 0 h0-0" %in% flags)
  expect_true("fall 0 reading list contents" %in% flags)
})

test_that("bp_apply removes a cover whose title differs and leaves the body alone", {
  docs <- bp_docs(10, with_cover = 10)
  r <- bp_apply(docs[[3]], bp_scan(docs))
  expect_false(grepl("CoRRpus|Contents|Translated", r$body))
  expect_equal(nrow(r$spans), 1L)
  expect_equal(r$spans$where, "head")
  expect_equal(r$spans$docs_with_sequence, 10L)
  body_words <- strsplit(r$body, " ")[[1]]
  expect_length(body_words, 900L)
  expect_equal(r$chars_removed, nchar(docs[[3]]) - nchar(r$body))
})

test_that("bp_apply keeps a leading heading but removes the repeated line after it", {
  head <- function(i) "3 Contents Select a chapter title to navigate to its PDF section."
  docs <- bp_docs(12, head = head)
  r <- bp_apply(docs[[1]], bp_scan(docs))
  expect_true(startsWith(r$body, "3 Contents "))
  expect_false(grepl("Select a chapter", r$body))
})

test_that("bp_apply only touches the two ends: the same sequence in the middle stays", {
  flags <- structure("pp qq rr ss tt", doc_freq = c("pp qq rr ss tt" = 9L))
  x <- paste("pp qq rr ss tt", bp_words(1500), "pp qq rr ss tt", bp_words(1500), "pp qq rr ss tt")
  r <- bp_apply(x, flags)
  expect_equal(lengths(regmatches(r$body, gregexpr("pp qq rr ss tt", r$body, fixed = TRUE))), 1L)
  expect_equal(nrow(r$spans), 2L)
  expect_setequal(r$spans$where, c("head", "tail"))
})

test_that("bp_apply returns the body untouched when nothing is flagged or matches", {
  x <- bp_words(300)
  expect_identical(bp_apply(x, character(0))$body, x)
  expect_identical(bp_apply(x, "no such five word run")$body, x)
  expect_equal(bp_apply(x, "no such five word run")$chars_removed, 0L)
  expect_identical(bp_apply("", "a b c d e")$body, "")
})

test_that("segment_body_text falls back to the whole text when every token is flagged", {
  x <- "aa bb cc dd ee ff"
  flags <- c("aa bb cc dd ee", "bb cc dd ee ff")
  r <- segment_body_text(x, boilerplate = flags)
  expect_equal(r$body, x)
  expect_equal(r$end_detector, "none (empty body)")
  expect_equal(r$boilerplate_chars, 0L)
})

test_that("bp_scan is the same on shuffled documents and on a second call", {
  docs <- bp_docs(20, with_cover = 8)
  a <- bp_scan(docs)
  b <- bp_scan(rev(docs))
  expect_identical(as.vector(a), as.vector(b))
  expect_identical(attr(a, "doc_freq"), attr(b, "doc_freq"))
  expect_identical(a, bp_scan(docs))
  r1 <- bp_apply(docs[[2]], a)
  expect_identical(r1, bp_apply(docs[[2]], a))
  expect_identical(bp_apply(r1$body, a)$body, r1$body)
})

test_that("segment_body_text without a flag set is the output it had before the detector", {
  filler <- function(n) paste(rep("The committee debated organizational change and leadership.", n), collapse = " ")
  x <- paste("Journal of Things. Title. Abstract", filler(8), "References Smith, A. (2001). Book. Jones, B. (1999). Paper.")
  ph <- list("committee debated")
  base <- segment_body_text(x, phrases = ph)
  expect_identical(segment_body_text(x, phrases = ph, boilerplate = NULL), base)
  expect_identical(segment_body_text(x, phrases = ph, boilerplate = character(0)), base)
  expect_equal(base$boilerplate_chars, 0L)
  expect_null(base$boilerplate_spans)
  pre <- .seg_pre_body(x, ph)
  expect_equal(pre$phrase_chars, base$phrase_chars)
})

test_that("a page number in front of a flagged footer is removed by the page-number strip", {
  tail <- function(i) sprintf("%d Reserve copy for classroom use only", 40 + i)
  docs <- bp_docs(8, tail = tail)
  flags <- bp_scan(docs)
  expect_gt(length(flags), 0L)
  r <- segment_body_text(docs[[3]], boilerplate = flags)
  expect_false(grepl("Reserve copy|classroom", r$body))
  expect_false(grepl("\\d$", r$body))
  expect_true(r$boilerplate_chars > 0L)
})

test_that("phrase_edge_stats gives 1 for a phrase at the start of every document and 0 for the middle", {
  docs <- vapply(1:5, function(i) bp_norm_letters(paste("reading list contents", bp_words(800), "red apple pie", bp_words(800))), "")
  st <- phrase_edge_stats(c("reading list contents", "red apple pie"), docs)
  expect_equal(st$occurrences, c(5L, 5L))
  expect_equal(st$docs, c(5L, 5L))
  expect_equal(st$edge_share, c(1, 0))
  mixed <- vapply(1:5, function(i) bp_norm_letters(paste("blue moon rise", bp_words(800), "blue moon rise", bp_words(800))), "")
  expect_equal(phrase_edge_stats("blue moon rise", mixed)$edge_share, 0.5)
})

test_that("phrase_edge_stats matches whole words only and gives NA when the phrase never occurs", {
  docs <- bp_norm_letters(c(paste("mylist contentsx", bp_words(200)), paste(bp_words(200), "list contents")))
  st <- phrase_edge_stats(c("list contents", "no such phrase", ""), docs)
  expect_equal(st$occurrences, c(1L, 0L, 0L))
  expect_true(all(is.na(st$edge_share[2:3])))
  expect_equal(st$edge_share[1], 1)
})

test_that("phrase_is_edge_boilerplate needs both a high edge share and 3 documents", {
  st <- data.frame(edge_share = c(1, 1, 0.25, NA, 0.5), docs = c(2L, 3L, 10L, 5L, 3L))
  expect_equal(phrase_is_edge_boilerplate(st), c(FALSE, TRUE, FALSE, FALSE, TRUE))
})

test_that("alert details are empty for no cuts and name the common sequence otherwise", {
  expect_identical(bp_alert_details(NULL, 10, 1000), character(0))
  expect_identical(bp_alert_details(bp_empty_spans(), 10, 1000), character(0))
  expect_identical(edge_alert_details(NULL), character(0))
  spans <- data.frame(file_name = c("a", "b", "b"), n_words = c(10L, 10L, 5L), n_chars = c(60L, 60L, 30L),
                      text = c("Fall 2026 cover", "Fall 2027 cover", "other line"))
  d <- bp_alert_details(spans, n_docs = 4, total_chars = 6000)
  expect_match(d[1], "25 words .* from 2 of 4 documents, 2.50%")
  expect_match(d[2], "Fall 0 cover\" \\(2 cuts\\)")
  rej <- data.frame(cluster = 2L, phrase = "reading list contents", docs = 20L, edge_share = 1)
  e <- edge_alert_details(rej)
  expect_match(e[1], "reading list contents.*theme 2.*20 documents.*100%")
})

test_that("the flag file round-trips and a missing file gives NULL", {
  flags <- bp_scan(bp_docs(10, with_cover = 10))
  path <- file.path(tempfile("bp"), "cache", "boilerplate", "flags.txt")
  bp_write_flags(flags, path)
  back <- bp_read_flags(path)
  expect_identical(as.vector(back), as.vector(flags))
  expect_equal(attr(back, "doc_freq"), attr(flags, "doc_freq"))
  expect_null(bp_read_flags(file.path(tempdir(), "no_such_flags.txt")))
})

# ------------------------------------------------------------
# The guard hook in the naming scorer
# ------------------------------------------------------------

guard_env <- function(){
  env <- new.env(parent = globalenv())
  # scout_params.R holds the step 01 constants the scorer reads, so the values cannot drift.
  for(f in c("utils.R", "term_filters.R", "name_roots.R", "phrase_coverage.R", "boilerplate.R", "scout_params.R", "scout_text.R", "scout_naming.R"))
    sys_source_r(f, env)
  # A fixed stand-in for the sentence embedder: the same text always gives the same vector.
  env$scout_encode_texts <- function(texts, ...) t(vapply(texts, function(s){
    v <- c(sum(utf8ToInt(s)) %% 7, nchar(s) %% 5, 1); v / sqrt(sum(v^2))
  }, numeric(3)))
  env
}

test_that("a cover phrase is rejected by the naming scorer's guard and recorded", {
  skip_if_not_installed("dplyr")
  suppressPackageStartupMessages({ library(dplyr); library(stringr); library(data.table) })
  env <- guard_env()
  set.seed(5387)
  n <- 12L
  cluster <- rep(1:2, each = 6)
  real <- c("glacial debris mitigation", "turbine wake modelling")[cluster]
  texts <- vapply(seq_len(n), function(i)
    paste("reading list contents", bp_words(150), real[i], bp_words(150)), "")
  chunks <- tibble::tibble(file_name = paste0("doc", seq_len(n)), chunk_text = texts, cluster = cluster)
  emb <- matrix(stats::rnorm(n * 3), n, 3)
  centers <- rbind(c(1, 0.2, 0.2), c(0.2, 1, 0.2))
  params <- list(scout_stop_words = c("the", "of", "and"), scout_filler_words = character(0), scout_bad_candidate_patterns = list(),
                 scout_phrase_semantic_top_chunks = 1L, scout_stem_rules = list(), scout_subthemes_per_theme = 3L)
  name <- function(doc_texts)
    env$name_themes(chunks, emb, centers, character(0), doc_texts, model = NULL, params = params)

  without <- name(NULL)
  expect_true("reading list contents" %in% without$candidates$term)
  expect_null(without$edge_audit)

  with <- name(bp_norm_letters(texts))
  expect_false(any(grepl("reading list|list contents", with$candidates$term)))
  expect_false(any(grepl("Reading List", c(with$names$label, with$subthemes$subtheme))))
  expect_true("reading list contents" %in% with$edge_audit$phrase)
  expect_true(all(with$edge_audit$edge_share >= 0.5))
  expect_true(all(with$edge_audit$docs == 12L))
  expect_true(all(with$names$source %in% c("phrase", "thin_phrase", "similarity", "words")))
})

# ------------------------------------------------------------
# analysis_body() and the saved flag file
# ------------------------------------------------------------

body_env <- function(detect = TRUE, run = tempfile("run")){
  env <- new.env(parent = globalenv())
  for(f in c("utils.R", "boilerplate.R")) sys_source_r(f, env)
  cfg <- list(segment_body = TRUE, detect_boilerplate = detect, publisher_phrases = list())
  env$get_cfg <- function(name) cfg[[name]]
  env$run_path <- function(...) file.path(run, ...)
  env$alerts <- character(0)
  env$alert_add <- function(step, kind, title, details = character()){
    env$alerts <- c(env$alerts, paste(step, title))
    invisible(TRUE)
  }
  env$.bp_cache <- new.env()
  env$run <- run
  env
}

test_that("analysis_body cuts what the saved flag file lists and notes the cut", {
  set.seed(5387)
  docs <- bp_docs(10, with_cover = 10)
  env <- body_env()
  flags <- bp_scan(docs)
  bp_write_flags(flags, env$boilerplate_flags_path())
  res <- env$analysis_body("a/doc1.pdf", docs[[1]])
  expect_gt(res$boilerplate_chars, 0L)
  expect_false(grepl("reading list", res$body, ignore.case = TRUE))
  expect_equal(nrow(res$boilerplate_spans), 1L)
  expect_equal(env$alerts, character(0))
  expect_true(file.exists(file.path(env$run, "cache", "text_body", "a_doc1.txt")))
})

test_that("analysis_body without a flag file cuts as before and raises an alert; setting false skips both", {
  set.seed(5387)
  docs <- bp_docs(10, with_cover = 10)
  env <- body_env()
  res <- env$analysis_body("a/doc1.pdf", docs[[1]], step = "08")
  expect_equal(res$boilerplate_chars, 0L)
  expect_identical(res$body, env$segment_body_text(docs[[1]])$body)
  expect_equal(env$alerts, "08 Boilerplate detector inactive")

  off <- body_env(detect = FALSE)
  bp_write_flags(bp_scan(docs), off$boilerplate_flags_path())
  res_off <- off$analysis_body("a/doc1.pdf", docs[[1]])
  expect_equal(res_off$boilerplate_chars, 0L)
  expect_equal(off$alerts, character(0))
})

test_that("an empty flag file is read as no flags, not as a missing file", {
  env <- body_env()
  bp_write_flags(bp_scan(bp_docs(3, with_cover = 3)), env$boilerplate_flags_path())
  expect_length(env$boilerplate_flags(), 0L)
  expect_false(is.null(env$boilerplate_flags()))
  res <- env$analysis_body("a/doc1.pdf", "some plain text without a cover")
  expect_equal(env$alerts, character(0))
  expect_equal(res$boilerplate_chars, 0L)
})
