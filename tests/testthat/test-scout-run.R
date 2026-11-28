suppressPackageStartupMessages({
  library(tidyverse)
  library(tidytext)
})
for (f in c("utils.R", "defaults.R", "term_filters.R", "name_roots.R", "phrase_coverage.R",
            "boilerplate.R", "stop_words.R", "chunk_filter.R", "scout_params.R", "scout_text.R", "scout_naming.R", "scout_labels.R",
            "scout_method_validation.R", "scout_audit.R", "scout_run.R"))
  source_r(f)

cfg <- flatten_step_config(pipeline_defaults(), "01", "pipeline_defaults()")
cfg$stop_words_file <- pkg_file(cfg$stop_words_file)
params <- resolve_scout_params(check_scout_settings(cfg[SCOUT_SETTINGS]), get = function(key) cfg[[key]])

words <- function(n, seed) { set.seed(seed); paste(sample(c(letters, "soil", "water", "bee", "carbon"), n, TRUE), collapse = " ") }
toy_meta <- tibble::tibble(
  file_name = c("a.pdf", "b.pdf"), label = c("a.pdf", "b.pdf"),
  phrase_text = c(paste(rep("soil carbon storage in peat. ", 400), collapse = ""),
                  paste(rep("pollinator habitat and native bee foraging. ", 400), collapse = ""))
)

test_that("build_scout_chunks keeps chunks, counts them per document and is repeatable", {
  a <- build_scout_chunks(toy_meta, params)
  b <- build_scout_chunks(toy_meta, params)
  expect_identical(a, b)
  expect_true(all(c("chunk_text", "document_chunk_count") %in% names(a$chunks_df)))
  expect_equal(a$chunks_df$document_chunk_count, as.integer(table(a$chunks_df$file_name)[a$chunks_df$file_name]))
  expect_true(all(c("drop_reason", "chunk_start") %in% names(a$dropped)))
  expect_false("drop_reason" %in% names(a$chunks_df))
})

toy_chunks <- tibble::tibble(
  file_name = rep(c("a.pdf", "b.pdf", "c.pdf"), each = 4),
  cluster = rep(1:3, each = 4),
  chunk_lean = c(1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 1)
)
toy_outline <- tibble::tibble(cluster = 1:3, theme = c("Soil", "Bees", "Water"))

test_that("build_scout_doc_assignment gives each PDF its own cluster's theme and share", {
  r <- build_scout_doc_assignment(toy_chunks, toy_outline, params)
  s <- r$doc_theme_scores |> arrange(file_name)
  expect_equal(s$main_theme, c("Soil", "Bees", "Water"))
  expect_equal(s$theme_strength_percent, c(75, 75, 75))
  expect_equal(s$score_method, rep("document_cluster", 3))
  expect_equal(r$theme_cluster_df$theme, c("Soil", "Bees", "Water"))
})

test_that("build_scout_run_flags flags a default k and low stability", {
  st <- list(
    summary = tibble::tibble(kind = c("resample", "seed"), mean_ari = c(0.2, 0.9)),
    documents = tibble::tibble(cluster = c(1L, 1L), cohesion = c(0.9, 0.95)))
  themes <- list(cluster_of_doc = c(a = 1L, b = 1L),
                 naming = list(names = tibble::tibble(cluster = 1L, label = "Soil")))
  f <- build_scout_run_flags(st, themes, "selection_failed", 4L, 0L)
  expect_true(all(c("default_k_used", "low_resample_stability") %in% f$flags$flag))
  expect_match(f$lines[1], "resample ARI 0.2")
  ok <- build_scout_run_flags(st, themes, "fixed", 4L, 0L)
  expect_false("default_k_used" %in% ok$flags$flag)
})

test_that("build_scout_draft_codebook uses only this run's themes and the lexicon", {
  outline <- tibble::tibble(theme = c("Soil", "Bees"), subthemes = list(c("Peat", " "), c("Foraging", "Foraging")))
  types <- tibble::tibble(document_type = c(names(params$scout_document_type_lexicon)[1], "Odd Type"), n_documents = 2:1)
  cb <- build_scout_draft_codebook(outline, types, params)
  expect_equal(cb$themes, list(Soil = "Peat", Bees = "Foraging"))
  expect_equal(cb$reading_types[["Odd Type"]], "odd type")
  expect_null(cb$themes_reviewed)
  expect_equal(cb$seed, params$seed)
})

# ------------------------------------------------------------
# Capitalised names and the placeholder fill
# ------------------------------------------------------------

test_that("capitalised_pair_table counts mid-sentence words and adjacent pairs, ignoring sentence starts", {
  txt <- c("Yesterday Andy Clark spoke. Later Andy Clark left. Then Andy Clark wrote about the shuttle orbiter.",
           "The Shuttle Orbiter flew. Then the clark said so.")
  tbl <- capitalised_pair_table(txt)
  w <- as.data.frame(tbl$words); p <- as.data.frame(tbl$pairs)
  expect_equal(w[w$word == "andy", c("n_mid", "n_cap")], data.frame(n_mid = 3L, n_cap = 3L), ignore_attr = TRUE)
  expect_equal(w$n_mid[w$word == "clark"], 4L)
  expect_equal(w$n_cap[w$word == "clark"], 3L)
  expect_false(any(w$word %in% c("yesterday", "later")))
  expect_equal(p[p$pair == "andy clark", c("n_all", "n_cap")], data.frame(n_all = 3L, n_cap = 3L), ignore_attr = TRUE)
  expect_equal(p[p$pair == "shuttle orbiter", c("n_all", "n_cap")], data.frame(n_all = 2L, n_cap = 1L), ignore_attr = TRUE)
  expect_equal(nrow(capitalised_pair_table("one")$pairs), 0)
})

test_that("phrase_capitalised_share is the lowest capitalised share of a phrase's pairs and words", {
  tbl <- list(
    words = data.table::data.table(word = c("andy", "clark", "shuttle", "orbiter", "rare", "name"), n_mid = c(5L, 5L, 4L, 4L, 2L, 2L), n_cap = c(5L, 5L, 3L, 3L, 2L, 2L)),
    pairs = data.table::data.table(pair = c("andy clark", "shuttle orbiter", "rare name"), n_all = c(5L, 4L, 2L), n_cap = c(5L, 3L, 2L)))
  s <- phrase_capitalised_share(c("andy clark", "shuttle orbiter", "rare name", "orbiter flew", "design", "andy clark orbiter"), tbl)
  expect_equal(s, c(1, 0.75, 0, 0, 0, 0))
})

test_that("phrase_pair_capitalised_share uses the word pairs alone and needs NAME_PAIR_CAP_MIN_USES uses", {
  tbl <- list(
    words = data.table::data.table(word = character(0), n_mid = integer(0), n_cap = integer(0)),
    pairs = data.table::data.table(pair = c("notre dame", "solar system", "rare thing", "big old", "old dame"),
                                   n_all = c(2L, 6L, 1L, 4L, 4L), n_cap = c(2L, 0L, 1L, 4L, 1L)))
  s <- phrase_pair_capitalised_share(c("notre dame", "solar system", "rare thing", "lunar", "big old dame", "missing pair"), tbl)
  expect_equal(s, c(1, 0, 0, 0, 0.25, 0))
})

test_that("phrase_pair_capitalised_share gives the same values as the per-term version on random terms", {
  reference <- function(terms, tbl){
    w <- stringr::str_split(terms, " ")
    out <- vapply(w, function(x){
      if(length(x) < 2) return(0)
      i <- match(paste(x[-length(x)], x[-1]), tbl$pairs$pair)
      if(anyNA(i) || any(tbl$pairs$n_all[i] < NAME_PAIR_CAP_MIN_USES)) return(0)
      min(tbl$pairs$n_cap[i] / tbl$pairs$n_all[i])
    }, numeric(1))
    out[lengths(w) < 2] <- 0
    out
  }
  set.seed(8153)
  vocab <- c("Notre", "Dame", "solar", "system", "Andy", "Clark", "rocket", "orbiter", "Space", "travel", "mission", "crew")
  texts <- vapply(1:60, function(i) paste(paste(sample(vocab, 25, replace = TRUE), collapse = " "), "."), character(1))
  tbl <- capitalised_pair_table(texts)
  seen <- tbl$pairs$pair
  random_term <- function(){
    n <- sample(1:5, 1)
    if(runif(1) < 0.5 && n >= 2) paste(tolower(sample(vocab, n, replace = TRUE)), collapse = " ")
    else if(n >= 2) paste(c(strsplit(sample(seen, 1), " ")[[1]], tolower(sample(vocab, n - 2, replace = TRUE))), collapse = " ")
    else tolower(sample(c(vocab, "unseen"), 1))
  }
  terms <- c(vapply(1:600, function(i) random_term(), character(1)), "zebra crossing", "notre dame")
  expect_identical(phrase_pair_capitalised_share(terms, tbl), reference(terms, tbl))
  expect_gt(sum(phrase_pair_capitalised_share(terms, tbl) > 0), 20)
  expect_identical(phrase_pair_capitalised_share(character(0), tbl), numeric(0))
  expect_identical(phrase_pair_capitalised_share(terms, capitalised_pair_table("")), reference(terms, capitalised_pair_table("")))
})

test_that("fallback_phrase_name keeps names out and falls through from step 1 to step 2", {
  p <- function(sim_phrase) data.table::data.table(
    list = c("phrase", "phrase", "word"), term = c("notre dame", "solar system", "rocket"),
    sim = c(sim_phrase, sim_phrase, 0.5), contrast = c(0.9, 0.5, 0.2), own = c(0.9, 0.5, 0.2), cover = c(0.9, 0.5, 0.2),
    end_factor = 1, name_factor = 1, verb_factor = 1)
  wide <- list(
    terms = c("notre dame", "solar system", "space travel", "lunar"), k = c(2L, 2L, 2L, 1L),
    sim_all = cbind(c(0.9, 0.5, 0.6, 0.9), c(0.1, 0.1, 0.1, 0.1)), docs_in = table(c(1, 1, 1, 2, 2, 2)),
    occurs = data.table::data.table(cluster = 1L, term = c("notre dame", "solar system", "space travel", "lunar"), docs = c(2L, 2L, 1L, 3L)),
    pen = c(1, 1, 1, 1), pair_cap = c(1, 0, 0, 0), function_phrase = rep(FALSE, 4))
  step1 <- fallback_phrase_name(p(0.45), wide, 1L, params)
  expect_equal(step1, list(term = "solar system", source = "phrase"))
  thin <- p(0.45); thin[term == "solar system", cover := 0.2]
  expect_equal(fallback_phrase_name(thin, wide, 1L, params), list(term = "solar system", source = "thin_phrase"))
  step2 <- fallback_phrase_name(p(0.1), wide, 1L, params)
  expect_equal(step2, list(term = "solar system", source = "similarity"))
  wide$occurs <- wide$occurs[term == "notre dame"]
  expect_null(fallback_phrase_name(p(0.1), wide, 1L, params))
})

test_that("fallback step 2 lets an article plus one word name a theme by that word, only if it clearly beats the best phrase", {
  p <- data.table::data.table(list = "word", term = "rocket", sim = 0.5, contrast = 0.2, own = 0.2, cover = 0.2,
                              end_factor = 1, name_factor = 1, verb_factor = 1)
  terms <- c("few moments", "the darkness", "darkness", "the of")
  wide <- function(sim_darkness, docs_moments, sim_moments = 0.05){
    list(terms = terms, k = c(2L, 2L, 1L, 2L),
         sim_all = cbind(c(sim_moments, sim_darkness, 0.3, 0.9), rep(0.1, 4)), docs_in = table(rep(1, 10)),
         occurs = data.table::data.table(cluster = 1L, term = terms[1:2], docs = c(docs_moments, 5L)),
         pen = rep(1, 4), pair_cap = rep(0, 4), function_phrase = c(FALSE, TRUE, FALSE, TRUE))
  }
  expect_equal(fallback_phrase_name(p, wide(0.4, 3L), 1L, params), list(term = "darkness", source = "similarity"))
  # "few moments" scores 0.2 x sqrt(0.7) = 0.167; "the darkness" 0.25 x sqrt(0.5) = 0.177, under five times that
  expect_equal(fallback_phrase_name(p, wide(0.25, 7L, 0.2), 1L, params), list(term = "few moments", source = "similarity"))
  w <- wide(0.4, 3L); w$occurs <- w$occurs[term == "the darkness"]
  expect_equal(fallback_phrase_name(p, w, 1L, params), list(term = "darkness", source = "similarity"))
  w$sim_all[2, ] <- c(0.05, 0.5)
  expect_null(fallback_phrase_name(p, w, 1L, params))
})

test_that("fill_placeholder_subthemes replaces only a lone placeholder, skipping names that repeat the theme", {
  ph <- "Researcher Review Needed"
  outline <- tibble::tibble(cluster = 1:4, theme = c("Lunar Landing", "Soil Carbon", "Peat Storage", "Bee Foraging"),
                            subthemes = list(ph, c("Peat", "Moss", "Bog", ph), ph, c("Pollen", ph)))
  scorer <- data.frame(cluster = c(1, 1, 1, 2, 4), stringsAsFactors = FALSE,
                       subtheme = c("Lunar Samples", "Apollo Spacecraft", "Backup Crew", "Unused Extra", "Nectar Sources"))
  out <- fill_placeholder_subthemes(outline, scorer, params)
  expect_false("Lunar Samples" %in% out$subthemes[[1]])
  expect_equal(out$subthemes[[1]], c("Apollo Spacecraft", "Backup Crew"))
  expect_equal(out$subthemes[[2]], c("Peat", "Moss", "Bog"))
  expect_equal(out$subthemes[[3]], ph)
  expect_equal(out$subthemes[[4]], c("Pollen", "Nectar Sources"))
})
