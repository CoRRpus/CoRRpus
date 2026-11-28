suppressPackageStartupMessages({
  library(tidyverse)
})
source_r("utils.R")
source_r("defaults.R")
source_r("stop_words.R")
source_r("scout_params.R")
source_r("supplied_themes.R")

run_folder <- tempfile("scout_run_")
dir.create(run_folder)
Sys.setenv(QRP_RUN_DIR = run_folder)

# Shipped defaults as the flat config a run would load.
cfg <- flatten_step_config(pipeline_defaults(), "01", "pipeline_defaults()")
cfg$stop_words_file <- pkg_file(cfg$stop_words_file)
get_test <- function(key) cfg[[key]]
make_settings <- function(...) {
  s <- cfg[SCOUT_SETTINGS]
  new <- list(...)
  s[names(new)] <- new
  s
}
make_params <- function(...) resolve_scout_params(check_scout_settings(make_settings(...)), get = get_test)

test_that("SCOUT_SETTINGS lists each key once and every key is in the shipped defaults", {
  expect_false(anyDuplicated(SCOUT_SETTINGS) > 0)
  expect_setequal(setdiff(SCOUT_SETTINGS, names(cfg)), character(0))
  # The supplied-theme keys are read only in supplied mode.
  expect_false(any(grepl("^scout_supplied_", SCOUT_SETTINGS)))
})

test_that("check_scout_settings stops on a missing key or a value that is not allowed", {
  s <- make_settings()
  expect_equal(check_scout_settings(s)$themes, s$themes)
  expect_error(check_scout_settings(s[names(s) != "seed"]), "seed")
  expect_error(check_scout_settings(make_settings(on_pdf_text_error = "x")), "on_pdf_text_error")
  expect_error(check_scout_settings(make_settings(scout_num_themes = 1)), "scout_num_themes")
  expect_error(check_scout_settings(make_settings(scout_num_themes = "many")), "scout_num_themes")
  expect_error(check_scout_settings(make_settings(scout_num_themes_ari_floor = 1.5)), "ari_floor")
  expect_error(check_scout_settings(make_settings(scout_num_themes_min_coherence = "high")), "min_coherence")
  expect_no_error(check_scout_settings(make_settings(scout_num_themes = "auto", scout_num_themes_min_coherence = FALSE)))
})

test_that("resolve_scout_params returns the derived values the step reads", {
  p <- make_params(scout_num_themes = "auto", scout_num_themes_min_coherence = FALSE,
                   scout_phrase_semantic_coverage = "yes", segment_body = "yes")
  expect_true(p$scout_num_themes_auto)
  expect_false(p$scout_num_themes_coherence_on)
  expect_false(p$scout_phrase_semantic_coverage)
  expect_false(p$segment_body)
  expect_equal(p$scout_theme_mode, "discovery")
  expect_null(p$supplied_themes)
  p2 <- make_params(scout_num_themes = 6, scout_num_themes_min_coherence = 0.2)
  expect_false(p2$scout_num_themes_auto)
  expect_true(p2$scout_num_themes_coherence_on)
})

test_that("a non-empty themes setting switches step 01 to supplied mode", {
  five <- setNames(lapply(1:5, function(i) list(description = paste("d", i), keywords = list("k"))),
                   paste("Theme", LETTERS[1:5]))
  p <- make_params(themes = five)
  expect_equal(p$scout_theme_mode, "supplied")
  expect_equal(names(p$supplied_themes), names(five))
  expect_equal(p$supplied_gates$min_similarity, cfg$scout_supplied_min_similarity)
  expect_equal(length(make_params(themes = five[1:2])$supplied_themes), 2L)
  expect_error(make_params(themes = five[1]), "2 to 8")
  nine <- setNames(rep(five[1], 9), paste("T", 1:9))
  expect_error(make_params(themes = nine), "2 to 8")
})

test_that("list-valued pattern settings are flattened and lower-cased where the step expects it", {
  p <- make_params(extra_stop_words = list("Alpha", "BETA"),
                   scout_artifact_stoplist = list("  Foo   Bar ", "Baz"))
  expect_true(all(c("alpha", "beta") %in% p$scout_stop_words))
  expect_equal(p$scout_artifact_stoplist, c("foo bar", "baz"))
  expect_type(p$scout_protected_domain_phrases, "character")
})

test_that("resolving twice gives the same params and every field is named in lower case", {
  expect_identical(make_params(), make_params())
  p <- make_params()
  expect_identical(names(p), tolower(names(p)))
  expect_false(anyDuplicated(names(p)) > 0)
})

test_that("the fixed conventions keep their values", {
  expect_equal(SCOUT_MIN_SUBTHEMES_AFTER_REPAIR, 3)
  expect_equal(c(NAME_PHRASE_MARGIN, NAME_ELIGIBLE_FLOOR, NAME_SUBSUME_KEEP, NAME_MMR_LAMBDA), c(0.75, 0.25, 0.9, 0.7))
  expect_equal(sum(unlist(SCOUT_ARTIFACT_WEIGHTS) > 0), length(SCOUT_ARTIFACT_WEIGHTS))
})

test_that("every params field the step 01 code reads is returned by resolve_scout_params", {
  skip_if(is.null(source_tree_root()), "needs the project source tree")
  files <- list.files(file.path("..", "..", "R"), pattern = "^scout_.*[.]R$", full.names = TRUE)
  used <- unique(unlist(lapply(files, function(f)
    sub("^params[$]", "", regmatches(readLines(f), gregexpr("params[$][a-z_0-9]+", readLines(f))) |> unlist()))))
  # Set by the caller, not resolved from the settings (see scout_subtheme_key_cache(), scout_term_evidence_cache(), scout_naming_text_cache(), and intake_author_words(), set from the intake audit).
  set_by_caller <- c("subtheme_key_cache", "term_evidence_cache", "naming_text_cache", "intake_author_words")
  expect_setequal(setdiff(used, c(names(make_params()), set_by_caller)), character(0))
})

test_that("publisher_phrases reaches params unchanged", {
  p <- make_params(publisher_phrases = list("astounding stories of super-science"))
  expect_equal(p$publisher_phrases, list("astounding stories of super-science"))
})
