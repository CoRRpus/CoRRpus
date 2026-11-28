suppressPackageStartupMessages(library(tidyverse))
source_r("utils.R")
source_r("file_metadata.R")
source_r("reading_map.R")

settings <- list(
  pdf_root_dir = "rawdata", ocr_fallback_threshold = 3000L,
  on_pdf_text_error = "ocr", on_missing_year = "nd", on_short_year_span = "stop",
  bubble_size_min = 5, bubble_size_max = 20, alpha = 0.7, label_font_size = 4,
  max_labels = 100L, seed = 1L, figure_width = 16, figure_height = 9
)
themes <- list(A = "a", B = "b")
reading_types <- list(Empirical = c("survey", "sample"), Theory = c("framework", "theory"))

quiet <- function(expr){
  res <- NULL
  utils::capture.output(res <- expr)
  res
}

texts <- tibble(
  file_name = c("Smith_2010.pdf", "Jones and Lee_2014.pdf", "L1R2_x.pdf", "Undated work.pdf"),
  text = c("Survey sample survey", "theory framework theory", "nothing relevant", "survey theory")
)
files <- list(list(file = "L1R2_x.pdf", short_cite = "Brown (2012)"))
doc_themes <- data.frame(
  file_name = texts$file_name, theme = c("A", "B", "A", "Zed"),
  relevance = c(0.9, 0.5, 0.7, 0.8)
)

build <- function(...){
  args <- list(texts = texts, doc_themes = doc_themes, themes = themes, reading_types = reading_types,
               files = files, settings = settings, supplied = FALSE, undated = FALSE)
  args[names(list(...))] <- list(...)
  do.call(build_reading_map, args)
}

test_that("check_reading_map_settings stops on a missing key or a bad fallback", {
  expect_equal(check_reading_map_settings(settings)$on_missing_year, "nd")
  expect_error(check_reading_map_settings(settings[-1]), "pdf_root_dir")
  bad <- settings
  bad$on_pdf_text_error <- "ignore"
  expect_error(check_reading_map_settings(bad), "on_pdf_text_error")
})

test_that("build_reading_map picks types, labels and years", {
  expect_warning(map <- quiet(build()), "not in the configured themes")
  expect_equal(map$reading_type, c("Empirical", "Theory", "Empirical", "Empirical"))
  expect_equal(map$label, c("Smith (2010)", "Jones and Lee (2014)", "Brown (2012)", "Undated work (n.d.)"))
  expect_equal(map$metadata_source, c("filename_inference", "filename_inference", "yaml_short_cite", "filename_inference"))
  expect_equal(map$year_label, c("2010", "2014", "2012", "n.d."))
  # An undated reading sits one year before the oldest dated one.
  expect_equal(map$plot_year, c(2010, 2014, 2012, 2009))
})

test_that("a theme that is not configured becomes Unassigned with zero relevance", {
  expect_warning(map <- quiet(build()), "shown as Unassigned")
  expect_equal(as.character(map$theme), c("A", "B", "A", UNASSIGNED_THEME))
  expect_equal(map$relevance[4], 0)
  expect_equal(map$assignment_status[c(1, 4)], c("step_01_assignment", "theme_not_in_config"))
  # Themes are ordered by mean relevance, highest at the end (top of the plot).
  expect_equal(levels(map$theme), rev(c("A", "B", UNASSIGNED_THEME)))
})

test_that("supplied mode keeps the supplied themes and statuses", {
  dt <- doc_themes
  dt$assignment_status <- c("strong_match", "strong_match", "strong_match", "weak")
  map <- quiet(build(doc_themes = dt, supplied = TRUE))
  expect_equal(as.character(map$theme)[4], "Zed")
  expect_equal(map$assignment_status, dt$assignment_status)
})

test_that("bubble sizes span the configured range", {
  map <- suppressWarnings(quiet(build()))
  expect_equal(range(map$relevance_scaled), c(5, 20))
})

test_that("readings sharing a year and theme are spread, a lone one is not", {
  tx <- tibble(file_name = c("A_2010.pdf", "B_2010.pdf", "C_2013.pdf"), text = "survey")
  dt <- data.frame(file_name = tx$file_name, theme = "A", relevance = c(1, 2, 3))
  map <- quiet(build(texts = tx, doc_themes = dt, files = list()))
  expect_equal(map$plot_year_jitter, c(2010 - SAME_YEAR_SPREAD, 2010 + SAME_YEAR_SPREAD, 2013))
})

test_that("an undated corpus is ordered alphabetically by label", {
  tx <- tibble(file_name = c("Gamma.pdf", "Alpha.pdf", "Beta.pdf"), text = "survey")
  dt <- data.frame(file_name = tx$file_name, theme = "A", relevance = 1)
  map <- quiet(build(texts = tx, doc_themes = dt, files = list(), undated = TRUE))
  expect_equal(map$plot_year, c(3, 1, 2))
})

test_that("a label that is only a file code stops the run", {
  expect_error(
    suppressWarnings(quiet(build(files = list(list(file = "L1R2_x.pdf", short_cite = "L1R2"))))),
    "Label audit failed")
})

test_that("no reading types stops at the reading type audit", {
  expect_error(suppressWarnings(quiet(build(reading_types = list()))), "unknown reading type")
})

test_that("a short year span follows on_short_year_span", {
  tx <- texts[1:2, ]
  tx$file_name <- c("Smith_2010.pdf", "Jones_2011.pdf")
  dt <- doc_themes[1:2, ]
  dt$file_name <- tx$file_name
  expect_error(quiet(build(texts = tx, doc_themes = dt, files = list())), "year span")
})

test_that("build_reading_map gives the same table twice", {
  first <- suppressWarnings(quiet(build()))
  second <- suppressWarnings(quiet(build()))
  expect_identical(first, second)
})

test_that("plot_reading_map returns a ggplot that builds", {
  map <- suppressWarnings(quiet(build()))
  p <- plot_reading_map(map, reading_types, settings, undated = FALSE)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_equal(p$labels$title, "CoRRpus Temporal Mapping of Main Themes")
  expect_equal(p$labels$subtitle, "CoRRpus Reading Map")
  settings$plot_subtitle <- "Custom"
  expect_equal(plot_reading_map(map, reading_types, settings, FALSE)$labels$subtitle, "Custom")
})
