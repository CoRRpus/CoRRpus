# The saved result of one run on the example data ("The Curiosity Cabinet", inst/extdata/example_output). It checks the
# file's own consistency and the theme names that README.md describes; it does not rerun the pipeline.

example_dir <- function(...) system.file("extdata", ..., package = "CoRRpus")

test_that("the saved example result has five themes with the names the README describes", {
  skip_on_cran()
  docs <- read.csv(example_dir("example_output", "01_document_themes.csv"), stringsAsFactors = FALSE)
  expect_equal(nrow(docs), 25L)
  expect_setequal(docs$pdf, list.files(example_dir(), pattern = "\\.pdf$"))
  expect_false(anyNA(docs$found_theme))
  expect_equal(sort(table(docs$found_theme), decreasing = TRUE),
               table(rep(c("Darkness", "War Whoop", "Moment's Notice", "Candle Flame", "Carbonic Acid"), c(11, 5, 4, 3, 2)))[
                 c("Darkness", "War Whoop", "Moment's Notice", "Candle Flame", "Carbonic Acid")], ignore_attr = TRUE)
  expect_equal(length(unique(docs$cluster)), 5L)
  # Each theme name belongs to one cluster, and the five groups of five are the expected ones
  expect_true(all(tapply(docs$found_theme, docs$cluster, function(x) length(unique(x))) == 1L))
  expect_equal(as.vector(table(docs$expected_group)), rep(5L, 5))
})

test_that("the saved outline names the same themes, and the Faraday lectures share one", {
  skip_on_cran()
  docs <- read.csv(example_dir("example_output", "01_document_themes.csv"), stringsAsFactors = FALSE)
  outline <- read.csv(example_dir("example_output", "01_theme_outline.csv"), stringsAsFactors = FALSE)
  expect_setequal(outline$theme, unique(docs$found_theme))
  expect_equal(length(unique(docs$found_theme[grepl("Faraday", docs$pdf)])), 1L)
  expect_equal(outline$name_confidence[outline$theme == "Darkness"], "low")
})

test_that("the saved example figures and quotes are present and carry no local paths", {
  skip_on_cran()
  for(f in c("06_reading_map.png", "08_macro_cluster_map.png")) expect_true(file.exists(example_dir("example_output", "figures", f)))
  quotes <- read.csv(example_dir("example_output", "07_top_quotes.csv"), stringsAsFactors = FALSE)
  expect_true(all(c("article", "main_theme", "final_rank", "theme_similarity", "quote") %in% names(quotes)))
  expect_setequal(unique(quotes$main_theme), c("Darkness", "War Whoop", "Moment's Notice", "Candle Flame", "Carbonic Acid"))
  files <- list.files(example_dir("example_output"), pattern = "\\.(csv|yaml)$", full.names = TRUE)
  for(f in files) expect_false(any(grepl("/home/|_home_", readLines(f, warn = FALSE))), info = basename(f))
})

test_that("the README reading map matches the saved example figure", {
  skip_if_not(file.exists(test_path("..", "..", "man", "figures", "reading_map.png")),
              "man/figures not available in this test location")
  expect_identical(
    unname(tools::md5sum(test_path("..", "..", "man", "figures", "reading_map.png"))),
    unname(tools::md5sum(example_dir("example_output", "figures", "06_reading_map.png")))
  )
})
