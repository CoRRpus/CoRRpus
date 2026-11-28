source_r("stop_words.R")

shipped_file <- pkg_file("stopwords", "stopwords.txt")

test_that("load_stop_words lower-cases, squishes, drops blanks and duplicates, and adds the extra words", {
  f <- tempfile(fileext = ".txt")
  writeLines(c("The", "  of ", "", "Thousand   Oaks", "the"), f)
  expect_identical(load_stop_words(f), c("the", "of", "thousand oaks"))
  expect_identical(load_stop_words(f, list("Zork", "OF", "")), c("the", "of", "thousand oaks", "zork"))
  expect_identical(load_stop_words(f, NULL), c("the", "of", "thousand oaks"))
})

test_that("load_stop_words stops with a clear message when the file is missing", {
  expect_error(load_stop_words(file.path(tempdir(), "no_such_file.txt")), "Stop-word file not found")
})

test_that("the shipped stopwords/stopwords.txt is clean: lower case, squished, sorted, no duplicates", {
  x <- readLines(shipped_file, encoding = "UTF-8")
  expect_gt(length(x), 700)
  expect_false(anyDuplicated(x) > 0)
  expect_identical(x, stringr::str_squish(stringr::str_to_lower(x)))
  expect_false(any(!nzchar(x)))
  expect_identical(x, sort(x, method = "radix"))
  expect_true(all(c("the", "of", "thousand oaks ca") %in% x))
})
