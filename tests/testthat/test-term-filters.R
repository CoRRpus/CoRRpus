source_r("term_filters.R")

make_tokens <- function(spec){
  # spec: data.frame(word, file_name, capitalised, sentence_start) in text order
  spec$word <- tolower(spec$word)
  spec
}

test_that("a person's name is dropped but a topical capitalised word is kept", {
  rows <- list()
  add <- function(word, file, n, cap = TRUE){
    for(i in seq_len(n)){
      rows[[length(rows) + 1]] <<- data.frame(word = word, file_name = file, capitalised = cap, sentence_start = FALSE)
      rows[[length(rows) + 1]] <<- data.frame(word = "and", file_name = file, capitalised = FALSE, sentence_start = FALSE)
    }
  }
  # Suzy Smith: capitalised pair in one PDF
  for(i in 1:4){
    rows[[length(rows) + 1]] <- data.frame(word = "Suzy", file_name = "a", capitalised = TRUE, sentence_start = FALSE)
    rows[[length(rows) + 1]] <- data.frame(word = "Smith", file_name = "a", capitalised = TRUE, sentence_start = FALSE)
    rows[[length(rows) + 1]] <- data.frame(word = "walked", file_name = "a", capitalised = FALSE, sentence_start = FALSE)
  }
  # Martian: spread over five PDFs, always alone
  for(f in c("a", "b", "c", "d", "e")) add("Martian", f, 3)
  tok <- make_tokens(do.call(rbind, rows))
  tab <- proper_noun_table(tok)
  expect_true(tab$is_name[tab$word == "suzy"])
  expect_true(tab$is_name[tab$word == "smith"])
  expect_false(tab$is_name[tab$word == "martian"])
})

test_that("a word after a title is a name even when spread over PDFs", {
  rows <- list()
  for(f in c("a", "b", "c", "d")) for(i in 1:3){
    rows[[length(rows) + 1]] <- data.frame(word = "mr", file_name = f, capitalised = TRUE, sentence_start = FALSE)
    rows[[length(rows) + 1]] <- data.frame(word = "Brown", file_name = f, capitalised = TRUE, sentence_start = FALSE)
    rows[[length(rows) + 1]] <- data.frame(word = "left", file_name = f, capitalised = FALSE, sentence_start = FALSE)
  }
  tab <- proper_noun_table(make_tokens(do.call(rbind, rows)))
  expect_true(tab$is_name[tab$word == "brown"])
})

test_that("empty input gives an empty table", {
  expect_equal(nrow(proper_noun_table(data.frame(word = character(0), file_name = character(0),
    capitalised = logical(0), sentence_start = logical(0)))), 0)
})

# proper_noun_table() runs one pass per statistic over all words. The frozen per-word version
# (reference-proper-noun-table.R) must give an identical table, including column types.
test_that("the vectorised proper_noun_table equals the per-word version", {
  reference <- new.env(parent = environment())
  sys.source("reference-proper-noun-table.R", envir = reference)
  same <- function(tok) expect_identical(proper_noun_table(tok), reference$proper_noun_table(tok))

  set.seed(2907)
  vocab <- c(tolower(PROPER_NOUN_TITLES[1:6]), paste0("w", 1:60))
  for(n in c(1, 2, 5, 40, 3000)){
    tok <- data.frame(word = sample(vocab, n, replace = TRUE, prob = c(rep(3, 6), rep(1, 60))),
                      file_name = sample(c("a", "b", "c", "d"), n, replace = TRUE),
                      capitalised = runif(n) < 0.7, sentence_start = runif(n) < 0.15)
    same(tok)
  }

  empty <- data.frame(word = character(0), file_name = character(0),
                      capitalised = logical(0), sentence_start = logical(0))
  same(empty)
  # Every token starts a sentence: no mid-sentence token
  same(data.frame(word = c("a", "b", "a"), file_name = "f", capitalised = TRUE, sentence_start = TRUE))
  # No word reaches the minimum count
  same(data.frame(word = c("a", "b"), file_name = "f", capitalised = TRUE, sentence_start = FALSE))
})

test_that("web addresses and transcriber notes are stripped", {
  x <- c("Listen at https://hbr.org/podcast/2013/04/x.html 1/8 now",
         "see hbr.org/podcast and www.example.com today",
         "text [Transcriber's Note: This etext was produced from Fantastic Adventures.] more",
         "TRANSCRIBER NOTES: Misspelled words corrected",
         "Mars is red. Dr. Smith went home.")
  out <- strip_web_and_transcriber(x)
  expect_false(any(grepl("hbr|http|www|podcast|example|Fantastic", out[1:3])))
  expect_false(grepl("(?i)transcriber", out[4], perl = TRUE))
  expect_equal(out[5], x[5])
  expect_match(out[1], "Listen at")
})


test_that("intake_author_words reads the family name and the byline words", {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(
    first_author = c("Doyle", "Faraday", "Transcript", NA, "de Montaigne"),
    author_evidence = c("Arthur Conan Doyle", "Michael Faraday | LECTURE III.", "ORAL HISTORY TRANSCRIPT",
                        NA, "Michel de Montaigne")), f, row.names = FALSE)
  w <- intake_author_words(f)
  expect_true(all(c("arthur", "conan", "doyle", "michael", "faraday", "montaigne", "michel") %in% w))
  # A heading line is not an author line; words under 3 letters are dropped.
  expect_false(any(c("lecture", "iii", "de") %in% w))
  expect_identical(intake_author_words(file.path(tempdir(), "no_such_file.csv")), character(0))
})

test_that("intake_author_words leaves byline labels out", {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(
    first_author = c("Twain", "Bates", "Hale", "Wells"),
    author_evidence = c("Author: Mark Twain", "Edited by Harry Bates", "by EDWARD EVERETT HALE",
                        "Author: H. G. Wells")), f, row.names = FALSE)
  w <- intake_author_words(f)
  expect_true(all(c("mark", "twain", "harry", "bates", "edward", "everett", "hale", "wells") %in% w))
  expect_false(any(c("author", "edited") %in% w))
})

test_that("add_known_names marks and adds words without touching the others", {
  tab <- data.frame(word = c("holmes", "roman"), n_mid = c(81L, 9L), n_docs = c(2L, 6L), share_cap = 1,
                    top_doc_share = c(.5, .2), title_share = 0, neighbour_share = c(.3, 0),
                    is_name = c(TRUE, FALSE))
  out <- add_known_names(tab, c("roman", "doyle"))
  expect_identical(out$word, c("holmes", "roman", "doyle"))
  expect_identical(out$is_name, c(TRUE, TRUE, TRUE))
  expect_identical(add_known_names(tab, character(0)), tab)
})

test_that("words with accented letters stay whole in the capitalised-word counts", {
  x <- capitalised_pair_table(c("We read Čapek today. Later we read Čapek again, and a café opened."))
  expect_true("čapek" %in% x$words$word)
  expect_true("café" %in% x$words$word)
  expect_false(any(c("apek", "caf") %in% x$words$word))
  expect_equal(x$words$n_cap[x$words$word == "čapek"], 2L)
})
