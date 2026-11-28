filler <- function(n) paste(rep("The committee debated organizational change and leadership.", n), collapse = " ")

test_that("Gutenberg markers cut the header and the licence", {
  x <- paste("Title page. *** START OF THE PROJECT GUTENBERG EBOOK WAR ***", filler(5),
             "*** END OF THE PROJECT GUTENBERG EBOOK WAR *** Licence text.")
  r <- segment_body_text(x)
  expect_equal(r$start_detector, "gutenberg_marker")
  expect_equal(r$end_detector, "gutenberg_marker")
  expect_false(grepl("Licence|Title page", r$body))
  expect_match(r$body, "committee")
})

test_that("a text without markers is kept whole", {
  x <- filler(10)
  r <- segment_body_text(x)
  expect_equal(r$start_detector, "none")
  expect_equal(r$end_detector, "none")
  expect_equal(r$body, x)
  expect_equal(r$body_start, 1L)
  expect_equal(r$body_end, nchar(x))
})

test_that("an introduction heading ends the front matter and a reference list ends the body", {
  x <- paste("Journal of Things. Title. Abstract", filler(8), "References Smith, A. (2001). Book. Jones, B. (1999). Paper.")
  r <- segment_body_text(x)
  expect_equal(r$start_detector, "front_heading")
  expect_equal(r$end_detector, "ref_heading")
  expect_false(grepl("Smith, A.", r$body, fixed = TRUE))
  expect_false(grepl("Journal of Things", r$body, fixed = TRUE))
})

test_that("a reference heading without years is not a cut", {
  x <- paste(filler(8), "Notes on method are given below.", filler(3))
  expect_equal(segment_body_text(x)$end_detector, "none")
})

test_that("a footnote run in the last quarter is cut", {
  notes <- paste0(1:8, " See Smith, A., 2001, pp. 4-5. ", collapse = "")
  x <- paste("Introduction", filler(40), notes)
  r <- segment_body_text(x)
  expect_equal(r$end_detector, "footnote_tail")
  expect_false(grepl("pp. 4-5", r$body, fixed = TRUE))
})

test_that("publisher phrases are removed everywhere", {
  ph <- list("Running Header \\d+")
  x <- paste(filler(3), "Running Header 12", filler(3), "Running Header 13")
  r <- segment_body_text(x, phrases = ph)
  expect_equal(r$phrase_chars, nchar("Running Header 12") + nchar("Running Header 13") + 2L)
  expect_false(grepl("Running Header", r$body))
})

# Words with no repeated 5-gram, so only the planted structure repeats.
uniq_words <- function(n, from = 1L) paste0("w", from:(from + n - 1L), collapse = " ")

test_that("a header that repeats once per page is removed, page number and date included", {
  pages <- vapply(1:8, function(i) paste(uniq_words(200, i * 1000L), i + 20, "Oral History Project Jane Doe"), "")
  x <- paste(pages, collapse = " ")
  r <- .seg_remove_running_headers(x)
  expect_false(grepl("Oral History", r$text))
  expect_true(r$chars_removed > 0)
  expect_true(grepl("w1000 w1001", r$text))
})

test_that("a phrase repeated at irregular spacing or too rarely is kept", {
  irregular <- paste(uniq_words(150, 1L), "on the other side of the", uniq_words(5000, 5000L),
                     "on the other side of the", uniq_words(120, 20000L), "on the other side of the",
                     uniq_words(900, 30000L), "on the other side of the", uniq_words(60, 40000L),
                     "on the other side of the", uniq_words(300, 50000L), "on the other side of the")
  expect_equal(.seg_remove_running_headers(irregular)$chars_removed, 0L)
  few <- paste(uniq_words(200, 1L), "Page Header 1", uniq_words(200, 500L), "Page Header 2", uniq_words(200, 900L))
  expect_equal(.seg_remove_running_headers(few)$chars_removed, 0L)
})

interview <- function(){
  turns <- vapply(1:8, function(i) paste0("SMITH: Question ", i, "? ",
                  "JONES: ", uniq_words(60, i * 500L), "."), "")
  paste("TRANSCRIPT JONES INTERVIEWED BY SMITH.", paste(turns, collapse = " "))
}

test_that("interviewer turns, labels and the preamble are dropped from a speaker-turn transcript", {
  r <- .seg_keep_interviewee(interview())
  expect_true(r$is_transcript)
  expect_equal(r$speakers, "JONES")
  expect_false(grepl("SMITH|Question|TRANSCRIPT|JONES:", r$text))
  expect_true(grepl("w500 w501", r$text))
})

test_that("a name variant is merged with the speaker and a one-off label stays in the turn", {
  x <- sub("JONES: w1000", "DAVID JONES: w1000", interview(), fixed = TRUE)
  x <- sub("w1010", "EECOM: w1010", x, fixed = TRUE)
  r <- .seg_keep_interviewee(x)
  expect_true(grepl("w1000", r$text))
  expect_true(grepl("EECOM: w1010", r$text, fixed = TRUE))
})

test_that("a second speaker with similarly long turns is kept, and a multi-speaker play is untouched", {
  two <- paste(vapply(1:8, function(i) paste0("SMITH: ", uniq_words(60, i * 500L), ". JONES: ",
                      uniq_words(60, i * 500L + 100L), "."), ""), collapse = " ")
  r <- .seg_keep_interviewee(two)
  expect_setequal(r$speakers, c("SMITH", "JONES"))
  expect_true(grepl("w500 ", r$text) && grepl("w600 ", r$text) && !grepl("SMITH:", r$text))
  play <- paste(vapply(1:9, function(i) paste0(c("ANN", "BOB", "CAL")[(i - 1L) %% 3L + 1L], ": ",
                       uniq_words(40, i * 500L), "."), ""), collapse = " ")
  expect_false(.seg_keep_interviewee(play)$is_transcript)
  expect_equal(.seg_keep_interviewee(play)$text, play)
  expect_false(.seg_keep_interviewee(paste("SMITH: Hello there.", filler(2)))$is_transcript)
})

test_that("segment_body_text reports header and speaker removal", {
  r <- segment_body_text(interview())
  expect_true(r$is_transcript)
  expect_true(r$speaker_chars > 0)
})

test_that("a Transcriber's Notes block before the Gutenberg end marker is cut", {
  x <- paste("*** START OF THE PROJECT GUTENBERG EBOOK WAR ***", filler(10),
             "Transcriber's Notes Spelling was corrected in places. Italics are marked with underscores.",
             "*** END OF THE PROJECT GUTENBERG EBOOK WAR *** Licence text.")
  r <- segment_body_text(x)
  expect_equal(r$end_detector, "transcriber_notes")
  expect_false(grepl("Spelling|Licence", r$body))
  expect_match(r$body, "committee")
})

test_that("a bracketed inline transcriber note is not a cut", {
  x <- paste(filler(10), "[Transcriber's Note: a typo was fixed.]", filler(3))
  expect_equal(segment_body_text(x)$end_detector, "none")
})

test_that("a Transcriber's Notes heading in the first half is not a cut", {
  x <- paste("Transcriber's Notes Contents.", filler(12))
  expect_equal(segment_body_text(x)$end_detector, "none")
})
