shipped_words <- english_words(pkg_file("resources", "english_words.txt"))
words <- c("officers", "officer", "effective", "offer", "affair", "staff", "first", "fish", "fist", "flag", "flog", "the", "and", "were", "report")

test_that("restore_dropped_ligatures reads an f as the ligature that makes a word", {
  txt <- "The ofcers made an ofer. Ofcers and efective staf wrote the afair report. Ofcers ofcers ofcers"
  out <- restore_dropped_ligatures(txt, words = c(words, "affairs"))
  expect_match(out, "The officers made an offer. Officers and effective staff wrote the affair report.", fixed = TRUE)
})

test_that("restore_dropped_ligatures leaves known, capitalised and ambiguous words alone", {
  # "fog" is a word, "FAG" is all capitals, "fat" could be "fiat" or "flat".
  txt <- paste(c(rep("ofcers", 3), "fog", "FAG", "fat", "report"), collapse = " ")
  out <- restore_dropped_ligatures(txt, words = c(words, "fog", "fiat", "flat"))
  expect_equal(out, paste(c(rep("officers", 3), "fog", "FAG", "fat", "report"), collapse = " "))
  # Only one reading is a word: repaired.
  expect_match(restore_dropped_ligatures(txt, words = c(words, "fog", "fiat")), "FAG fiat report", fixed = TRUE)
})

test_that("restore_dropped_ligatures repairs a text only when the damage is systematic", {
  clean <- paste(c(rep("the report and the staff were first", 60), "rife"), collapse = " ")
  # One repairable word in a long text is below the rate limit.
  expect_equal(restore_dropped_ligatures(clean, words = c(words, "rifle")), clean)
  # Fewer repairs than LIGATURE_MIN_REPAIRS are left alone even in a short text.
  expect_equal(restore_dropped_ligatures("ofcers and ofcers", words = words), "ofcers and ofcers")
})

test_that("restore_dropped_ligatures leaves text with no damaged word or no f alone", {
  # Unknown words without an f give no candidates; text with no word of 3 letters gives no tokens.
  expect_equal(restore_dropped_ligatures("Xyzzy plugh quux", words = words), "Xyzzy plugh quux")
  expect_equal(restore_dropped_ligatures("a b 12 .", words = words), "a b 12 .")
  expect_equal(restore_dropped_ligatures("the report", words = words), "the report")
})

test_that("restore_dropped_ligatures handles missing word lists and empty text", {
  expect_equal(restore_dropped_ligatures("ofcers", words = NULL), "ofcers")
  expect_equal(restore_dropped_ligatures(character(0), words = words), character(0))
  expect_true(length(shipped_words) > 20000)
  expect_null(suppressWarnings(english_words("no/such/words.txt")))
  expect_warning(english_words("no/such/words.txt"), "not found")
})

test_that("the shipped word list repairs the damage seen in Golby (2015)", {
  txt <- paste(c(rep("senior military ofcers can ofer public advice", 6), "an efective and difcult confict, signifcant"), collapse = " ")
  out <- restore_dropped_ligatures(txt, words = shipped_words)
  expect_match(out, "senior military officers can offer public advice", fixed = TRUE)
  expect_match(out, "an effective and difficult conflict, significant", fixed = TRUE)
})

# Text as an unmapped font gives it: each character shifted down by 29, the space
# included (a control character).
shift_text <- function(x, k = 29L){
  vapply(x, function(s) intToUtf8(utf8ToInt(s) - k), character(1), USE.NAMES = FALSE)
}

test_that("pdf_unmapped_font_pages flags a page in a shifted alphabet", {
  prose <- paste(rep("the report was for the staff and the officers that were not in this office", 8), collapse = " ")
  page <- shift_text(prose)
  expect_true(grepl("\003", page, fixed = TRUE))
  expect_equal(pdf_unmapped_font_pages(c(prose, page, prose)), c(FALSE, TRUE, FALSE))
})

test_that("pdf_unmapped_font_pages does not flag ordinary pages that share short strings", {
  # "it" shifted by 5 is "do": two-letter words are not used, so this page passes.
  many_do <- paste(rep("do you do what they do or do not do", 10), collapse = " ")
  caps <- toupper(paste(rep("the report and the staff were for the officers", 10), collapse = " "))
  short <- "the and"
  expect_equal(pdf_unmapped_font_pages(c(many_do, caps, short)), c(FALSE, FALSE, FALSE))
})

test_that("pdf_page_texts reads unmapped-font pages with OCR and keeps the rest", {
  prose <- paste(rep("the report was for the staff and the officers that were not in this office", 8), collapse = " ")
  bad <- shift_text(prose)
  testthat::local_mocked_bindings(pdf_text = function(pdf) c(prose, bad, prose), pdf_data = function(pdf) NULL, .package = "pdftools")
  asked <- NULL
  testthat::local_mocked_bindings(ocr_pdf_pages = function(pdf_path, pages = NULL){
    asked <<- pages
    rep("OCR TEXT", length(pages))
  })
  out <- pdf_page_texts("x.pdf")
  expect_equal(asked, 2L)
  expect_equal(unclass(out), c(prose, "OCR TEXT", prose), ignore_attr = TRUE)
  expect_equal(attr(out, "ocr_pages"), 2L)
})

test_that("pdf_page_texts keeps the embedded text and warns when OCR fails", {
  prose <- paste(rep("the report was for the staff and the officers that were not in this office", 8), collapse = " ")
  bad <- shift_text(prose)
  testthat::local_mocked_bindings(pdf_text = function(pdf) c(prose, bad), pdf_data = function(pdf) NULL, .package = "pdftools")
  testthat::local_mocked_bindings(ocr_pdf_pages = function(pdf_path, pages = NULL) stop("no tesseract"))
  expect_warning(out <- pdf_page_texts("x.pdf"), "no Unicode map")
  expect_equal(out[2], bad)
  expect_null(attr(out, "ocr_pages"))
})

test_that("ocr_pdf_pages stops with a message naming the file when tesseract is missing", {
  pdf_file <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_file); plot.new(); grDevices::dev.off()
  withr::defer(unlink(pdf_file))
  testthat::local_mocked_bindings(tesseract_available = function() FALSE)
  expect_error(ocr_pdf_pages(pdf_file), paste0(basename(pdf_file), ".*tesseract package is not installed"))
  expect_error(ocr_pdf_text(pdf_file), basename(pdf_file), fixed = TRUE)
})
