source_r("setup_check.R")

test_that("tesseract and png are not required packages", {
  expect_identical(pipeline_required_packages(prepare_only = TRUE), c("yaml", "pdftools"))
  full <- pipeline_required_packages()
  expect_false(any(c("tesseract", "png") %in% full))
  expect_true(all(c("sbert", "onnxr", "pdftools") %in% full))
})

test_that("optional items do not stop a run, missing and broken ones do", {
  ok <- c("ok", "optional: missing",
          "optional: tesseract not installed (needed only for PDFs with no text layer)",
          "optional: png not installed (needed only for PDFs with no text layer)")
  bad <- c("missing", "installed but cannot load", "Run sbert::install_runtime(cuda = FALSE) in R",
           "not checked: onnxr unavailable")
  expect_true(all(setup_passed(ok)))
  expect_false(any(setup_passed(bad)))
})

test_that("ocr_available is one logical value", {
  expect_type(ocr_available(), "logical")
  expect_length(ocr_available(), 1L)
})
