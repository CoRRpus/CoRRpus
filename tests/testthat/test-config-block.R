# Pure helpers of step 04 (R/config_block.R).

test_that("normalize_keyword_block cleans keys and items", {
  out <- normalize_keyword_block(
    list(" A " = c(" x ", "", "y"), B = NULL, C = list("z", " w ")), "themes")
  expect_identical(names(out), c("A", "B", "C"))
  expect_identical(out$A, list("x", "y"))
  expect_identical(out$B, list())
  expect_identical(out$C, list("z", "w"))
})

test_that("normalize_keyword_block rejects bad blocks", {
  expect_error(normalize_keyword_block("a", "themes"), "themes Invalid")
  expect_error(normalize_keyword_block(list(" " = "x"), "themes"), "Blank Key")
  expect_error(normalize_keyword_block(list(A = 3), "themes"), "Invalid Value For Key: A")
})

test_that("infer_file_entry builds dated and undated entries", {
  e <- infer_file_entry("sub/Smith_et_al_2019a.pdf")
  expect_identical(e$short_cite, "Smith et al. (2019a)")
  expect_identical(e$year, 2019L)
  expect_identical(e$metadata_source, "filename_inference")
  u <- infer_file_entry("Jones_report.pdf")
  expect_identical(u$short_cite, "Jones report (n.d.)")
  expect_null(u$year)
  expect_identical(u$year_label, "n.d.")
})

test_that("build_files_from_corpus lists PDFs in code-point order", {
  # drop_skipped_pdfs() reads config/skipped_pdfs.txt from the run folder.
  withr::local_envvar(QRP_RUN_DIR = withr::local_tempdir())
  d <- file.path(tempfile("pdfroot"))
  dir.create(file.path(d, "sub"), recursive = TRUE)
  for(f in c("b_2001.pdf", "A_2000.pdf", "sub/c_2002.pdf", "note.txt")){
    file.create(file.path(d, f))
  }
  files <- build_files_from_corpus(d)
  expect_identical(vapply(files, function(e) e$file, ""),
                   c("A_2000.pdf", "b_2001.pdf", "sub/c_2002.pdf"))
  expect_error(build_files_from_corpus(file.path(d, "none")), "PDF Root Missing")
  empty <- tempfile("empty"); dir.create(empty)
  expect_error(build_files_from_corpus(empty), "No PDFs Found")
})

source_r("supplied_themes.R")

test_that("resolve_themes prefers the supplied themes, else the draft", {
  draft <- list(Soil = list("peat"), Bees = list("pollen"))
  five <- setNames(lapply(1:5, function(i) list(description = paste("d", i), keywords = list("k"))),
                   paste("Theme", LETTERS[1:5]))

  d <- resolve_themes(list(themes = list()), draft)
  expect_identical(d$source, "draft")
  expect_identical(names(d$themes), c("Soil", "Bees"))

  s <- resolve_themes(list(themes = five), draft)
  expect_identical(s$source, "supplied")
  expect_identical(names(s$themes), names(five))
  expect_identical(s$themes[[1]][[1]], "Theme A")
  expect_identical(names(s$draft), c("Soil", "Bees"))
})

test_that("resolve_files applies files: overrides by path", {
  # drop_skipped_pdfs() reads config/skipped_pdfs.txt from the run folder.
  withr::local_envvar(QRP_RUN_DIR = withr::local_tempdir())
  d <- tempfile("pdfroot"); dir.create(file.path(d, "sub"), recursive = TRUE)
  for(f in c("Smith_2001.pdf", "sub/L1R2.pdf")) file.create(file.path(d, f))
  plain <- resolve_files(d)
  expect_identical(plain, build_files_from_corpus(d))
  got <- resolve_files(d, list(list(file = "sub/L1R2.pdf", year = 1999L, short_cite = "Lee (1999)"),
                               list(file = "Smith_2001.pdf", short_cite = "Smith (2001, rev.)")))
  expect_identical(got[[2]]$short_cite, "Lee (1999)")
  expect_identical(got[[2]]$year, 1999L)
  expect_null(got[[2]]$year_label)
  expect_identical(got[[1]]$short_cite, "Smith (2001, rev.)")
  expect_identical(got[[1]]$year, 2001L)
  expect_error(resolve_files(d, list(list(file = "Nope.pdf", year = 2000L))), "No PDF Named")
  expect_error(resolve_files(d, list(list(year = 2000L))), "has no file|No file|An Entry Has No file")
  expect_error(resolve_files(d, list(list(file = "Smith_2001.pdf", year = "n.d."))), "Not A Number")
})

test_that("pdf_root_path keeps absolute paths and anchors relative ones", {
  expect_identical(pdf_root_path("/data/pdfs"), "/data/pdfs")
  expect_identical(pdf_root_path("rawdata"), file.path(getwd(), "rawdata"))
  expect_error(pdf_root_path(""), "Missing")
})
