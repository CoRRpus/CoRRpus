source_r("utils.R")
source_r("file_metadata.R")

# Golden values from the step 06 helpers before they moved to R/file_metadata.R.
# infer_file_metadata() now also serves step 04; it must keep these results.
golden <- data.frame(
  file = c("Smith et al_2019.pdf", "L1R2_Jones_and_Lee_1992a.pdf", "Foo Bar n.d.pdf",
           "just some words here today.pdf", "rawdata/Brown AND Green 2001.pdf",
           "Lee_2020b_notes.pdf", "L3R4.pdf", "x_n.d._Doe.pdf", "Report 1850 and 1999.pdf"),
  cite = c("Smith et al. (2019)", "L1R2 Jones and Lee (1992a)", "Foo Bar (n.d.)",
           "just some words here today (n.d.)", "Brown and Green (2001)",
           "Lee (2020b)", "L3R4 (n.d.)", "x (n.d.)", "Report (1850)"),
  year = c("2019", "1992", "n.d.", NA, "2001", "2020", NA, "n.d.", "1850"),
  code = c(NA, "l1r2", NA, NA, NA, NA, "l3r4", NA, NA)
)

test_that("infer_file_metadata keeps its labels", {
  expect_equal(vapply(golden$file, function(f) infer_file_metadata(f)$short_cite, "", USE.NAMES = FALSE), golden$cite)
})

test_that("infer_file_metadata returns the year without its letter", {
  expect_identical(infer_file_metadata("Smith_et_al_2019a.pdf")$year_label, "2019")
  expect_identical(infer_file_metadata("Foo Bar n.d.pdf")$year_label, "n.d.")
  expect_identical(infer_file_metadata("L3R4.pdf")$year_label, "n.d.")
})

test_that("infer_file_metadata fallbacks: no year, empty author, repeated et al", {
  cite <- function(f) infer_file_metadata(f)$short_cite
  # No year: the whole name is the author part.
  expect_identical(cite("one two three four.pdf"), "one two three four (n.d.)")
  # Nothing before the year: the name's first words stand in.
  expect_identical(cite("2019 only.pdf"), "2019 only (2019)")
  expect_identical(cite("Nd_2010.pdf"), "Nd 2010 (n.d.)")
  # Only the first "et al" gets its period.
  expect_identical(cite("Smith et al et al 2010.pdf"), "Smith et al. et al (2010)")
})

test_that("extract_year_from_text keeps its years", {
  expect_equal(vapply(golden$file, extract_year_from_text, "", USE.NAMES = FALSE), golden$year)
  expect_true(is.na(extract_year_from_text(NULL)))
  expect_true(is.na(extract_year_from_text("")))
})

test_that("extract_file_code keeps its codes", {
  expect_equal(extract_file_code(golden$file), golden$code)
})

test_that("get_config_files_safe returns an empty list for a non-list", {
  expect_equal(get_config_files_safe(NULL), list())
  expect_equal(get_config_files_safe("x"), list())
  expect_equal(get_config_files_safe(list(list(file = "a.pdf"))), list(list(file = "a.pdf")))
})

test_that("match_file_metadata matches by file name, then by file code", {
  files <- list(list(file = "rawdata/Smith_2019.pdf", short_cite = "S"),
                list(file = "L2R5_old.pdf", short_cite = "C"))
  expect_equal(match_file_metadata("Smith 2019.pdf", files)$short_cite, "S")
  expect_equal(match_file_metadata("L2R5_new_name.pdf", files)$short_cite, "C")
  expect_null(match_file_metadata("Other_2001.pdf", files))
  expect_null(match_file_metadata("a.pdf", list()))
})

test_that("years from 1500 on are read, with their letter kept in the label", {
  expect_identical(infer_file_metadata("Poe_1843a.pdf")$year_label, "1843")
  expect_identical(infer_file_metadata("Poe_1843a.pdf")$short_cite, "Poe (1843a)")
  expect_identical(infer_file_metadata("Irving_1819.pdf")$year_label, "1819")
  expect_identical(infer_file_metadata("Shakespeare_1603.pdf")$year_label, "1603")
  # Outside 1500 to 2099, or inside a longer number, is not a year.
  expect_identical(infer_file_metadata("Plato_1499.pdf")$year_label, "n.d.")
  expect_identical(infer_file_metadata("Doe_21050.pdf")$year_label, "n.d.")
  expect_identical(infer_file_metadata("Doe_12345.pdf")$year_label, "n.d.")
})
