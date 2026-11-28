test_that("cosine_similarity_matrix handles zero rows and vectors", {
  sim <- cosine_similarity_matrix(rbind(c(1, 0), c(0, 0)), rbind(c(1, 0), c(1, 1)))
  expect_equal(sim, rbind(c(1, sqrt(0.5)), c(0, 0)))
  expect_equal(dim(cosine_similarity_matrix(c(1, 2, 3), rbind(1:3, 3:1))), c(1, 2))
})

test_that("normalize_file_key drops folder, extension and underscores", {
  expect_equal(normalize_file_key("rawdata/L1R42a_1992.pdf"), "l1r42a 1992")
})

test_that("parse_numeric_year returns NA for missing years", {
  expect_equal(parse_numeric_year("1992"), 1992)
  expect_true(is.na(parse_numeric_year("n.d.")))
  expect_true(is.na(parse_numeric_year(NULL)))
})

test_that("format_elapsed formats seconds as HH:MM:SS", {
  expect_equal(format_elapsed(3725), "01:02:05")
})

test_that("split_text_windows overlaps windows and keeps short text whole", {
  x <- paste(sprintf("w%d", 1:10), collapse = " ")
  expect_equal(split_text_windows(x, 20, 2), x)
  expect_equal(split_text_windows("", 5, 1), character(0))
  w <- split_text_windows(x, 4, 1)
  expect_equal(w[1], "w1 w2 w3 w4")
  expect_equal(w[2], "w4 w5 w6 w7")
  expect_equal(w[length(w)], "w10")
  expect_true(all(lengths(strsplit(w, " ")) <= 4))
})

test_that("read_scout_document_themes returns step 01 themes and checks coverage", {
  run <- file.path(tempdir(), "rsdt_run")
  dir.create(file.path(run, "01_scout", "csv"), recursive = TRUE, showWarnings = FALSE)
  write.csv(data.frame(file_name = c("a.pdf", "b.pdf"), main_theme = c("T1", "T2"),
                       theme_strength_percent = c(80, 55), file_path = c("/x/in/a.pdf", "/x/in/b.pdf")),
            file.path(run, "01_scout", "csv", "SCOUT_Document_Reconnaissance.csv"), row.names = FALSE)
  d <- read_scout_document_themes(run, c("b.pdf", "a.pdf"))
  expect_equal(d$theme, c("T1", "T2"))
  expect_equal(d$relevance, c(0.8, 0.55))
  expect_equal(d$cache_file, c("_x_in_a.txt", "_x_in_b.txt"))
  expect_error(read_scout_document_themes(run, "c.pdf"), "do not cover")
  expect_error(read_scout_document_themes(file.path(tempdir(), "nope")), "not found")
})

test_that("a PDF without a step 01 theme is left out and reported", {
  run <- file.path(tempdir(), "rsdt_na_run")
  dir.create(file.path(run, "01_scout", "csv"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(run, "config"), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(list(shared = list()), file.path(run, "config", "execution_config.yaml"))
  write.csv(data.frame(file_name = c("a.pdf", "b.pdf"), main_theme = c("T1", NA),
                       theme_strength_percent = c(80, NA), file_path = c("/x/in/a.pdf", "/x/in/b.pdf")),
            file.path(run, "01_scout", "csv", "SCOUT_Document_Reconnaissance.csv"), row.names = FALSE)
  expect_equal(read_scout_document_themes(run, "a.pdf")$file_name, "a.pdf")
  expect_error(read_scout_document_themes(run, c("a.pdf", "b.pdf")), "do not cover")
  expect_equal(scout_analysed_files(run), "a.pdf")
})

test_that("strip_shared_prefix removes the shared folder part", {
  expect_equal(strip_shared_prefix(c("_x_in_Plays_a_1.txt", "_x_in_Poetry_b.txt")), c("Plays_a_1.txt", "Poetry_b.txt"))
  expect_equal(strip_shared_prefix("_x_a.txt"), "_x_a.txt")
})

test_that("note_unanalysed_documents is silent when nothing is left out", {
  expect_false(note_unanalysed_documents("06", character(), 5))
})

test_that("document centres round-trip and coverage is checked", {
  run <- file.path(tempdir(), "rdc_run")
  theme <- matrix(c(1, 0, NA, NA), 2, 2, byrow = TRUE, dimnames = list(c("a.pdf", "b.pdf"), NULL))
  document <- matrix(c(1, 0, 0, 1), 2, 2, byrow = TRUE, dimnames = list(c("a.pdf", "b.pdf"), NULL))
  write_document_centres(file.path(run, "01_scout", "scout", "document_centres.rds"), theme, document)
  centres <- read_document_centres(run, c("b.pdf", "a.pdf"))
  expect_equal(centres$theme, theme)
  expect_equal(centres$document, document)
  expect_error(read_document_centres(run, "c.pdf"), "do not cover")
  expect_error(read_document_centres(file.path(tempdir(), "nope")), "not found")
  expect_error(write_document_centres(tempfile(), theme, document[2:1, ]))
})

test_that("rejoin_hyphen_breaks joins split words only when the whole word occurs unbroken", {
  x <- "The military is old and mili- tary culture shows. A self- determination view, pre- and post-war."
  expect_equal(rejoin_hyphen_breaks(x),
               "The military is old and military culture shows. A self- determination view, pre- and post-war.")
})

test_that("every key in the pipeline_config.yaml template exists in pipeline_defaults()", {
  yml <- testthat::test_path("..", "..", "pipeline_config.yaml")
  skip_if_not(file.exists(yml))
  tmpl <- yaml::read_yaml(yml)
  defaults <- pipeline_defaults()
  expect_true(all(names(tmpl) %in% names(defaults)))
  # Block keys one level down (for example shared: seed)
  for(nm in intersect(names(tmpl), c("course", "shared", "step_01_scout", "step_04_files",
                                     "step_06_map", "step_07_quotes", "step_08_verify"))){
    expect_true(all(names(tmpl[[nm]]) %in% names(defaults[[nm]])), info = nm)
  }
})

test_that("the template applied over pipeline_defaults() gives the defaults", {
  yml <- testthat::test_path("..", "..", "pipeline_config.yaml")
  skip_if_not(file.exists(yml))
  out <- tempfile(fileext = ".yaml")
  write_run_config(out, user_config = yml)
  written <- yaml::read_yaml(out)
  expected <- pipeline_defaults()
  expect_identical(written, expected)
})

test_that("flatten_step_config accepts pipeline_defaults() for every step", {
  for(step in c("01", "04", "06", "07", "08")){
    cfg <- flatten_step_config(pipeline_defaults(), step, "pipeline_defaults()")
    expect_true("seed" %in% names(cfg))
  }
})

test_that("load_run_config fills a missing setting from pipeline_defaults() with a warning", {
  run <- file.path(tempdir(), "fill_run")
  dir.create(file.path(run, "config"), recursive = TRUE, showWarnings = FALSE)
  raw <- pipeline_defaults()
  raw$shared$seed <- NULL
  yaml::write_yaml(raw, file.path(run, "config", "execution_config.yaml"))
  old <- Sys.getenv("QRP_RUN_DIR", unset = NA)
  Sys.setenv(QRP_RUN_DIR = run)
  on.exit(if(is.na(old)) Sys.unsetenv("QRP_RUN_DIR") else Sys.setenv(QRP_RUN_DIR = old))
  expect_warning(cfg <- load_run_config("06"), "Setting 'seed' is missing")
  expect_identical(cfg$seed, pipeline_defaults()$shared$seed)
  expect_identical(cfg_source("seed"), "shipped_default")
})

test_that("flatten_step_config passes the top-level themes through and rejects a duplicate", {
  raw <- list(shared = list(seed = 1L), step_01_scout = list(a = 1),
              themes = list(A = list(description = "a")))
  got <- flatten_step_config(raw, "01", "x.yaml")
  expect_identical(names(got$themes), "A")
  raw$step_01_scout$themes <- 1
  expect_error(flatten_step_config(raw, "01", "x.yaml"), "more than one block")
})

test_that("ocr_pdf_text reads a two-column page one column at a time", {
  skip_on_cran()
  skip_if_not_installed("tesseract")
  skip_if_not("eng" %in% tesseract::tesseract_info()$available)
  words <- c("military", "officers", "civilian", "control", "leaders", "policy",
             "strategy", "service", "public", "debate", "advice", "duty")
  set.seed(5)
  left <- replicate(14, paste(sample(words, 4), collapse = " "))
  right <- replicate(14, paste(sample(words, 4), collapse = " "))
  pdf_file <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_file, width = 8.5, height = 11)
  withr::defer(unlink(pdf_file))
  par(mar = c(0, 0, 0, 0)); plot.new()
  for(i in 1:14){
    text(0.03, 1 - i * 0.065, left[i], adj = 0, cex = 1.1, family = "serif")
    text(0.55, 1 - i * 0.065, right[i], adj = 0, cex = 1.1, family = "serif")
  }
  grDevices::dev.off()
  got <- clean_text(ocr_pdf_text(pdf_file))
  # Column by column: a left-column line is followed by the next left-column line,
  # not by the right-column line beside it (that is what one-block reading gives).
  expect_false(grepl(paste(left[1], right[1]), got, fixed = TRUE))
  expect_true(grepl(paste(left[1], left[2]), got, fixed = TRUE))
})
