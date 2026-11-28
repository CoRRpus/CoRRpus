suppressPackageStartupMessages({
  library(tidyverse); library(tidytext)
})
source_r("utils.R")
source_r("defaults.R")
source_r("stop_words.R")
source_r("partition_metrics.R")
source_r("verify_cluster_validation.R")

run_folder <- tempfile("verify_run_")
dir.create(file.path(run_folder, "cache", "text"), recursive = TRUE)
Sys.setenv(QRP_RUN_DIR = run_folder)

# Shipped defaults as the flat config a run would load.
cfg <- flatten_step_config(pipeline_defaults(), "08", "pipeline_defaults()")
cfg$stop_words_file <- pkg_file(cfg$stop_words_file)
get_test <- function(key) cfg[[key]]
make_settings <- function(...) utils::modifyList(cfg[VERIFY_SETTINGS], list(...))
make_params <- function(...) {
  utils::capture.output(p <- resolve_verify_params(check_verify_settings(make_settings(...)), get = get_test))
  p
}

test_that("check_verify_settings stops on a missing key or a bad fallback", {
  s <- make_settings()
  expect_equal(check_verify_settings(s)$on_metric_error, s$on_metric_error)
  expect_error(check_verify_settings(s[names(s) != "seed"]), "seed")
  expect_error(check_verify_settings(make_settings(on_metric_error = "ignore")), "on_metric_error")
  expect_error(check_verify_settings(make_settings(on_missing_prior_assignments = "x")), "on_missing_prior_assignments")
  expect_error(check_verify_settings(make_settings(on_pdf_text_error = "x")), "on_pdf_text_error")
})

test_that("resolve_verify_params converts types, caps the batch size and resolves 'auto'", {
  p <- make_params(seed = "7", embedding_batch_size = 64, verify_stability_enabled = "yes",
                   verify_prior_assignment_csv = "auto")
  expect_identical(p$seed, 7L)
  expect_equal(p$embedding_batch_size, VERIFY_MAX_EMBEDDING_BATCH)
  expect_false(p$stability_enabled)
  expect_equal(p$prior_assignment_csv, file.path(run_folder, "06_map", "csv", "06_slrme_reading_map.csv"))
  expect_equal(p$paths$independence_log, file.path(run_folder, "08_verify", "logs", "08_verify_independence_audit.txt"))
  expect_equal(p$text_cache_dir, file.path(run_folder, "cache", "text"))
  expect_equal(p$author_phrases, character(0))
  p2 <- make_params(verify_prior_assignment_csv = "/some/other.csv")
  expect_equal(p2$prior_assignment_csv, "/some/other.csv")
})

test_that("stop words come from the stop-word file and extra words; artifact lists from the step 01 keys", {
  cfg2 <- cfg
  cfg2$scout_artifact_stoplist <- list("The Foo", "bar baz", "ab")
  cfg2$scout_org_entity_patterns <- list("^draft\\b")
  cfg2$extra_stop_words <- list("Zork", "ab cd")
  s <- check_verify_settings(cfg2[VERIFY_SETTINGS])
  utils::capture.output(p <- resolve_verify_params(s, get = function(k) cfg2[[k]]))
  expect_true(all(c("zork", "the", "copyright", "ab cd") %in% p$stop_words))
  # artifact-list words are not added to the stop words
  expect_false(any(c("foo", "baz") %in% p$stop_words))
  expect_equal(p$artifact_stoplist, c("the foo", "bar baz", "ab"))
  expect_equal(p$artifact_regex, "^draft\\b")
  expect_equal(make_artifact_stoplist(c("A-B", "", "  c  d ")), c("a b", "c d"))
})

test_that("add_author_terms keeps author names out of the token list's stop words", {
  p <- add_author_terms(make_params(), c("Smith and Jones", "Smith and Jones", "Li", ""))
  expect_equal(p$author_phrases, c("smith and jones", "li"))
  expect_equal(p$author_tokens, c("smith", "jones"))
})

test_that("file_name_fields reads author, year and suffix from the file name", {
  f <- file_name_fields("Smith_and_Jones_2019a_Teaching.pdf")
  expect_equal(f$label, "Smith and Jones (2019a)")
  expect_equal(f$author_part, "Smith and Jones")
  expect_equal(f$year_label, "2019")
  expect_equal(f$year, 2019)
  nd <- file_name_fields("Garcia n.d. Notes.pdf")
  expect_equal(nd$year_label, "n.d.")
  expect_equal(nd$label, "Garcia (n.d.)")
  expect_equal(extract_year_label("Report 12345"), "n.d.")
  expect_equal(extract_year_label("Poe 1843a"), "1843")
  expect_equal(extract_year_label("Plato 1499"), "n.d.")
})

test_that("resolution sizes and the ladder follow the settings", {
  p <- make_params(verify_macro_min_cluster_size = "auto", verify_meso_min_cluster_size = "auto",
                   verify_micro_min_cluster_size = "auto")
  expect_equal(resolve_solution_min_cluster_size(100, "macro", "auto"), 6L)
  expect_equal(resolve_solution_min_cluster_size(100, "meso", "auto"), 3L)
  expect_equal(resolve_solution_min_cluster_size(100, "micro", "auto"), 2L)
  expect_equal(resolve_solution_min_cluster_size(10, "macro", 50), 10L)
  lad <- build_resolution_ladder(100, p)
  expect_equal(lad$min_cluster_size, c(6L, 3L, 2L))
  expect_true(all(is.na(lad$same_as)))
  # a level that repeats a coarser level's size is marked, not built
  lad2 <- build_resolution_ladder(20, make_params(verify_macro_min_cluster_size = 4, verify_meso_min_cluster_size = 4,
                                                  verify_micro_min_cluster_size = 2))
  expect_equal(lad2$same_as, c(NA, "macro", NA))
  expect_equal(resolve_umap_neighbors(100, make_params(verify_umap_n_neighbors = "auto")), 20L)
  expect_equal(resolve_umap_neighbors(5, make_params(verify_umap_n_neighbors = 30)), 4L)
})

test_that("term filters use the author names and stop words in params", {
  p <- add_author_terms(make_params(), "Zimmerman")
  expect_gt(term_artifact_risk("zimmerman", p), term_artifact_risk("zimmerman", make_params()))
  expect_equal(term_artifact_risk("curriculum scaffolding", p), 0)
  p$stop_words <- c(p$stop_words, "alpha")
  p$artifact_stoplist <- "junk term"
  p$artifact_regex <- "^zz"
  v <- is_valid_term_vector(c("curriculum scaffolding", "alpha", "junk term", "zzfoo", "2019", "of design", NA), p)
  expect_equal(v, c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

# Two well-separated topics, three documents each, plus one stray.
make_docs <- function() {
  a <- "pupils reading phonics lessons classroom teacher literacy reading pupils phonics"
  b <- "rocket orbit satellite launch thruster payload orbit rocket satellite launch"
  tibble(
    doc_id = 1:7,
    file_name = paste0("doc", 1:7, ".pdf"),
    label = paste0("Doc (", 2000 + 1:7, ")"),
    year = 2000 + 1:7,
    n_chars = 100L, used_ocr = FALSE,
    label_text = c(rep(a, 3), rep(b, 3), "gardening compost soil tomatoes")
  )
}
make_space <- function() {
  set.seed(5)
  rbind(
    matrix(rnorm(3 * 5, 0, 0.05), 3) + rep(c(1, 0, 0, 0, 0), each = 3),
    matrix(rnorm(3 * 5, 0, 0.05), 3) + rep(c(0, 1, 0, 0, 0), each = 3),
    c(0, 0, 0, 1, 0)
  )
}

test_that("run_hdbscan and build_cluster_space_pca find the two groups", {
  x <- make_space()
  space <- build_cluster_space_pca(x)
  expect_equal(nrow(space), 7)
  expect_equal(unname(sqrt(rowSums(space^2))), rep(1, 7), tolerance = 1e-8)
  utils::capture.output(res <- run_hdbscan(space, 3))
  lab <- res$labels_
  expect_equal(length(unique(lab[1:3])), 1)
  expect_equal(length(unique(lab[4:6])), 1)
  expect_false(lab[1] == lab[4])
})

test_that("build_solution is identical on rerun and labels clusters from their own text", {
  p <- add_author_terms(make_params(verify_stability_enabled = TRUE), character(0))
  p$max_label_chars <- 40L
  x <- make_space()
  docs <- make_docs()
  space <- build_cluster_space_pca(x)
  plot_space <- cbind(x[, 1], x[, 2])
  row <- tibble(solution_id = "macro", solution_label = "Macro", cluster_prefix = "MA", min_cluster_size = 3L)
  utils::capture.output(r1 <- build_solution(row, docs, x, space, plot_space, p))
  utils::capture.output(r2 <- build_solution(row, docs, x, space, plot_space, p))
  expect_identical(r1, r2)
  a <- r1$assignments
  expect_length(unique(a$cluster_id[1:3]), 1)
  expect_length(unique(a$cluster_id[4:6]), 1)
  expect_false(a$cluster_id[1] == a$cluster_id[4])
  expect_equal(r1$cluster_count, 2)
  labs <- unique(a$cluster_label[!a$is_noise])
  expect_length(labs, 2)
  expect_true(any(grepl("Reading|Phonics|Pupils|Literacy", labs)))
  expect_true(any(grepl("Rocket|Orbit|Satellite|Launch", labs)))
  expect_true(all(c("MA1", "MA2") %in% r1$cluster_summary$cluster_id))
  expect_true(all(r1$stability$stability_mean == 1))
  expect_lte(max(nchar(r1$cluster_summary$cluster_label)), 40L)
  expect_lte(max(r1$representatives$representative_rank), p$representative_docs_per_cluster)
})

test_that("a cluster whose terms are all taken gets the fallback label, repeats get the id", {
  p <- make_params()
  terms <- tibble(group = "MA1", term = "curriculum design", score = 1, artifact_risk = 0, doc_support = 3L, n = 5L)
  out <- make_unique_cluster_labels(c("MA1", "MA2", "MA3"), c(3L, 3L, 3L), terms, "macro", p)
  expect_equal(out$cluster_label, c("Curriculum Design", "Unlabeled Cluster", "Unlabeled Cluster MA3"))
  expect_equal(make_unique_cluster_labels("MI1", 2L, terms[0, ], "micro", p)$cluster_label, "Unlabeled Micro-Cluster")
})

test_that("interpret_axis names an axis only when the two ends differ", {
  p <- make_params(verify_axis_pole_percent = 0.4, verify_axis_top_terms = 4)
  docs <- make_docs()[1:6, ] %>%
    mutate(umap_x = c(1, 1.1, 1.2, 5, 5.1, 5.2), solution_id = "macro")
  ax <- interpret_axis(docs, "umap_x", "Neutral", p)
  expect_equal(nrow(ax$audit), 2)
  expect_equal(ax$audit$pole, c("low", "high"))
  expect_true(ax$label == "Neutral" || grepl("\u2194", ax$label))
  utils::capture.output(ax2 <- interpret_axis(docs, "umap_x", "Neutral", p))
  expect_identical(ax, ax2)
})

test_that("build_prior_theme_audit compares clusters with prior themes and skips a bad table", {
  assignments <- tibble(
    file_name = paste0("doc", 1:6, ".pdf"), solution_id = "macro", solution_label = "Macro",
    cluster_id = c("MA1", "MA1", "MA1", "MA2", "MA2", "Noise"),
    cluster_label = c("A", "A", "A", "B", "B", "Noise"),
    is_noise = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  )
  prior <- tibble(file_name = paste0("doc", 1:6, ".pdf"),
                  theme = c("T1", "T1", "T1", "T2", "T2", UNASSIGNED_THEME), relevance = 1:6)
  res <- build_prior_theme_audit(assignments, prior)
  expect_named(res, c("audit", "agreement", "summary", "validation_matrix"))
  expect_equal(res$agreement$adjusted_rand, 1)
  expect_equal(res$agreement$n_documents, 5L)
  expect_true(all(c("prior_theme", "prior_reading_type", "prior_relevance") %in% names(res$audit)))
  expect_equal(nrow(res$audit), 6)
  expect_message(none <- build_prior_theme_audit(assignments, prior[, "file_name"]), "needs file_name and theme")
  expect_null(none)
  out <- tempfile("audit_"); dir.create(out)
  paths <- list(prior_theme_audit = file.path(out, "a.csv"), prior_theme_agreement = file.path(out, "b.csv"),
                prior_theme_summary = file.path(out, "c.csv"), prior_theme_validation_matrix = file.path(out, "d.csv"))
  write_prior_theme_audit(res, paths)
  expect_true(all(file.exists(unlist(paths))))
})

test_that("the independence log and the stage estimate use params", {
  p <- make_params()
  dir.create(dirname(p$paths$independence_log), recursive = TRUE)
  lad <- build_resolution_ladder(50, p)
  write_independence_log(10, 8, lad, TRUE, p)
  txt <- readLines(p$paths$independence_log)
  expect_true(any(grepl(paste0("Project: ", p$project_name), txt, fixed = TRUE)))
  expect_true(any(grepl("prior-theme audit performed after clustering: TRUE", txt, ignore.case = TRUE)))
  est <- estimate_verify_stage_secs(20, 20 * 10000, 5, FALSE, p)
  expect_length(est, 8)
  expect_true(all(est > 0))
  expect_false(text_cache_exists("/some/where/a.pdf", p))
  pdf_path <- "/some/where/a.pdf"
  cache_name <- safe_cache_name(pdf_path)
  writeLines("x", file.path(p$text_cache_dir, paste0(cache_name, ".txt")))
  dir.create(run_path("cache", "metadata"), recursive = TRUE)
  writeLines("x", run_path("cache", "metadata", paste0(cache_name, ".yml")))
  expect_true(text_cache_exists(pdf_path, p))
})

test_that("strip_bibliographic_zones removes residue and keeps short text whole", {
  long <- paste(rep("Teachers planned lessons around the pupils questions and examples.", 12), collapse = " ")
  dirty <- paste(long, "All rights reserved by the publisher. See https://example.org/x and doi: 10.1/abc pp. 12-14.")
  out <- strip_bibliographic_zones(dirty)
  expect_false(grepl("rights reserved|https|doi|pp\\.", out))
  expect_equal(strip_bibliographic_zones("Tiny text. All rights reserved."), clean_text("Tiny text. All rights reserved."))
})
