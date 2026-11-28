suppressPackageStartupMessages({
  library(tidyverse)
  library(tidytext)
})
for (f in c("utils.R", "defaults.R", "term_filters.R", "name_roots.R", "phrase_coverage.R",
            "boilerplate.R", "stop_words.R", "scout_params.R", "scout_text.R", "scout_labels.R", "scout_method_validation.R", "scout_audit.R"))
  source_r(f)

run_folder <- tempfile("scout_fn_run_")
dir.create(file.path(run_folder, "01_scout", "csv"), recursive = TRUE)
Sys.setenv(QRP_RUN_DIR = run_folder)

cfg <- flatten_step_config(pipeline_defaults(), "01", "pipeline_defaults()")
cfg$stop_words_file <- pkg_file(cfg$stop_words_file)
params <- resolve_scout_params(check_scout_settings(cfg[SCOUT_SETTINGS]), get = function(key) cfg[[key]])

mk_terms <- function(cluster, terms, type = "keyphrase_ngram") {
  tibble::tibble(cluster = cluster, term = terms, score = seq(10, by = -1, length.out = length(terms)),
                 count = 5L, doc_support = 4L, term_type = type)
}
toy_terms <- bind_rows(
  mk_terms(1L, c("soil carbon storage", "organic matter turnover", "peat soil respiration", "cover crop rotation")),
  mk_terms(2L, c("pollinator habitat decline", "native bee foraging", "hedgerow corridors", "pesticide exposure risk")),
  mk_terms(3L, c("irrigation water policy", "groundwater pricing", "drip irrigation adoption", "water rights allocation"))
)
toy_profiles <- tibble::tibble(cluster = 1:3, keyphrases = lapply(1:3, function(i) toy_terms$term[toy_terms$cluster == i]))
toy_outline <- tibble::tibble(
  cluster = 1:3,
  theme = c("Soil Carbon Storage", "Pollinator Habitat Decline", "Irrigation Water Policy"),
  subthemes = list(c("Organic Matter Turnover", "Peat Soil Respiration", "Cover Crop Rotation"),
                   c("Native Bee Foraging", "Hedgerow Corridors", "Pesticide Exposure Risk"),
                   c("Groundwater Pricing", "Drip Irrigation Adoption", "Water Rights Allocation")),
  label_source = "phrase",
  rationale = "Label is the best-scoring keyphrase of the theme.",
  theme_number = 1:3
)
toy_chunks <- tibble::tibble(
  file_name = rep(c("a.pdf", "b.pdf", "c.pdf"), each = 2), cluster = rep(1:3, each = 2),
  chunk_text = c("soil carbon storage and organic matter turnover", "peat soil respiration under cover crop rotation",
                 "pollinator habitat decline native bee foraging", "hedgerow corridors and pesticide exposure risk",
                 "irrigation water policy groundwater pricing", "drip irrigation adoption and water rights allocation"))

test_that("params$scout_stop_words holds the file's words and the course's extra words once", {
  cfg2 <- cfg
  cfg2$extra_stop_words <- list("Elsevier", "zzcustom", "the")
  p <- resolve_scout_params(check_scout_settings(cfg2[SCOUT_SETTINGS]), get = function(key) cfg2[[key]])
  expect_true(all(c("the", "copyright", "thousand oaks ca", "elsevier", "zzcustom") %in% p$scout_stop_words))
  expect_false(anyDuplicated(p$scout_stop_words) > 0)
  expect_identical(p$scout_stop_words, resolve_scout_params(check_scout_settings(cfg2[SCOUT_SETTINGS]), get = function(key) cfg2[[key]])$scout_stop_words)
})

test_that("scout_encode_texts returns an empty matrix without touching the model", {
  out <- scout_encode_texts(character(0), params = params)
  expect_equal(dim(out), c(0L, 0L))
})

test_that("classify_doc_type and classify_tone use the lexicons in params", {
  p <- modifyList(params, list(
    scout_document_type_lexicon = list(Empirical = c("survey", "regression"), Conceptual = c("framework")),
    scout_tone_keywords = list(Critical = c("however", "flawed"), Supportive = c("effective"))))
  expect_equal(classify_doc_type("A survey and a regression survey.", params = p)$document_type, "Empirical")
  expect_equal(classify_doc_type("zzqq", params = p)$document_type, "General")
  expect_equal(classify_tone("This is effective.", params = p), "Supportive")
  expect_equal(classify_tone("zzqq", params = p), "Neutral")
})

test_that("normalize_subtheme_key gives the same keys with and without a cache, and fills the cache", {
  labels <- c("Organic Matter Turnover", "organic matter turnover", NA, "", "Native Bee Foraging")
  plain <- normalize_subtheme_key(labels, params = params)
  p <- params
  p$subtheme_key_cache <- scout_subtheme_key_cache()
  cached <- normalize_subtheme_key(labels, params = p)
  expect_identical(cached, plain)
  expect_setequal(ls(p$subtheme_key_cache), c("Organic Matter Turnover", "organic matter turnover", "Native Bee Foraging"))
  expect_identical(normalize_subtheme_key(labels, params = p), plain)
})

test_that("cluster term metrics come from term_tables, not from variables in the calling environment", {
  tt <- scout_term_tables(toy_terms, NULL, NULL)
  m1 <- get_cluster_term_metrics(1L, params = params, term_tables = tt)
  expect_setequal(m1$term, toy_terms$term[toy_terms$cluster == 1L])
  # A global with the old name must have no effect.
  assign("cluster_terms", mk_terms(1L, "decoy phrase"), envir = globalenv())
  expect_identical(get_cluster_term_metrics(1L, params = params, term_tables = tt), m1)
  rm("cluster_terms", envir = globalenv())
  # A cached second call returns the same table; a new bundle starts with an empty cache.
  expect_true(length(ls(tt$metrics_cache)) > 0)
  expect_identical(get_cluster_term_metrics(1L, params = params, term_tables = tt), m1)
  expect_equal(length(ls(scout_term_tables(toy_terms)$metrics_cache)), 0L)
  # No tables: no metrics.
  expect_equal(nrow(get_cluster_term_metrics(1L, params = params, term_tables = scout_term_tables())), 0L)
})

test_that("protected phrases join the metrics and label_doc_support reads them", {
  prot <- mk_terms(1L, "peat bog restoration", type = "protected_domain_phrase")
  tt <- scout_term_tables(toy_terms, prot, NULL)
  expect_true("peat bog restoration" %in% get_cluster_term_metrics(1L, params = params, term_tables = tt)$term)
  expect_equal(label_doc_support("Organic Matter Turnover", 1L, character(0), params = params, term_tables = tt), 4L)
  expect_equal(label_doc_support("Organic Matter Turnover", 1L, character(0), params = params, term_tables = scout_term_tables()), 0L)
})

test_that("is_log_odds_label needs the log-odds table in term_tables", {
  lo <- mk_terms(2L, "native bee", type = "log_odds_pair")
  expect_true(is_log_odds_label("Native Bee", 2L, params = params, term_tables = scout_term_tables(toy_terms, NULL, lo)))
  expect_false(is_log_odds_label("Native Bee", 2L, params = params, term_tables = scout_term_tables(toy_terms)))
  expect_false(is_log_odds_label("Native Bee", 1L, params = params, term_tables = scout_term_tables(toy_terms, NULL, lo)))
})

test_that("build_first_cycle_codes is repeatable and reads only its arguments", {
  a <- build_first_cycle_codes(toy_terms, NULL, toy_chunks, params = params)
  expect_true(all(c("channel", "concept_likeness", "document_frequency") %in% names(a)))
  expect_identical(build_first_cycle_codes(toy_terms, NULL, toy_chunks, params = params), a)
})

test_that("final_outline_governance is repeatable and does not read variables outside its arguments", {
  run <- function(tables = toy_terms) {
    final_outline_governance(toy_outline, toy_profiles, params = params, term_tables = scout_term_tables(tables, NULL, NULL))
  }
  r1 <- run()
  expect_equal(nrow(r1$outline), 3L)
  expect_true(all(lengths(r1$outline$subthemes) >= 3L))
  assign("cluster_terms", mk_terms(1L, "decoy phrase"), envir = globalenv())
  expect_identical(run(), r1)
  rm("cluster_terms", envir = globalenv())
  expect_true(file.exists(file.path(run_folder, "01_scout", "csv", "SCOUT_Final_Outline_Governance_Summary.csv")))
})

test_that("name_all_themes takes the document tables as arguments", {
  expect_setequal(
    names(formals(name_all_themes)),
    c("cluster_of_doc", "doc_emb", "chunks_df", "chunk_embeddings",
      "transcript_files", "edge_doc_texts", "model", "params", "proper_words"))
})

# phrase_filler_share() makes one %in% call over the words of all phrases. The frozen per-phrase
# version (reference-filler-share.R) must give an identical vector.
test_that("the vectorised filler share equals the per-phrase version", {
  reference <- new.env(parent = environment())
  sys.source("reference-filler-share.R", envir = reference)
  stops <- c("the", "of", "and", "to", "a", "his")
  fillers <- c("head", "shook", "hours", "twenty")
  same <- function(terms) expect_identical(phrase_filler_share(terms, stops, fillers),
                                           reference$reference_filler_share(terms, stops, fillers))

  same(c("shook his head", "twenty four hours", "the of", "solar system", "of the", "head"))
  same(character(0))
  same(c("", NA, "the", "a b"))
  same("shook")
  # No filler words at all, and no stop words at all
  expect_identical(phrase_filler_share(c("solar system", "of the"), stops, character(0)), c(0, 0))
  expect_identical(phrase_filler_share("shook head", character(0), fillers), 1)

  set.seed(4172)
  vocab <- c(stops, fillers, paste0("w", 1:30))
  terms <- vapply(sample(1:5, 2000, replace = TRUE),
                  function(k) paste(sample(vocab, k, replace = TRUE), collapse = " "), "")
  same(terms)
})

test_that("cluster_log_odds treats intake authors as names, so a byline cannot name a theme", {
  set.seed(7)
  txt <- c(rep("The bell rang twice and Holmes stood up from the chair by the fire.", 6),
           rep("The flame of the candle burns brightly in the cold dry air tonight.", 6))
  chunks <- data.frame(chunk_text = txt, file_name = rep(c("Doyle_1891a.pdf", "Doyle_1891b.pdf", "Faraday_1861a.pdf",
                         "Faraday_1861b.pdf"), length.out = 12), cluster = rep(1:2, each = 6), stringsAsFactors = FALSE)
  emb <- matrix(rnorm(12 * 4), 12, 4)
  without <- cluster_log_odds(chunks, emb, stop_words = character(0))
  with <- cluster_log_odds(chunks, emb, stop_words = character(0), known_names = c("doyle", "arthur", "conan"))
  expect_false("doyle" %in% without$proper_words$word)
  expect_true(all(c("doyle", "arthur", "conan") %in% with$proper_words$word[with$proper_words$is_name]))
  expect_identical(without$proper_words$word[without$proper_words$is_name],
                   setdiff(with$proper_words$word[with$proper_words$is_name], c("doyle", "arthur", "conan")))
})
