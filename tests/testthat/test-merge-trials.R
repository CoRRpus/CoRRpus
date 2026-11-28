suppressPackageStartupMessages(library(dplyr))

# A small corpus in four themes: three with phrases of their own and one of PDFs that share nothing,
# so its name falls back to words and it is tried inside a neighbour.
merge_fixture <- function(){
  cfg <- flatten_step_config(pipeline_defaults(), "01", "pipeline_defaults()")
  cfg$stop_words_file <- pkg_file(cfg$stop_words_file)
  params <- resolve_scout_params(check_scout_settings(cfg[SCOUT_SETTINGS]), get = function(key) cfg[[key]])
  set.seed(3917)
  topics <- list(
    harbour = c("lighthouse keeper", "grey sea", "fishing boats", "harbour wall", "salt wind"),
    glacier = c("glacial retreat", "ice sheet", "meltwater stream", "moraine deposits", "polar summer"),
    orchard = c("apple orchard", "fruit pickers", "cider press", "harvest festival", "ripe pears"))
  files <- c(paste0("harbour", 1:4), paste0("glacier", 1:3), paste0("orchard", 1:3), paste0("odd", 1:2))
  topic_of <- c(rep(1:3, c(4, 3, 3)), 4L, 4L)
  filler <- c("the", "and", "was", "near", "with", "over")
  odd_words <- lapply(1:2, function(i) paste0(sample(letters, 40, TRUE), sample(letters, 40, TRUE), "ex", i))
  text_for <- function(f, t) vapply(1:3, function(k){
    if(t <= 3) paste(c(sample(topics[[t]], 5, TRUE), sample(filler, 6, TRUE), sample(topics[[t]], 4, TRUE)), collapse = " ")
    else paste(sample(c(odd_words[[as.integer(sub("odd", "", f))]], filler), 14, TRUE), collapse = " ")
  }, "")
  chunks_df <- tibble::tibble(file_name = rep(files, each = 3), chunk_text = unlist(Map(text_for, files, topic_of)))
  dim <- 8L
  centre <- diag(dim)[1:3, ]
  chunk_embeddings <- do.call(rbind, lapply(seq_len(nrow(chunks_df)), function(i){
    t <- topic_of[match(chunks_df$file_name[i], files)]
    v <- if(t <= 3) centre[t, ] + stats::rnorm(dim, sd = 0.15) else stats::rnorm(dim)
    v / sqrt(sum(v^2))
  }))
  by_file <- rowsum(chunk_embeddings, chunks_df$file_name)[files, ]
  doc_emb <- by_file / sqrt(rowSums(by_file^2))
  list(params = params, chunks_df = chunks_df, chunk_embeddings = chunk_embeddings, doc_emb = doc_emb,
       cluster_of_doc = stats::setNames(topic_of, files))
}

# Stand-in embedder: the same text always gives the same vector.
fake_encode <- function(texts, ...){
  t(vapply(texts, function(s){
    v <- c(sum(utf8ToInt(s)) %% 7, nchar(s) %% 5, sum(utf8ToInt(s)) %% 3, 1, nchar(s) %% 2, 0.5, 2, 1)
    v / sqrt(sum(v^2))
  }, numeric(8)))
}

name_fixture <- function(fx, params){
  name_all_themes(fx$cluster_of_doc, doc_emb = fx$doc_emb, chunks_df = fx$chunks_df, chunk_embeddings = fx$chunk_embeddings,
                  transcript_files = character(0), edge_doc_texts = NULL, model = NULL, params = params)
}

merge_fixture_args <- function(fx, themes, params)
  list(themes, fx$doc_emb, fx$chunks_df, fx$chunk_embeddings, character(0), NULL, NULL, params)

# What a run reads from a merge result: the timings differ every run.
merge_result <- function(m){
  m$trial_timings <- lapply(m$trial_timings, function(t) t[c("absorbed_documents", "accepted")])
  m
}

test_that("naming_text_item builds once, reuses, and rebuilds when the text or the extra key changes", {
  chunks <- tibble::tibble(file_name = c("a", "b"), chunk_text = c("one two", "three four"))
  cache <- scout_naming_text_cache()
  built <- 0L
  build <- function(){ built <<- built + 1L; built }
  expect_identical(naming_text_item(cache, "x", chunks, NULL, build), 1L)
  expect_identical(naming_text_item(cache, "x", chunks, NULL, build), 1L)
  expect_identical(naming_text_item(cache, "x", chunks, "k", build), 2L)
  expect_identical(naming_text_item(cache, "x", chunks, "k", build), 2L)
  changed <- chunks; changed$chunk_text[2] <- "five"
  expect_identical(naming_text_item(cache, "x", changed, "k", build), 3L)
  expect_identical(naming_text_item(NULL, "x", chunks, NULL, build), 4L)
  expect_identical(built, 4L)
})

test_that("the cached n-gram table equals the plain one for any clustering of the same text", {
  fx <- merge_fixture()
  cache <- scout_naming_text_cache()
  for(map in list(fx$cluster_of_doc, replace(fx$cluster_of_doc, fx$cluster_of_doc == 4L, 1L))){
    chunks <- fx$chunks_df |> mutate(cluster = unname(map[file_name]))
    expect_identical(name_ngram_table(chunks, cache), name_ngram_table(chunks))
  }
})

test_that("a cached naming pass equals an uncached one, and so does a second pass on the cache", {
  testthat::local_mocked_bindings(scout_encode_texts = fake_encode)
  fx <- merge_fixture()
  plain <- name_fixture(fx, fx$params)
  p <- fx$params; p$naming_text_cache <- scout_naming_text_cache()
  first <- name_fixture(fx, p)
  second <- name_fixture(fx, p)
  expect_identical(first, plain)
  expect_identical(second, plain)
  expect_setequal(ls(p$naming_text_cache), c("ngram_table", "stop_word_spread", "frag_words", "cap_tab", "acronyms"))
})

test_that("merge_diffuse_themes with the default rule equals the frozen version, cached or not", {
  testthat::local_mocked_bindings(scout_encode_texts = fake_encode)
  reference <- new.env(parent = environment(merge_diffuse_themes))
  sys.source("reference-merge-trials.R", envir = reference)
  fx <- merge_fixture()
  themes <- name_fixture(fx, fx$params)
  old <- do.call(reference$reference_merge_diffuse_themes, merge_fixture_args(fx, themes, fx$params))
  expect_gt(length(old$merge_log), 0)
  expect_identical(merge_result(do.call(merge_diffuse_themes, merge_fixture_args(fx, themes, fx$params))), merge_result(old))
  p <- fx$params; p$naming_text_cache <- scout_naming_text_cache()
  expect_identical(merge_result(do.call(merge_diffuse_themes, merge_fixture_args(fx, themes, p))), merge_result(old))
})

test_that("a forced accept keeps the first trial, and equals the frozen version that ran log-odds on every trial", {
  testthat::local_mocked_bindings(scout_encode_texts = fake_encode)
  reference <- new.env(parent = environment(merge_diffuse_themes))
  sys.source("reference-merge-trials.R", envir = reference)
  fx <- merge_fixture()
  themes <- name_fixture(fx, fx$params)
  always <- function(merged, absorbed_share) TRUE
  args <- function(p, rule) c(merge_fixture_args(fx, themes, p), list(accept_rule = rule))
  plain <- do.call(merge_diffuse_themes, args(fx$params, always))
  p <- fx$params; p$naming_text_cache <- scout_naming_text_cache()
  cached <- do.call(merge_diffuse_themes, args(p, always))
  expect_true(plain$merge_log[[1]]$accepted)
  expect_lt(length(unique(plain$themes$cluster_of_doc)), length(unique(themes$cluster_of_doc)))
  expect_false(is.null(plain$themes$naming$terms))
  expect_identical(merge_result(plain), merge_result(do.call(reference$reference_merge_diffuse_themes, args(fx$params, always))))
  expect_identical(merge_result(cached), merge_result(plain))
  # A rule that stays stateful across trials (the fixture has one diffuse theme, so one merge).
  fresh_two <- function() local({ n <- 0L; function(merged, absorbed_share){ n <<- n + 1L; n <= 2L } })
  two <- do.call(merge_diffuse_themes, args(fx$params, fresh_two()))
  expect_identical(merge_result(two), merge_result(do.call(reference$reference_merge_diffuse_themes, args(fx$params, fresh_two()))))
  expect_gte(sum(vapply(two$merge_log, function(l) l$accepted, logical(1))), 1L)
  never <- do.call(merge_diffuse_themes, args(fx$params, function(m, s) FALSE))
  expect_false(any(vapply(never$merge_log, function(l) l$accepted, logical(1))))
  expect_identical(never$themes$cluster_of_doc, themes$cluster_of_doc)
})

test_that("a naming pass given the proper-noun words skips the log-odds terms, and add_log_odds restores them", {
  testthat::local_mocked_bindings(scout_encode_texts = fake_encode)
  fx <- merge_fixture()
  full <- name_fixture(fx, fx$params)
  words <- full$naming$proper_words$word[full$naming$proper_words$is_name]
  trial_map <- replace(fx$cluster_of_doc, fx$cluster_of_doc == 4L, 1L)
  args <- function(...) list(trial_map, doc_emb = fx$doc_emb, chunks_df = fx$chunks_df, chunk_embeddings = fx$chunk_embeddings,
                             transcript_files = character(0), edge_doc_texts = NULL, model = NULL, params = fx$params, ...)
  whole <- do.call(name_all_themes, args())
  lean <- do.call(name_all_themes, args(proper_words = words))
  expect_null(lean$naming$terms)
  expect_identical(lean$naming$names, whole$naming$names)
  expect_identical(
    add_log_odds(lean, fx$chunk_embeddings, character(0), fx$params, words),
    whole)
  expect_error(add_log_odds(lean, fx$chunk_embeddings, character(0), fx$params, c(words, "zzzzword")), "proper-noun words changed")
})
