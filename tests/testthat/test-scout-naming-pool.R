toy_chunks <- function(){
  txt <- c(
    "the old lighthouse keeper watched the grey sea and the old lighthouse light",
    "grey sea fog covered the harbour while the lighthouse keeper slept",
    "a quiet harbour town where fishing boats return at dusk",
    "fishing boats and nets hung drying along the quiet harbour wall",
    "the lighthouse keeper wrote letters about the grey sea",
    "dusk settled over the harbour town and the fishing boats")
  tibble::tibble(file_name = rep(c("a.pdf", "b.pdf", "c.pdf"), each = 2),
                 cluster = rep(c(1L, 1L, 2L), each = 2), chunk_text = txt)
}

# The count the pool used before the pool change.
pool_counts_uniqueN <- function(ng, docs_in){
  pc <- ng[, .(docs = data.table::uniqueN(file_name)), by = .(cluster, term)]
  pc[, floor_docs := pmin(pmax(NAME_MIN_DOCS, ceiling(NAME_MIN_DOCS_SHARE * as.integer(docs_in[as.character(cluster)]))), as.integer(docs_in[as.character(cluster)]))]
  list(per_cluster = pc, pool = pc[docs >= floor_docs])
}

test_that("name_ngram_table has no repeated (file, term) row and one cluster per file", {
  chunks <- toy_chunks()
  ng <- name_ngram_table(chunks)
  expect_gt(nrow(ng), 0)
  expect_false(anyDuplicated(ng, by = c("file_name", "cluster", "term")) > 0)
  expect_false(anyDuplicated(ng, by = c("file_name", "term")) > 0)
  expect_true(all(ng[, data.table::uniqueN(cluster), by = file_name]$V1 == 1L))
})

test_that("candidate_pool_counts matches the uniqueN count, including its types", {
  set.seed(5821)
  vocab <- c("harbour", "grey", "sea", "boats", "dusk", "keeper", "light", "fog", "nets", "wall", "town", "letters")
  files <- paste0("f", 1:12, ".pdf")
  cl <- setNames(rep(1:3, length.out = 12), files)
  chunks <- tibble::tibble(file_name = rep(files, each = 3), chunk_text = vapply(seq_len(36), function(i) paste(sample(vocab, 14, replace = TRUE), collapse = " "), ""))
  chunks$cluster <- unname(cl[chunks$file_name])
  for(ck in list(toy_chunks(), chunks)){
    docs_in <- table(dplyr::distinct(ck, file_name, cluster)$cluster)
    ng <- name_ngram_table(ck)
    expect_identical(candidate_pool_counts(ng, docs_in), pool_counts_uniqueN(ng, docs_in))
  }
})

test_that("candidate_pool_counts counts one per PDF however often a term repeats in it", {
  ng <- data.table::data.table(file_name = c("a.pdf", "b.pdf", "c.pdf"), cluster = c(1L, 1L, 2L), term = c("sea", "sea", "sea"))
  out <- candidate_pool_counts(ng, table(c(1L, 1L, 2L)))
  expect_equal(out$per_cluster[order(cluster)]$docs, c(2L, 1L))
})

# valid_candidate_words() makes one %in% call over the words of all phrases. The frozen per-phrase
# version (reference-term-filter.R) must give an identical vector.
test_that("the vectorised candidate word checks equal the per-phrase version", {
  reference <- new.env(parent = environment())
  sys.source("reference-term-filter.R", envir = reference)
  stops <- c("the", "of", "and", "to", "a", "his", "was")
  fillers <- c("head", "hours")
  same <- function(terms, stop_words = stops, filler = fillers){
    w <- stringr::str_split(terms, " ")
    expect_identical(valid_candidate_words(w, stop_words, filler), reference$reference_valid_candidate_words(w, stop_words, filler))
  }

  same(c("solar system", "the", "the of", "of the sea", "a b", "x y z", "head", "shook his head",
         "very very", "sea sea gull", "to be", "was", "it", "sea", "", "us"))
  same(character(0))
  same("sea", character(0), character(0))
  same(c("sea gull", "the sea"), character(0), "sea")

  set.seed(5312)
  vocab <- c(stops, fillers, "x", "ab", paste0("w", 1:25), "sea", "harbour")
  terms <- vapply(sample(1:4, 3000, replace = TRUE),
                  function(k) paste(sample(vocab, k, replace = TRUE), collapse = " "), "")
  same(terms)
})


test_that("end_word_factor gives function words the fixed factor and other stop words their spread", {
  spread <- c(among = 0.9, culture = 0.7, of = 0.0)
  stop_words <- c("among", "culture", "of")
  expect_equal(unname(end_word_factor(c("among", "of", "culture", "rocks"), stop_words, spread)),
               c(NAME_FUNCTION_EDGE_FACTOR, NAME_FUNCTION_EDGE_FACTOR, 0.7, 1))
})

test_that("function_word_factor penalises a personal pronoun anywhere in a phrase", {
  f <- function(...) function_word_factor(stringr::str_split(c(...), " "))
  expect_equal(f("doctor he remarked"), NAME_PRONOUN_FACTOR)
  expect_equal(f("her husband"), NAME_PRONOUN_FACTOR)
  expect_equal(f("state of mind", "lunar landing", "space"), c(1, 1, 1))
})

test_that("function_word_phrase flags function-word edges and pronouns, not inner function words", {
  w <- stringr::str_split(c("among the rocks", "the darkness", "darkness and", "doctor he remarked", "state of mind", "lunar landing", "space"), " ")
  expect_equal(function_word_phrase(w), c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
})

test_that("the fallback never names a theme with a function-word phrase, even when it is the only candidate", {
  wide <- list(terms = c("the darkness", "few moments"), k = c(2L, 2L), pair_cap = c(0, 0), function_phrase = c(TRUE, FALSE),
               sim_all = matrix(c(0.4, 0.2, 0.1, 0.1), 2, dimnames = list(NULL, c("1", "2"))), pen = c(0.1, 0.5),
               docs_in = table(c(1, 1, 2)), occurs = data.table::data.table(cluster = 1L, term = c("the darkness", "few moments"), docs = c(2L, 1L)))
  p <- data.table::data.table(term = character(), list = character())
  expect_equal(fallback_phrase_name(p, wide, 1L, list())$term, "few moments")
  wide$function_phrase <- c(TRUE, TRUE)
  expect_null(fallback_phrase_name(p, wide, 1L, list()))
})

test_that("title_case capitalises a small first word", {
  expect_equal(title_case(c("few moments", "state of mind")), c("Few Moments", "State of Mind"))
})

test_that("corpus_acronyms finds words written in capitals and restore_acronyms capitalises them in a name", {
  texts <- c(rep("The AI model and the AI agent met. Tell us what US officials think of us.", 3), "AI AI")
  acr <- corpus_acronyms(texts)
  expect_true("ai" %in% acr)
  expect_false(any(c("us", "the", "of") %in% acr))
  expect_equal(restore_acronyms(c("Ai Interaction", "Ai's Capabilities", "Aim Higher"), acr), c("AI Interaction", "AI's Capabilities", "Aim Higher"))
  expect_equal(restore_acronyms("Ai Interaction", character(0)), "Ai Interaction")
  expect_equal(corpus_acronyms(character(0)), character(0))
})
