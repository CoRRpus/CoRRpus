source_r("name_roots.R")

stems <- list(list(pattern = "leadership", replacement = "leader"))

test_that("plurals and stem rules give one root key", {
  expect_equal(word_root_key("Organizations"), word_root_key("organization"))
  expect_equal(word_root_key("Studies"), word_root_key("study"))
  expect_equal(word_root_key("leadership", stems), word_root_key("leader", stems))
})

test_that("long shared leading stretches count as one root", {
  expect_true(same_name_root("organization", "organizational"))
  expect_true(same_name_root("organizations", "organizational"))
  expect_true(same_name_root("operations", "operational"))
})

test_that("known limits of the rule stay as documented", {
  # Not merged: community/communication and organized/organization share 7 of 9 letters (0.78).
  expect_false(same_name_root("community", "communication"))
  expect_false(same_name_root("organized", "organization"))
  # Merged although they are different words: 7 of 8 letters, and 6 of 6 letters.
  expect_true(same_name_root("information", "informal"))
  expect_true(same_name_root("prince", "princess"))
})

test_that("unrelated and short words stay separate", {
  expect_false(same_name_root("moon", "mountain"))
  expect_false(same_name_root("shuttle", "shutdown"))
  expect_false(same_name_root("act", "action"))
})

test_that("drop_repeated_roots keeps the first word of each root, in order", {
  expect_equal(drop_repeated_roots(c("organizations", "success", "organization", "organizational", "strategic")),
               c("organizations", "success", "strategic"))
  expect_equal(drop_repeated_roots(character(0)), character(0))
  expect_equal(drop_repeated_roots(c("leader", "leadership"), stems), "leader")
})

# name_root_clash() computes each word's root key once. The frozen per-pair version
# (reference-name-root-clash.R) must give the same answer.
test_that("the vectorised name_root_clash equals the per-pair version", {
  reference <- new.env(parent = environment())
  sys.source("reference-name-root-clash.R", envir = reference)
  same <- function(term, used, rules = stems){
    params <- list(scout_stem_rules = rules)
    expect_identical(name_root_clash(term, used, params), reference$reference_name_root_clash(term, used, params))
  }

  terms <- c("organization", "organizational leaders", "operations", "crews", "commander's", "the",
             "prince", "information", "community", "communication", "leadership", "study", "")
  used <- c("organizations", "operational", "crew", "commanders", "princess", "informal", "leader", "studies")
  same(terms, used)
  same(terms, character(0))
  same(character(0), used)
  same("organizational", "organization")
  same(terms, c("commander's", "organized"), list())
  same(c("community", "communication"), c("communication", "organization"))

  set.seed(3053)
  syll <- c("organ", "ize", "ation", "al", "oper", "ate", "ions", "lead", "er", "ship", "com", "mun", "ity", "s", "ies", "es")
  make <- function(n) vapply(seq_len(n), function(i) paste(
    vapply(sample(1:3, sample(1:3, 1), replace = TRUE), function(k) paste(sample(syll, k, replace = TRUE), collapse = ""), ""),
    collapse = " "), "")
  same(make(300), make(12))
  same(make(300), make(12), list())
})

