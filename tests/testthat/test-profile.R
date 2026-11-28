source_r("defaults.R")
source_r("profile.R")

base <- list(
  course = list(a = list("x", "y"), b = list("z")),
  step_07_quotes = list(quote = list(p = list("1"), q = list("2"))),
  themes = list()
)

test_that("a profile setting replaces the whole value", {
  m <- merge_profile(base, list(course = list(a = list("only"))))
  expect_identical(m$course$a, list("only"))
  expect_identical(m$course$b, base$course$b)
})

test_that("quote settings are replaced one by one", {
  m <- merge_profile(base, list(step_07_quotes = list(quote = list(p = list("new")))))
  expect_identical(m$step_07_quotes$quote$p, list("new"))
  expect_identical(m$step_07_quotes$quote$q, base$step_07_quotes$quote$q)
})

test_that("a profile can empty a list", {
  m <- merge_profile(base, list(course = list(a = list())))
  expect_identical(m$course$a, list())
})

test_that("unknown blocks and settings stop", {
  expect_error(merge_profile(base, list(nope = list(a = 1))), "not a block")
  expect_error(merge_profile(base, list(course = list(typo = 1))), "does not exist")
  expect_error(merge_profile(base, list(step_07_quotes = list(quote = list(typo = 1)))), "does not exist")
})

test_that("the written config applies overlays in order", {
  p1 <- tempfile(fileext = ".yaml"); p2 <- tempfile(fileext = ".yaml"); out <- tempfile(fileext = ".yaml")
  writeLines(c("themes:", "  Soil:", "    keywords: [peat]", "course:", "  scout_artifact_stoplist: [one]"), p1)
  writeLines(c("course:", "  scout_artifact_stoplist: [two]"), p2)
  write_run_config(out, user_config = p1, profile = p2)
  got <- yaml::read_yaml(out)
  expect_identical(got$course$scout_artifact_stoplist, "two")
  expect_identical(names(got$themes), "Soil")
})

test_that("a config written from the defaults reads back identical to them", {
  out <- tempfile(fileext = ".yaml")
  write_run_config(out, user_config = NULL)
  expect_identical(yaml::read_yaml(out), pipeline_defaults())
})

test_that("a top-level overlay key must exist", {
  expect_error(merge_profile(pipeline_defaults(), list(themes_reviwed = "final")), "not a block")
})

test_that("the example quote patterns file is a valid profile, and running_head_patterns ships empty", {
  shipped <- pipeline_defaults()
  expect_length(shipped$step_07_quotes$quote$running_head_patterns, 0L)
  ex <- yaml::read_yaml(pkg_file("profiles", "example_quote_patterns.yaml"))
  m <- merge_profile(shipped, ex)
  expect_length(m$step_07_quotes$quote$running_head_patterns, 2L)
})

test_that("read_profile takes NULL, a path or a list", {
  f <- tempfile(fileext = ".yaml")
  writeLines(c("course:", "  scout_artifact_stoplist: [one]"), f)
  expect_identical(read_profile(NULL), list())
  expect_identical(read_profile(character()), list())
  expect_identical(read_profile(f), list(course = list(scout_artifact_stoplist = "one")))
  expect_identical(read_profile(list(a = 1)), list(a = 1))
  writeLines(character(), f)
  expect_identical(read_profile(f), list())
  expect_error(read_profile(file.path(tempdir(), "no_such_profile.yaml")), "Profile not found")
  expect_error(read_profile(1), "path or a named list")
  expect_error(check_profile_path(file.path(tempdir(), "no_such_profile.yaml")), "Profile not found")
})

test_that("the neutral profile resolves to the defaults", {
  want <- pipeline_defaults()
  expect_identical(resolve_config(user_config = NULL), want)
  expect_identical(resolve_config(profile = list(), user_config = NULL), want)
})

test_that("a list profile resolves like the same YAML file", {
  f <- tempfile(fileext = ".yaml"); out_f <- tempfile(fileext = ".yaml"); out_l <- tempfile(fileext = ".yaml")
  writeLines(c("themes:", "  Soil:", "    keywords: [peat]", "course:", "  scout_artifact_stoplist: [one]",
               "step_07_quotes:", "  quote:", "    running_head_patterns: [a, b]"), f)
  prof <- yaml::read_yaml(f)
  expect_identical(resolve_config(f, NULL), resolve_config(prof, NULL))
  write_run_config(out_f, profile = f, user_config = NULL)
  write_run_config(out_l, profile = prof, user_config = NULL)
  expect_identical(yaml::read_yaml(out_f), yaml::read_yaml(out_l))
  expect_match(readLines(out_f)[1], "with .*\\.yaml applied")
  expect_match(readLines(out_l)[1], "with \\(list\\) applied")
})

test_that("the profile is applied after the user config", {
  u <- list(course = list(scout_artifact_stoplist = list("user")), themes = list(Soil = list(keywords = list("peat"))))
  p <- list(course = list(scout_artifact_stoplist = list("profile")))
  got <- resolve_config(p, u)
  expect_identical(got$course$scout_artifact_stoplist, list("profile"))
  expect_identical(names(got$themes), "Soil")
  expect_error(resolve_config(list(course = list(typo = 1)), NULL), "does not exist")
  expect_error(resolve_config(NULL, list(course = list(typo = 1))), "does not exist")
})

test_that("backfill_config adds only the settings the profile names and the config lacks", {
  shipped <- pipeline_defaults()
  cfg <- shipped
  cfg$course$scout_artifact_stoplist <- NULL
  cfg$step_07_quotes$quote$running_head_patterns <- NULL
  cfg$shared$publisher_phrases <- list("kept")
  prof <- list(course = list(scout_artifact_stoplist = list("x")),
               step_07_quotes = list(quote = list(running_head_patterns = list("y"))),
               shared = list(publisher_phrases = list("z")))
  got <- backfill_config(cfg, prof)
  expect_identical(got$course$scout_artifact_stoplist, shipped$course$scout_artifact_stoplist)
  expect_identical(got$step_07_quotes$quote$running_head_patterns,
                   shipped$step_07_quotes$quote$running_head_patterns)
  expect_identical(got$shared$publisher_phrases, list("kept"))
  expect_identical(backfill_config(cfg, list()), cfg)
})

test_that("a profile's themes list replaces the default as a whole", {
  five <- list(A = list(description = "a", keywords = list("x")), B = list(description = "b"))
  m <- merge_profile(pipeline_defaults(), list(themes = five))
  expect_identical(names(m$themes), c("A", "B"))
  again <- merge_profile(m, list(themes = list(C = list(description = "c"))))
  expect_identical(names(again$themes), "C")
  expect_identical(length(merge_profile(m, list(themes = list()))$themes), 0L)
  # backfill_config leaves the themes list alone
  expect_identical(backfill_config(pipeline_defaults(), list(themes = five))$themes, pipeline_defaults()$themes)
})

test_that("themes and files are settings of the resolved config", {
  expect_true("files" %in% names(resolve_config(NULL, user_config = NULL)))
  f <- list(list(file = "a.pdf", year = 2001L))
  expect_identical(merge_profile(pipeline_defaults(), list(files = f))$files, f)
  expect_identical(merge_profile(pipeline_defaults(), list(files = list()))$files, list())
  expect_true("themes" %in% names(resolve_config(NULL, user_config = NULL)))
  expect_length(resolve_config(NULL, user_config = NULL)$themes, 0L)
})

test_that("a shipped profile is found by name, by file name and by shipped path", {
  by_name <- read_profile("example_quote_patterns")
  expect_gt(length(by_name), 0L)
  expect_identical(read_profile("example_quote_patterns.yaml"), by_name)
  expect_identical(read_profile("profiles/example_quote_patterns.yaml"), by_name)
  expect_error(read_profile("no_such_profile"), "Profile not found")
})
