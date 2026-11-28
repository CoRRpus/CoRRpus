test_that("run_pipeline rejects unknown steps and incomplete or mixed arguments", {
  expect_error(run_pipeline(output_dir = tempdir(), steps = c("01", "05")), "Unknown step")
  expect_error(run_pipeline(), "output_dir")
  expect_error(run_pipeline(output_dir = tempdir(), themes = list(a = "x")), "belong to intake")
  expect_error(run_pipeline(run = tempdir(), profile = list()), "already has its input and config")
  expect_error(run_pipeline(run = file.path(tempdir(), "no_such_run")), "Run folder not found")
})

test_that("new_run_folder writes a config whose embedding cache is under cache_dir", {
  out <- withr::local_tempdir()
  cache <- file.path(withr::local_tempdir(), "shared")
  run <- new_run_folder(file.path(out, "runs"), profile = NULL, config = NULL, cache_dir = cache)
  expect_true(dir.exists(file.path(run, "logs")))
  cfg <- yaml::read_yaml(file.path(run, "config", "execution_config.yaml"))
  expected <- file.path(normalizePath(cache, mustWork = FALSE), "embeddings")
  expect_identical(cfg$step_01_scout$scout_embedding_cache_dir, expected)
  expect_identical(cfg$step_07_quotes$quote_embedding_cache_dir, expected)
  expect_identical(cfg$step_08_verify$verify_embedding_cache_dir, expected)
})

test_that("cache_dir = NULL keeps the settings' own relative cache path", {
  run <- new_run_folder(file.path(withr::local_tempdir(), "runs"), NULL, NULL, cache_dir = NULL)
  cfg <- yaml::read_yaml(file.path(run, "config", "execution_config.yaml"))
  expect_identical(cfg$step_01_scout$scout_embedding_cache_dir, "cache/embeddings")
})

test_that("get_cfg reads the config that load_run_config stored, not a global", {
  run <- withr::local_tempdir()
  dir.create(file.path(run, "config"))
  write_run_config(file.path(run, "config", "execution_config.yaml"), user_config = NULL)
  withr::local_envvar(QRP_RUN_DIR = run)
  rm(list = intersect("config", ls(.cfg_state)), envir = .cfg_state)
  expect_error(get_cfg("seed"), "No run config is loaded")
  load_run_config("01")
  expect_identical(get_cfg("seed"), pipeline_defaults()$shared$seed)
})

test_that("a failing step is reported, logged in the run folder, and QRP_RUN_DIR is restored", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  out <- withr::local_tempdir()
  run <- new_run_folder(out, NULL, NULL, cache_dir = NULL)
  before <- Sys.getenv("QRP_RUN_DIR", unset = NA)
  cwd_files <- list.files(getwd(), all.files = TRUE, recursive = TRUE)

  # Step 04 stops: no step 01 output exists in this run folder.
  expect_error(suppressMessages(run_pipeline(run = run, steps = "04")), "Step 04 failed")

  expect_identical(Sys.getenv("QRP_RUN_DIR", unset = NA), before)
  info <- yaml::read_yaml(file.path(run, "run_info.yaml"))
  expect_match(info$steps[["04"]]$status, "^failed")
  expect_match(paste(readLines(file.path(run, "logs", "04_console.log")), collapse = "\n"), "SCOUT Config Missing")
  expect_match(paste(readLines(file.path(run, "alert.md")), collapse = "\n"), "hard stop")
  expect_identical(list.files(getwd(), all.files = TRUE, recursive = TRUE), cwd_files)
})

test_that("an installed copy (no git checkout) records the commit as null, not .na.character", {
  expect_null(git_commit(NULL))
  expect_null(git_dirty(NULL))
  not_a_repo <- withr::local_tempdir()
  expect_null(git_commit(not_a_repo))
  f <- withr::local_tempfile(fileext = ".yaml")
  yaml::write_yaml(list(git_commit = git_commit(NULL), git_uncommitted_changes = git_dirty(NULL)), f)
  txt <- readLines(f)
  expect_false(any(grepl("na.character", txt, fixed = TRUE)))
  expect_equal(txt, c("git_commit: ~", "git_uncommitted_changes: ~"))
})
