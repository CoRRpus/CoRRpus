source_r("utils.R")
source_r("premise_probes.R")

test_that("score_premise_probes ranks the file holding the matching chunk first", {
  chunks <- data.frame(
    file_name = c("a", "a", "b", "b", "c", "c"),
    chunk_text = paste("chunk", 1:6),
    stringsAsFactors = FALSE
  )
  emb <- rbind(c(1, 0), c(0, 1), c(0.2, 1), c(0.1, 1), c(0, 1), c(0.3, 1))
  probes <- data.frame(probe_id = c("x", "y"), text = c("x", "y"), stringsAsFactors = FALSE)
  out <- score_premise_probes(chunks, emb, probes, rbind(c(1, 0), c(0, 1)), top_k = 1)
  x <- out[out$probe_id == "x", ]
  expect_equal(x$file_name[x$rank == 1], "a")
  expect_equal(nrow(out), 6)
  expect_equal(mean(x$z), 0, tolerance = 1e-9)
  expect_true(all(out$best_chunk[out$z < 1] == ""))
})

test_that("z is 0 with fewer than 3 files", {
  chunks <- data.frame(file_name = c("a", "b"), chunk_text = c("p", "q"), stringsAsFactors = FALSE)
  out <- score_premise_probes(chunks, rbind(c(1, 0), c(0, 1)),
    data.frame(probe_id = "x", text = "x"), rbind(c(1, 0)), top_k = 1)
  expect_equal(out$z, c(0, 0))
})

test_that("read_premise_probes reads the shipped library with unique ids", {
  probe_file <- pkg_file("probes", "generic_premises.yaml")
  skip_if_not(nzchar(probe_file) && file.exists(probe_file))
  p <- read_premise_probes(probe_file)
  expect_gt(nrow(p), 10)
  expect_false(anyDuplicated(p$probe_id) > 0)
})
