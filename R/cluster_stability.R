# Stability of the document clusters across seeds and resamples.
#
# The reported partition is compared with partitions made by the same procedure
# (cluster_documents) under other seeds, and under other seeds on a random subset of the
# PDFs. Agreement is the adjusted Rand index (adjusted_rand, R/partition_metrics.R); on a
# subset it is computed on the PDFs that were drawn. Per PDF, `cohesion` is how often it
# is clustered with the PDFs it shares a theme with, over the resamples where both were drawn.
# The caller's random stream is left untouched.
#
# With `final` (the theme of each PDF after the diffuse-theme merges, named by file), the
# comparison is made on the final themes: each re-made cluster is given the final theme most
# of its PDFs belong to (a merge applied to the re-made partition by overlap), and agreement and
# cohesion are measured against `final`. Without it, `cluster` is compared as it stands.

with_local_seed <- function(seed, expr){
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if(had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if(had) assign(".Random.seed", old, envir = globalenv()) else if(exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()))
  set.seed(seed)
  force(expr)
}

# cluster: the reported cluster of each PDF, named by file (rows of doc_embeddings).
# Seeds are base_seed + 1..n_seeds; resample i uses base_seed + 1000 + i.
# Returns list(summary, documents): summary has one row per kind (seed, resample) with
# n, mean_ari, min_ari and share_identical; documents has file_name, cluster, cohesion,
# nearest_other_cluster and nearest_other_share (how often the PDF is clustered with
# the members of that other cluster).
cluster_stability <- function(doc_embeddings, cluster, k, min_docs = 1, base_seed = 1,
                              n_seeds = 10, n_resamples = 50, resample_fraction = 0.8,
                              final = NULL){
  files <- rownames(doc_embeddings)
  if(!is.null(final)) cluster <- final
  cluster <- cluster[files]
  n <- length(files)
  redo <- function(rows){
    cl <- cluster_documents(doc_embeddings[rows, , drop = FALSE], k, min_docs)$cluster
    if(is.null(final)) return(cl)
    coarsen_to_final(unname(cl), unname(final[files[rows]]))
  }
  by_seed <- vapply(seq_len(n_seeds), function(i){
    adjusted_rand(cluster, with_local_seed(base_seed + i, redo(seq_len(n))))
  }, numeric(1))

  together <- matrix(0, n, n)
  drawn <- matrix(0, n, n)
  by_resample <- vapply(seq_len(n_resamples), function(i){
    rows <- with_local_seed(base_seed + 1000 + i, {
      keep <- sort(sample.int(n, max(2L, round(resample_fraction * n))))
      list(keep = keep, cl = redo(keep))
    })
    cl <- unname(rows$cl); keep <- rows$keep
    same <- outer(cl, cl, "==")
    together[keep, keep] <<- together[keep, keep] + same
    drawn[keep, keep] <<- drawn[keep, keep] + 1
    adjusted_rand(cluster[keep], cl)
  }, numeric(1))
  rate <- ifelse(drawn > 0, together / drawn, NA_real_)

  docs <- do.call(rbind, lapply(seq_len(n), function(i){
    mates <- which(cluster == cluster[i] & seq_len(n) != i)
    others <- setdiff(sort(unique(cluster)), cluster[i])
    leak <- vapply(others, function(g) mean(rate[i, cluster == g], na.rm = TRUE), numeric(1))
    data.frame(
      file_name = files[i], cluster = unname(cluster[i]),
      cohesion = if(length(mates)) round(mean(rate[i, mates], na.rm = TRUE), 3) else NA_real_,
      nearest_other_cluster = if(length(others)) others[which.max(leak)] else NA_integer_,
      nearest_other_share = if(length(others)) round(max(leak), 3) else NA_real_,
      stringsAsFactors = FALSE)
  }))
  rownames(docs) <- NULL
  summarise <- function(kind, x) data.frame(
    kind = kind, n = length(x), mean_ari = round(mean(x), 3), min_ari = round(min(x), 3),
    share_identical = round(mean(x > 1 - 1e-9), 3), stringsAsFactors = FALSE)
  list(summary = rbind(summarise("seed", by_seed), summarise("resample", by_resample)),
       documents = docs)
}

# Gives each cluster of `cl` the value of `f` that most of its members have (ties: the one
# met first). Returns a vector of the type of `f`, one value per element of `cl`.
coarsen_to_final <- function(cl, f){
  lab <- lapply(split(f, cl), function(x){
    u <- unique(x)
    u[which.max(tabulate(match(x, u)))]
  })
  unlist(lab[as.character(cl)], use.names = FALSE)
}
