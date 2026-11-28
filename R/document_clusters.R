# Document-level theme clustering. The document is the unit: each PDF is one
# point (the mean of its chunk embeddings), the PDFs are clustered, and every
# chunk inherits its PDF's cluster. Chunks are then only evidence.

# FIXED CONVENTIONS: k-means restarts and iteration cap, used by every k-means in the pipeline
# (theme clustering, its stability checks and the facet splits).
KMEANS_NSTART <- 10L
KMEANS_ITER_MAX <- 100L

# One unit-length row per PDF: the mean of its chunk embeddings.
# Rows are named by file and sorted by file name.
document_embeddings <- function(chunk_embeddings, file_names){
  files <- sort(unique(file_names))
  m <- t(vapply(files, function(f){
    colMeans(chunk_embeddings[file_names == f, , drop = FALSE])
  }, numeric(ncol(chunk_embeddings))))
  norms <- sqrt(rowSums(m^2))
  m <- m / ifelse(norms == 0, 1, norms)
  rownames(m) <- files
  m
}

# Folds every cluster with fewer than min_docs PDFs into the nearest other cluster
# (cosine to the other cluster centres), smallest first, recomputing the centres after
# each fold. Clusters are renumbered 1..k. Returns the cluster of each PDF, the unit
# centres and a data frame of the folded PDFs (file, from, to; ids before renumbering).
fold_small_clusters <- function(doc_embeddings, cluster, min_docs = 2){
  cluster <- as.integer(cluster)
  centres <- function(ids){
    m <- t(vapply(ids, function(g) colMeans(doc_embeddings[cluster == g, , drop = FALSE]),
                  numeric(ncol(doc_embeddings))))
    m / pmax(sqrt(rowSums(m^2)), .Machine$double.eps)
  }
  folded <- data.frame(file = character(0), from = integer(0), to = integer(0), stringsAsFactors = FALSE)
  repeat {
    ids <- sort(unique(cluster))
    sizes <- tabulate(match(cluster, ids), length(ids))
    if(length(ids) < 2 || min(sizes) >= min_docs){ break }
    small <- ids[which.min(sizes)]
    rest <- setdiff(ids, small)
    sim <- cosine_similarity_matrix(doc_embeddings[cluster == small, , drop = FALSE], centres(rest))
    target <- rest[max.col(matrix(sim, ncol = length(rest)), ties.method = "first")]
    folded <- rbind(folded, data.frame(file = rownames(doc_embeddings)[cluster == small],
                                       from = small, to = target, stringsAsFactors = FALSE))
    cluster[cluster == small] <- target
  }
  ids <- sort(unique(cluster))
  list(cluster = stats::setNames(match(cluster, ids), rownames(doc_embeddings)),
       centers = centres(ids), folded = folded)
}

# k-means on the PDF embeddings, then clusters under min_docs PDFs are folded into
# their nearest neighbour (fold_small_clusters), so the result can have fewer than k
# clusters. With k at or above the number of PDFs each PDF is its own cluster and
# nothing is folded. Returns the cluster of each PDF (named by file), the cluster
# centres and the folded PDFs. The caller sets the seed.
cluster_documents <- function(doc_embeddings, k, min_docs = 1){
  if(k >= nrow(doc_embeddings)){
    return(list(cluster = stats::setNames(seq_len(nrow(doc_embeddings)), rownames(doc_embeddings)),
                centers = doc_embeddings,
                folded = data.frame(file = character(0), from = integer(0), to = integer(0), stringsAsFactors = FALSE)))
  }
  fit <- stats::kmeans(doc_embeddings, centers = k, nstart = KMEANS_NSTART, iter.max = KMEANS_ITER_MAX)
  fold_small_clusters(doc_embeddings, fit$cluster, min_docs)
}

# The cluster centre each chunk is closest to (cosine). Used for the share of a
# PDF's chunks that lean toward each theme, which gives the secondary themes.
nearest_centre <- function(chunk_embeddings, centers){
  max.col(cosine_similarity_matrix(chunk_embeddings, centers), ties.method = "first")
}
