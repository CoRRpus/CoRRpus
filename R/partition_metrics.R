# Partition helpers shared by the k choice, the stability report and step 08: the adjusted Rand
# index between two labelings, the cosine silhouette of a labeling and unit-length rows.

# Adjusted Rand index between two labelings.
adjusted_rand <- function(a, b){
  n <- length(a)
  if(n < 2){ return(1) }
  tab <- table(a, b)
  pairs <- function(x) sum(choose(x, 2))
  sum_ij <- pairs(tab)
  sum_a <- pairs(rowSums(tab))
  sum_b <- pairs(colSums(tab))
  expected <- sum_a * sum_b / choose(n, 2)
  upper <- (sum_a + sum_b) / 2
  if(upper == expected){ return(1) }
  (sum_ij - expected) / (upper - expected)
}

# Mean silhouette of a labeling, on cosine distance of unit-length rows.
cosine_silhouette <- function(emb, cl){
  if(length(unique(cl)) < 2){ return(NA_real_) }
  d <- 1 - tcrossprod(emb)
  s <- vapply(seq_along(cl), function(i){
    own <- cl == cl[i]
    if(sum(own) < 2){ return(0) }
    a <- sum(d[i, own]) / (sum(own) - 1)
    b <- min(vapply(setdiff(unique(cl), cl[i]), function(g) mean(d[i, cl == g]), numeric(1)))
    (b - a) / max(a, b)
  }, numeric(1))
  mean(s)
}

unit_rows <- function(emb){
  norms <- sqrt(rowSums(emb^2))
  emb / ifelse(norms == 0, 1, norms)
}
