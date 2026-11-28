# Choosing the number of themes from the PDF clustering itself.
#
# Needs R/document_clusters.R, R/partition_metrics.R (cosine_silhouette, unit_rows) and
# R/cluster_stability.R (cluster_stability, with_local_seed).
#
# For each k from k_min to k_max the PDFs are clustered (cluster_documents, which folds
# themes under min_docs PDFs into a neighbour) and the partition is scored by its mean
# resample adjusted Rand index (cluster_stability) and its cosine silhouette.
#   1. Only k whose clustering produces exactly k themes are eligible. A k that loses a
#      theme to the minimum-size fold is not a partition of k themes.
#   2. Among eligible k, those with mean resample ARI of at least ari_floor are kept and
#      the highest silhouette wins; a smaller k wins when silhouettes are within sil_margin.
#      If none reaches the floor, the eligible k with the highest ARI wins.
#   3. If no k is eligible (or the PDFs are too few for the range), `default` is returned
#      with tier "selection_failed".
# Optional theme-quality rule (doc_tokens and min_coherence both given, with stop_words, the
# words left out of the coherence vocabulary): the topic coherence
# of every cluster is scored (R/cluster_coherence.R), and a k whose least coherent cluster is
# below min_coherence is dropped from the stable k of step 2. If stable k exist but none
# reaches the floor, `default` is returned with tier "no_coherent_k". The floor is a sanity check, not a significance test: a random partition of the
# same sizes scores about -0.2 to -0.5.
# Scores describe the partition before the diffuse-theme merge in step 01, which happens
# later and depends on theme names, so a chosen k can still lose a theme there.
# The caller's random stream is left untouched.
#
# Returns list(chosen, tier, scores, reason). tier is "silhouette" (some eligible k reached
# the floor), "most_stable" (none did), "no_coherent_k" (coherence rule only) or "selection_failed". scores has one row per k
# tried: produced (themes after the fold), eligible, seed_ari, resample_ari, silhouette,
# smallest_theme (PDFs), min_coherence (NA unless the coherence rule is on), chosen and reason. When the selection failed, the row of `default`
# is marked chosen (a row with NA scores is added if default was not tried).
choose_num_themes <- function(doc_embeddings, k_min = 3, k_max = 8, default = 5, min_docs = 1,
                              ari_floor = 0.6, sil_margin = 0, base_seed = 1,
                              n_seeds = 3, n_resamples = 10, resample_fraction = 0.8,
                              doc_tokens = NULL, min_coherence = NULL, stop_words = NULL){
  use_coherence <- !is.null(doc_tokens) && !is.null(min_coherence)
  if(use_coherence && is.null(stop_words)) stop("choose_num_themes: the coherence rule needs stop_words.", call. = FALSE)
  n <- nrow(doc_embeddings)
  # The smallest theme must be able to reach min_docs, and k < n so that clustering happens.
  k_top <- min(k_max, n %/% max(min_docs, 1), n - 1L)
  failed <- function(reason, scores = NULL){
    if(is.null(scores)) scores <- data.frame(k = integer(), produced = integer(), eligible = logical(),
      seed_ari = numeric(), resample_ari = numeric(), silhouette = numeric(),
      smallest_theme = integer(), min_coherence = numeric(), chosen = logical(), reason = character(), stringsAsFactors = FALSE)
    if(!default %in% scores$k) scores <- rbind(scores, data.frame(k = as.integer(default), produced = NA_integer_,
      eligible = NA, seed_ari = NA_real_, resample_ari = NA_real_, silhouette = NA_real_,
      smallest_theme = NA_integer_, min_coherence = NA_real_, chosen = FALSE, reason = "", stringsAsFactors = FALSE))
    scores$chosen <- scores$k == default
    scores$reason[scores$chosen] <- paste("default used:", reason)
    list(chosen = default, tier = "selection_failed", scores = scores, reason = reason)
  }
  if(k_top < k_min) return(failed("too few PDFs for the range of k"))

  unit <- unit_rows(doc_embeddings)
  fits <- lapply(k_min:k_top, function(k) with_local_seed(base_seed, cluster_documents(doc_embeddings, k, min_docs)))
  coherence <- if(use_coherence) partition_coherence(doc_tokens, lapply(fits, `[[`, "cluster"), stop_words) else NULL
  scores <- do.call(rbind, lapply(seq_along(fits), function(i){
    k <- (k_min:k_top)[i]
    fit <- fits[[i]]
    sizes <- table(fit$cluster)
    stab <- cluster_stability(doc_embeddings, fit$cluster, k, min_docs, base_seed, n_seeds,
                              n_resamples, resample_fraction)$summary
    data.frame(k = k, produced = length(sizes), eligible = length(sizes) == k,
      seed_ari = stab$mean_ari[stab$kind == "seed"], resample_ari = stab$mean_ari[stab$kind == "resample"],
      silhouette = round(cosine_silhouette(unit, fit$cluster), 3),
      smallest_theme = as.integer(min(sizes)),
      min_coherence = if(use_coherence && any(!is.na(coherence[[i]]))) round(min(coherence[[i]], na.rm = TRUE), 3) else NA_real_,
      chosen = FALSE, reason = "", stringsAsFactors = FALSE)
  }))
  scores$reason[!scores$eligible] <- "produced fewer themes than k"
  eligible <- which(scores$eligible)
  if(!length(eligible)) return(failed("no k produced its own number of themes", scores))
  passing <- eligible[scores$resample_ari[eligible] >= ari_floor]
  scores$reason[setdiff(eligible, passing)] <- "resample ARI below the floor"
  if(use_coherence){
    coherent <- passing[!is.na(scores$min_coherence[passing]) & scores$min_coherence[passing] >= min_coherence]
    scores$reason[setdiff(passing, coherent)] <- "least coherent theme below the floor"
    if(length(passing) && !length(coherent)){
      # No stable k can be confirmed as coherent, so the choice is not overridden: the default stands.
      if(!default %in% scores$k) scores <- rbind(scores, data.frame(k = as.integer(default), produced = NA_integer_,
        eligible = NA, seed_ari = NA_real_, resample_ari = NA_real_, silhouette = NA_real_,
        smallest_theme = NA_integer_, min_coherence = NA_real_, chosen = FALSE, reason = "", stringsAsFactors = FALSE))
      scores$chosen <- scores$k == default
      scores$reason[scores$chosen] <- "default used: no stable k reached the coherence floor"
      return(list(chosen = default, tier = "no_coherent_k", scores = scores, reason = scores$reason[scores$chosen]))
    }
    passing <- coherent
  }
  if(length(passing)){
    sil <- ifelse(is.na(scores$silhouette[passing]), -Inf, scores$silhouette[passing])
    near <- passing[sil >= max(sil) - sil_margin]
    pick <- near[which.min(scores$k[near])]
    tier <- "silhouette"
    scores$reason[passing] <- "lower silhouette"
    scores$reason[pick] <- "highest silhouette among stable k"
  } else {
    pick <- eligible[which.max(scores$resample_ari[eligible])]
    tier <- "most_stable"
    scores$reason[pick] <- "no k reached the ARI floor; most stable"
  }
  scores$chosen[pick] <- TRUE
  rownames(scores) <- NULL
  list(chosen = scores$k[pick], tier = tier, scores = scores, reason = scores$reason[pick])
}
