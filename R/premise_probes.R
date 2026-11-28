# Premise probes: an optional second view of a corpus. Each probe is one plain
# sentence stating a premise (for example "A person travels through time").
# A PDF's score for a probe is the mean of its top-k chunk similarities to that
# sentence, so a PDF that treats the premise anywhere scores high even when most
# of its text does not. This is separate from the cluster themes.

# Reads a probe file: a YAML list of entries with `id` and `text`.
read_premise_probes <- function(path){
  entries <- yaml::read_yaml(path)$probes
  probes <- data.frame(
    probe_id = vapply(entries, function(e) as.character(e$id), character(1)),
    text = vapply(entries, function(e) as.character(e$text), character(1)),
    stringsAsFactors = FALSE
  )
  if(anyDuplicated(probes$probe_id)){ stop("Duplicate probe ids in ", path) }
  probes
}

# Scores every PDF on every probe.
# chunk_embeddings: one row per chunk of chunks_df; probe_embeddings: one row per probe.
# Returns one row per file_name x probe: score, z (standardised across PDFs, 0 when
# fewer than 3 PDFs or no spread), rank (1 = highest score) and, where z >= 1, the
# text of the best-matching chunk.
# FIXED CONVENTIONS of score_premise_probes().
PREMISE_PROBE_MIN_PDFS_FOR_Z <- 3L   # fewer PDFs get z = 0
PREMISE_PROBE_REPORT_Z <- 1          # the best chunk is reported from this z
PREMISE_PROBE_EXCERPT_CHARS <- 300L  # characters of the reported chunk

score_premise_probes <- function(chunks_df, chunk_embeddings, probes, probe_embeddings, top_k = 3){
  sim <- cosine_similarity_matrix(chunk_embeddings, probe_embeddings)
  files <- unique(chunks_df$file_name)
  rows <- lapply(seq_len(nrow(probes)), function(j){
    per_file <- lapply(files, function(f){
      idx <- which(chunks_df$file_name == f)
      s <- sim[idx, j]
      ord <- order(s, decreasing = TRUE)
      list(score = mean(s[ord[seq_len(min(top_k, length(ord)))]]), best = idx[ord[1]])
    })
    out <- data.frame(
      file_name = files,
      probe_id = probes$probe_id[j],
      score = vapply(per_file, `[[`, numeric(1), "score"),
      stringsAsFactors = FALSE
    )
    sd_score <- stats::sd(out$score)
    out$z <- if(length(files) >= PREMISE_PROBE_MIN_PDFS_FOR_Z && is.finite(sd_score) && sd_score > 0) (out$score - mean(out$score)) / sd_score else 0
    out$rank <- rank(-out$score, ties.method = "min")
    out$best_chunk <- ifelse(
      out$z >= PREMISE_PROBE_REPORT_Z,
      substr(gsub("\\s+", " ", chunks_df$chunk_text[vapply(per_file, `[[`, numeric(1), "best")]), 1, PREMISE_PROBE_EXCERPT_CHARS),
      ""
    )
    out
  })
  do.call(rbind, rows)
}
