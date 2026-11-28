# Frozen copy of merge_diffuse_themes(): every trial runs the log-odds terms, as it did before the
# change. The current function must return the same result for the default rule and for a forced
# accept. Sourced into an environment whose parent has the package functions (name_all_themes() and
# the helpers it calls).
reference_merge_diffuse_themes <- function(themes, doc_emb, chunks_df, chunk_embeddings, transcript_files, edge_doc_texts, model, params, accept_rule = NULL){
  merge_log <- list()
  trial_timings <- list()
  tried <- character(0)
  while(isTRUE(params$scout_merge_diffuse_themes) && length(unique(themes$cluster_of_doc)) > MIN_THEMES_AFTER_MERGE){
    nm <- themes$naming$names
    docs_n <- table(themes$cluster_of_doc)
    diffuse <- nm$cluster[is.na(nm$source) | nm$source != "phrase"]
    diffuse <- diffuse[order(docs_n[as.character(diffuse)])]
    key_of <- function(g) paste(sort(names(themes$cluster_of_doc)[themes$cluster_of_doc == g]), collapse = "|")
    diffuse <- diffuse[!vapply(diffuse, key_of, character(1)) %in% tried]
    if(length(diffuse) == 0){ break }
    d <- diffuse[1]
    tried <- c(tried, key_of(d))
    sim <- as.numeric(cosine_similarity_matrix(themes$centers[d, , drop = FALSE], themes$centers)[1, ])
    sim[d] <- -Inf
    absorbed_files <- names(themes$cluster_of_doc)[themes$cluster_of_doc == d]
    for(target in utils::head(order(sim, decreasing = TRUE), params$scout_merge_neighbours)){
      trial_map <- themes$cluster_of_doc
      trial_map[trial_map == d] <- target
      timing_take()
      t_trial <- proc.time()[["elapsed"]]
      trial <- name_all_themes(trial_map, doc_emb = doc_emb, chunks_df = chunks_df, chunk_embeddings = chunk_embeddings, transcript_files = transcript_files, edge_doc_texts = edge_doc_texts, model = model, params = params)
      naming_seconds <- proc.time()[["elapsed"]] - t_trial
      naming_parts <- timing_take()
      t_cover <- proc.time()[["elapsed"]]
      merged_id <- trial$cluster_of_doc[names(themes$cluster_of_doc)[themes$cluster_of_doc == target][1]]
      merged <- trial$naming$names[trial$naming$names$cluster == merged_id, ]
      # The phrase must be used by the absorbed PDFs too, or the target theme's own phrase
      # would pass the test on its own.
      absorbed_share <- NA_real_
      if(identical(merged$source, "phrase") && params$scout_phrase_semantic_coverage){
        # Semantic coverage of the absorbed PDFs, against the PDFs outside them.
        sc <- phrase_doc_scores(chunk_embeddings, scout_encode_texts(stringr::str_to_lower(merged$label), params = params, model = model),
                                chunks_df$file_name, params$scout_phrase_semantic_top_chunks)
        absorbed_share <- unname(semantic_coverage(sc, rownames(sc) %in% absorbed_files, SCOUT_PHRASE_SEMANTIC_QUANTILE)["TRUE", 1])
      } else if(identical(merged$source, "phrase")){
        txt <- chunks_df %>% filter(file_name %in% absorbed_files) %>%
          group_by(file_name) %>%
          summarise(text = stringr::str_squish(stringr::str_replace_all(stringr::str_to_lower(paste(strip_web_and_transcriber(chunk_text), collapse = " ")), "[^a-z0-9' ]", " ")), .groups = "drop")
        absorbed_share <- mean(stringr::str_detect(txt$text, stringr::fixed(stringr::str_to_lower(merged$label))))
      }
      coverage_seconds <- proc.time()[["elapsed"]] - t_cover
      accepted <- if(is.null(accept_rule)) identical(merged$source, "phrase") && absorbed_share >= params$scout_theme_name_min_coverage else isTRUE(accept_rule(merged, absorbed_share))
      trial_timings[[length(trial_timings) + 1L]] <- list(
        absorbed_documents = as.integer(docs_n[as.character(d)]), accepted = accepted,
        naming_seconds = round(naming_seconds, 2), coverage_seconds = round(coverage_seconds, 2),
        total_seconds = round(naming_seconds + coverage_seconds, 2), naming_parts = naming_parts)
      merge_log[[length(merge_log) + 1L]] <- tibble::tibble(
        absorbed_theme = nm$label[nm$cluster == d], into_theme = nm$label[nm$cluster == target],
        absorbed_documents = as.integer(docs_n[as.character(d)]), into_documents = as.integer(docs_n[as.character(target)]),
        centre_similarity = round(sim[target], 3), merged_name = merged$label,
        absorbed_share_using_name = round(absorbed_share, 3), accepted = accepted,
        reason = if(accepted) "merged theme earns a phrase name the absorbed PDFs use" else if(is.na(absorbed_share)) "merged theme still has no phrase name" else "the phrase is not used by enough of the absorbed PDFs"
      )
      if(accepted){ themes <- trial; tried <- character(0); break }
    }
  }
  list(themes = themes, merge_log = merge_log, trial_timings = trial_timings)
}
