# Frozen copy of the candidate-phrase word checks as they were before they were vectorised:
# one vapply over the phrases with four %in% calls each. test-scout-naming-pool.R sources it into its
# own environment and compares valid_candidate_words() with it. Do not edit: its point is to stay the
# original.

reference_valid_candidate_words <- function(w, stop_words, filler){
  vapply(w, function(t) all(nchar(t) >= 2) && any(!t %in% stop_words & nchar(t) >= 3) && !any(t %in% filler) && !anyDuplicated(t) &&
           (length(t) > 1 || !t %in% stop_words), logical(1))
}
