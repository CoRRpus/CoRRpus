# Frozen copy of the per-phrase filler share as it was before it was vectorised: one
# split word vector and two %in% calls per phrase. test-scout-functions.R sources it into its own
# environment and compares phrase_filler_share() with it. Do not edit: its point is to stay the
# original.

reference_filler_share <- function(unique_terms, stop_words_vec, filler_words){
  vapply(stringr::str_split(unique_terms, " "), function(w){
    w <- w[!w %in% stop_words_vec]
    if(length(w) == 0){ 0 } else { mean(w %in% filler_words) }
  }, numeric(1))
}
