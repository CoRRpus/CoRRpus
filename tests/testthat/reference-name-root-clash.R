# Frozen copy of name_root_clash() and same_name_root() as they were before they were vectorised
# word_root_key() was computed again for every (term word, used word) pair.
# test-name-roots.R sources it into its own environment and compares the vectorised name_root_clash()
# with it. Do not edit: its point is to stay the original. It uses word_root_key() and the NAME_ROOT_*
# constants of the package.

reference_same_name_root <- function(a, b, stem_rules = list()){
  ka <- word_root_key(a, stem_rules); kb <- word_root_key(b, stem_rules)
  if(ka == kb) return(TRUE)
  n <- min(nchar(ka), nchar(kb))
  k <- 0L
  while(k < n && substr(ka, k + 1L, k + 1L) == substr(kb, k + 1L, k + 1L)) k <- k + 1L
  k >= NAME_ROOT_MIN_PREFIX && k >= NAME_ROOT_MIN_SHARE * n
}

reference_name_root_clash <- function(term, used, params){
  used <- unique(stringr::str_remove(used, "'s$"))
  vapply(stringr::str_split(term, " "), function(t) any(vapply(stringr::str_remove(t, "'s$"), function(a) any(vapply(used, function(b) reference_same_name_root(a, b, params$scout_stem_rules), logical(1))), logical(1))), logical(1))
}
