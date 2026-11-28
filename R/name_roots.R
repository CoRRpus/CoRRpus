# Variants of one word inside a theme name (organizations, organization, organizational).

# Applies each rule's regex `pattern` -> `replacement` to x, in order.
apply_replacement_rules <- function(x, rules){
  for(rule in rules){
    x <- stringr::str_replace_all(x, rule$pattern, rule$replacement)
  }
  x
}

# TUNING: two words also count as one root when they share at least NAME_ROOT_MIN_PREFIX
# leading letters and the shared part covers at least NAME_ROOT_MIN_SHARE of the shorter word.
# Fixed, not settings: sweeps of 4 to 8 and 0.6 to 0.9 changed no name on the test corpora,
# and no value separates true variants from false ones (community/communication and
# organized/organization both share 0.78 of the shorter word).
NAME_ROOT_MIN_PREFIX <- 6L
NAME_ROOT_MIN_SHARE <- 0.8

# Root form of a single word for spotting variants of one word (singular and plural, and the
# scout_stem_rules pairs such as leader and leadership).
word_root_key <- function(x, stem_rules = list()){
  x <- tolower(stringr::str_squish(as.character(x)))
  x <- apply_replacement_rules(x, stem_rules)
  x <- stringr::str_replace(x, "(?<=.{3})ies$", "y")
  x <- stringr::str_replace(x, "(?<=.{2})(ss|x|ch|sh)es$", "\\1")
  stringr::str_replace(x, "(?<=.{3})(?<!s)s$", "")
}

# TRUE where two root keys (word_root_key() results) are variants of one root: equal, or a long
# enough shared leading stretch (organization and organizational). Vectorised over ka and kb.
root_keys_match <- function(ka, kb){
  same <- ka == kb
  n <- pmin(nchar(ka), nchar(kb))
  # A shared stretch of NAME_ROOT_MIN_PREFIX letters needs those letters equal, so only such pairs
  # are measured.
  close <- which(!same & n >= NAME_ROOT_MIN_PREFIX &
                   substr(ka, 1L, NAME_ROOT_MIN_PREFIX) == substr(kb, 1L, NAME_ROOT_MIN_PREFIX))
  ka <- rep_len(ka, length(same)); kb <- rep_len(kb, length(same))
  for(i in close){
    k <- NAME_ROOT_MIN_PREFIX
    while(k < n[i] && substr(ka[i], k + 1L, k + 1L) == substr(kb[i], k + 1L, k + 1L)) k <- k + 1L
    same[i] <- k >= NAME_ROOT_MIN_SHARE * n[i]
  }
  same
}

# TRUE when two words are variants of one root: the same root key, or a long enough shared
# leading stretch (organization and organizational).
same_name_root <- function(a, b, stem_rules = list()){
  root_keys_match(word_root_key(a, stem_rules), word_root_key(b, stem_rules))
}

# TRUE for each term that has a word sharing a root with one of `used` (crew, crews; commander's, commanders).
# The root key is computed once per distinct word, not once per pair.
name_root_clash <- function(term, used, params){
  stem_rules <- params$scout_stem_rules
  used <- unique(stringr::str_remove(used, "'s$"))
  words <- stringr::str_split(term, " ")
  group <- rep.int(seq_along(words), lengths(words))
  word <- stringr::str_remove(unlist(words, use.names = FALSE), "'s$")
  distinct_words <- unique(word)
  word_key <- word_root_key(distinct_words, stem_rules)
  clash <- logical(length(distinct_words))
  for(used_key in word_root_key(used, stem_rules)) clash <- clash | root_keys_match(word_key, used_key)
  tabulate(group[clash[match(word, distinct_words)]], nbins = length(words)) > 0
}

# Keeps the first word of each root, in order. A theme name never repeats a root.
drop_repeated_roots <- function(words, stem_rules = list()){
  keep <- character(0)
  for(w in words) if(!any(vapply(keep, same_name_root, logical(1), b = w, stem_rules = stem_rules))) keep <- c(keep, w)
  keep
}
