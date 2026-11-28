# Term filters used when naming clusters.

# FIXED CONVENTIONS of proper_noun_table().
PROPER_NOUN_MIN_MID <- 3                # times a candidate is capitalised away from a sentence start
PROPER_NOUN_MIN_SHARE_CAP <- 0.8        # share of its uses that are capitalised there
PROPER_NOUN_MAX_DOCS <- 2               # a name occurs in at most this many PDFs,
PROPER_NOUN_MAX_TOP_DOC_SHARE <- 0.6    #   or has this share of its uses in one PDF
PROPER_NOUN_MIN_TITLE_SHARE <- 0.15     # share of uses that follow a title
PROPER_NOUN_MIN_NEIGHBOUR_SHARE <- 0.4  # share of uses next to another capitalised word
PROPER_NOUN_TITLES <- c("mr", "mrs", "miss", "ms", "dr", "sir", "lady", "lord",
                        "captain", "colonel", "major", "general", "professor",
                        "doctor", "madame", "monsieur", "saint", "st", "king",
                        "queen", "prince", "princess", "uncle", "aunt")

# Words that behave like names. A word is a candidate when it is capitalised at least
# PROPER_NOUN_MIN_SHARE_CAP of the time away from sentence starts, at least
# PROPER_NOUN_MIN_MID times. A candidate is a name when it
#  - occurs in at most PROPER_NOUN_MAX_DOCS PDFs, or has at least PROPER_NOUN_MAX_TOP_DOC_SHARE
#    of its uses in one PDF (a person or place belongs to one or two texts); or
#  - follows a title (Mr, Dr, Captain, ...) at least PROPER_NOUN_MIN_TITLE_SHARE of the time; or
#  - sits next to another capitalised word in the same sentence ("Suzy Smith") at least
#    PROPER_NOUN_MIN_NEIGHBOUR_SHARE of the time.
# Candidates that are spread over PDFs and stand alone ("Martian", "Roman") are topical
# words and are kept. tokens needs columns word, sentence_start, capitalised, file_name,
# in text order. Returns the candidates with their statistics and a logical `is_name`.
proper_noun_table <- function(tokens){
  n <- nrow(tokens)
  empty <- data.frame(word = character(0), n_mid = integer(0), n_docs = integer(0),
                      share_cap = numeric(0), top_doc_share = numeric(0),
                      title_share = numeric(0), neighbour_share = numeric(0), is_name = logical(0))
  if(n == 0){ return(empty) }
  prev_word <- c(NA_character_, tokens$word[-n])
  prev_cap <- c(FALSE, tokens$capitalised[-n]) & !tokens$sentence_start
  next_cap <- c(tokens$capitalised[-1] & !tokens$sentence_start[-1], FALSE)
  after_title <- !is.na(prev_word) & prev_word %in% PROPER_NOUN_TITLES & !tokens$sentence_start
  neighbour <- prev_cap | next_cap
  keep <- !tokens$sentence_start
  if(!any(keep)){ return(empty) }
  d <- data.table::data.table(word = tokens$word[keep], file_name = tokens$file_name[keep],
                              cap = tokens$capitalised[keep], title = after_title[keep], nb = neighbour[keep])
  # One pass per statistic over all words; rows come out in sorted word order.
  per_doc <- d[, .N, by = .(word, file_name)][, .(n_docs = .N, top = max(N)), by = word]
  agg <- d[, .(n_mid = .N, cap = sum(cap), ti = sum(title), nb = sum(nb)), by = word]
  agg <- per_doc[agg, on = "word"]
  agg <- agg[order(match(word, sort(unique(d$word))))]
  tab <- data.frame(word = agg$word, n_mid = agg$n_mid, n_docs = agg$n_docs,
                    share_cap = agg$cap / agg$n_mid, top_doc_share = agg$top / agg$n_mid,
                    title_share = agg$ti / agg$n_mid, neighbour_share = agg$nb / agg$n_mid,
                    stringsAsFactors = FALSE)
  tab <- tab[tab$n_mid >= PROPER_NOUN_MIN_MID & tab$share_cap >= PROPER_NOUN_MIN_SHARE_CAP, , drop = FALSE]
  tab$is_name <- tab$n_docs <= PROPER_NOUN_MAX_DOCS | tab$top_doc_share >= PROPER_NOUN_MAX_TOP_DOC_SHARE |
    tab$title_share >= PROPER_NOUN_MIN_TITLE_SHARE | tab$neighbour_share >= PROPER_NOUN_MIN_NEIGHBOUR_SHARE
  rownames(tab) <- NULL
  tab
}

# A byline label ("Author:", "Edited by", "by") at the start of an author line is not part of the name.
strip_byline_label <- function(x){
  stringr::str_remove(x, stringr::regex(
    "^\\s*(authors?|(edited|translated|written|compiled|illustrated)\\s+by|editors?|translators?|by)\\b\\s*:?\\s*",
    ignore_case = TRUE))
}

# Name words of the authors that intake (step 00) identified: each first author's family name
# and, when an author line's last word is that family name ("Arthur Conan Doyle"), its other
# words. A byline sits once at the top of a document, so proper_noun_table(), which learns
# names from mid-document use, never sees it. Returns lower-case words of 3 or more letters;
# character(0) when the file is missing (a run that did not start from intake).
intake_author_words <- function(results_file){
  if(!file.exists(results_file)) return(character(0))
  r <- utils::read.csv(results_file, colClasses = "character", na.strings = "")
  if(!all(c("first_author", "author_evidence") %in% names(r))) return(character(0))
  split_words <- function(x){
    w <- stringr::str_remove(stringr::str_to_lower(stringr::str_extract_all(x, "\\p{L}[\\p{L}']*")[[1]]), "'s$")
    w
  }
  words <- character(0)
  for(i in seq_len(nrow(r))){
    family <- split_words(if(is.na(r$first_author[i])) "" else r$first_author[i])
    if(length(family) == 0) next
    words <- c(words, family)
    lines <- if(is.na(r$author_evidence[i])) character(0) else strsplit(r$author_evidence[i], "\\s*\\|\\s*")[[1]]
    for(l in lines){
      w <- split_words(strip_byline_label(l))
      if(length(w) > 1 && identical(utils::tail(w, 1), utils::tail(family, 1))) words <- c(words, w)
    }
  }
  words <- unique(words)
  words[nchar(words) >= 3]
}

# The proper-noun table with `known` words marked as names. Words the table lacks are added
# with no statistics (they are known from the metadata, not from the text).
add_known_names <- function(proper_table, known){
  known <- unique(known)
  if(length(known) == 0) return(proper_table)
  proper_table$is_name[proper_table$word %in% known] <- TRUE
  new <- setdiff(known, proper_table$word)
  if(length(new) == 0) return(proper_table)
  rbind(proper_table, data.frame(word = new, n_mid = NA_integer_, n_docs = NA_integer_, share_cap = NA_real_,
                                 top_doc_share = NA_real_, title_share = NA_real_, neighbour_share = NA_real_,
                                 is_name = TRUE, stringsAsFactors = FALSE))
}

# Capitalisation of the texts' words and word pairs, for spotting person names ("Andy Clark") and
# place or publisher names ("Oxford University Press"). A name is written capitalised wherever it
# occurs, and so is each of its words away from a sentence start; a Title Case heading ("Commander's
# Intent") is not a name because its words are lower case in running text. Returns
# list(words = word, n_mid, n_cap; pairs = pair, n_all, n_cap), all lower case keys.
capitalised_pair_table <- function(texts){
  tok <- stringr::str_extract_all(strip_web_and_transcriber(texts), "\\p{L}[\\p{L}']*|[.!?]")
  d <- data.table::data.table(chunk = rep(seq_along(tok), lengths(tok)), w = unlist(tok))
  d <- d[!is.na(w)]
  n <- nrow(d)
  empty <- list(words = data.table::data.table(word = character(0), n_mid = integer(0), n_cap = integer(0)),
                pairs = data.table::data.table(pair = character(0), n_all = integer(0), n_cap = integer(0)))
  if(n < 2) return(empty)
  is_punct <- d$w %in% c(".", "!", "?")
  prev_punct <- c(TRUE, is_punct[-n]) | c(TRUE, d$chunk[-1] != d$chunk[-n])
  cap <- grepl("^\\p{Lu}", d$w, perl = TRUE)
  words <- data.table::data.table(word = stringr::str_to_lower(d$w), cap = cap)[!is_punct & !prev_punct]
  words <- words[, .(n_mid = .N, n_cap = sum(cap)), by = word]
  keep <- !is_punct
  dd <- d[keep]; cc <- cap[keep]; m <- nrow(dd)
  same <- dd$chunk[-1] == dd$chunk[-m]
  pairs <- data.table::data.table(pair = stringr::str_to_lower(paste(dd$w[-m], dd$w[-1]))[same],
                                  cap = (cc[-m] & cc[-1])[same])
  list(words = words, pairs = pairs[, .(n_all = .N, n_cap = sum(cap)), by = pair])
}

# Share of a phrase's uses that are names, for each term of 2+ words: the lowest of its adjacent
# pairs' capitalised share and its words' mid-sentence capitalised share; 0 when a pair or a word
# was seen fewer than NAME_CAP_MIN_USES times. One word: 0.
phrase_capitalised_share <- function(terms, tbl){
  w <- stringr::str_split(terms, " ")
  one <- lengths(w) < 2
  pairs <- lapply(w, function(x) if(length(x) < 2) character(0) else paste(x[-length(x)], x[-1]))
  words <- lapply(w, function(x) if(length(x) < 2) character(0) else x)
  stat <- function(keys, tab, key, n, k){
    i <- match(keys, tab[[key]])
    seen <- !is.na(i) & tab[[n]][i] >= NAME_CAP_MIN_USES
    list(share = ifelse(seen, tab[[k]][i] / tab[[n]][i], 0), seen = seen)
  }
  sp <- stat(unlist(pairs), tbl$pairs, "pair", "n_all", "n_cap")
  sw <- stat(unlist(words), tbl$words, "word", "n_mid", "n_cap")
  gp <- rep(seq_along(w), lengths(pairs)); gw <- rep(seq_along(w), lengths(words))
  out <- numeric(length(w))
  lo_p <- tapply(sp$share, gp, min); ok_p <- tapply(sp$seen, gp, all)
  lo_w <- tapply(sw$share, gw, min); ok_w <- tapply(sw$seen, gw, all)
  id <- as.integer(names(lo_p))
  out[id] <- ifelse(ok_p & ok_w[names(lo_p)], pmin(lo_p, lo_w[names(lo_p)]), 0)
  out[one] <- 0
  out
}

# Share of a phrase's uses written capitalised, from its adjacent word pairs alone, for each term of 2+
# words: the lowest pair share; 0 when a pair was seen fewer than NAME_PAIR_CAP_MIN_USES times. Unlike
# phrase_capitalised_share() it ignores how each word is written elsewhere, so "Notre Dame" is a name
# although "dame" is also an ordinary word. Used only to keep names out of the fallback name choice.
phrase_pair_capitalised_share <- function(terms, tbl){
  w <- stringr::str_split(terms, " ")
  n_pairs <- pmax(lengths(w) - 1L, 0L)
  # One match() over every pair of every term: match() hashes the whole pair table on each call.
  pairs <- unlist(lapply(w, function(x) if(length(x) < 2) character(0) else paste(x[-length(x)], x[-1])), use.names = FALSE)
  i <- match(pairs, tbl$pairs$pair)
  n_all <- tbl$pairs$n_all[i]
  unseen <- is.na(i) | n_all < NAME_PAIR_CAP_MIN_USES
  share <- tbl$pairs$n_cap[i] / n_all
  g <- rep.int(seq_along(w), n_pairs)
  out <- numeric(length(w))
  if(length(g)){
    id <- sort(unique(g))
    out[id] <- ifelse(as.logical(tapply(unseen, g, any)), 0, as.numeric(tapply(share, g, min)))
  }
  out
}

# Removes web addresses (https://hbr.org/podcast/..., www.x.com, hbr.org/podcast) and
# transcriber's notes markers from text before terms are counted. A bracketed
# "[Transcriber's Note: ...]" goes whole; a bare "Transcriber's Notes" heading goes
# as a phrase. Used only for naming; the chunk text itself is unchanged.
strip_web_and_transcriber <- function(x){
  tld <- "(?:org|com|net|edu|gov|io|info|co\\.uk|html?)"
  x <- gsub("(?i)\\[\\s*transcriber[^\\]]*\\]", " ", x, perl = TRUE)
  x <- gsub("(?i)transcriber(?:'|\u2019)?s?\\s+notes?\\s*:?", " ", x, perl = TRUE)
  x <- gsub("(?i)(?:https?://|www\\.)\\S+", " ", x, perl = TRUE)
  x <- gsub(paste0("(?i)\\b[a-z0-9-]+(?:\\.[a-z0-9-]+)*\\.", tld, "\\b(?:/\\S*)?"), " ", x, perl = TRUE)
  x
}
