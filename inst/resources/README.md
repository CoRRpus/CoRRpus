# resources

`english_words.txt`: 21,361 lower-case words of three or more letters, one per line, sorted. It is the alphabetic whole-word part of the `all-mpnet-base-v2` tokenizer vocabulary (the BERT uncased WordPiece vocabulary, Apache License 2.0), with subword pieces (`##...`), digits, punctuation and one- and two-letter entries removed. `restore_dropped_ligatures()` (`R/text_repair.R`) uses it as the test of whether a repaired word is a real word. It is a limited list: common words are covered, rarer inflections are not, so a damaged word that is not in the list is left as extracted.
