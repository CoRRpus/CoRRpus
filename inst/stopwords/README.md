# stopwords

`stopwords.txt`: the stop words used by step 01 (keyphrases, label terms) and step 08 (label terms). One entry per line, lower case, no blank lines, no duplicates, sorted. Most entries are single words. A few are multi-word publisher phrases (for example `thousand oaks ca`); they are kept as one entry each and match only a whole phrase.

Both steps read the file through `load_stop_words()` (`R/stop_words.R`), so they always use the same list. The setting `stop_words_file` (in `shared:`) names the file. A course adds its own words with `extra_stop_words` (in `course:`); those are added to the file's words, not substituted for them.

Contents of this version: the tidytext stop words (728 words from the snowball, onix and SMART lexicons, as shipped in the tidytext package), plus the generic publisher, page-furniture and organisation words that were the shipped `scout_boilerplate_stop_words` and `scout_custom_stop_words` defaults.

Sources of this version (3,826 entries). The file is the union of three lists:
- The stage 1 list (787 entries): the tidytext stop words plus the generic publisher, page-furniture and organisation words described above.
- A 2025 general-purpose English stop-word list supplied by the project owner (1,467 entries as received), reduced to 1,448 entries. Fourteen typos and corrupt entries were removed (for example `ableabout`, `thorugh`, `herse”`), plus the single letters `c`, `r`, `x`, `y` and the abbreviation `ai`, which are kept as content tokens. Every other word of that list is kept, including common nouns and adjectives such as `world`, `research`, `group`, `information` and `man`, and words such as `us`, `think`, `work` and `good` that earlier trimming had put back. 
- The 3,000 most frequent words of the google-10000-english list (`google-10000-english-no-swears.txt`, ranked most frequent first) that were not already in the file (2,316 words), added so the file can serve as the gate on which words may name a theme. The ranked list itself is no longer shipped. The word `ai` is not added (it stays a content token).

The list is deliberately aggressive: it removes everyday and some topical words from keyphrases, labels and the coherence vocabulary. A course that needs one of these words as content removes the line in its own copy of the file and points `stop_words_file` at that copy.
