# ============================================================
# R/defaults.R
# pipeline_defaults(): every setting of the pipeline with its shipped value
# and its documentation. This is the single source of defaults.
#
# How it is used
#   - run_pipeline() writes runs/<run_id>/config/execution_config.yaml from
#     this list with pipeline_config.yaml (if present) and the profile file
#     applied on top (write_run_config() in R/profile.R).
#   - load_run_config() builds each step's settings as: course + shared + the
#     step block + the top-level themes and files. A key may appear in only one of these
#     places for a given step; a duplicate stops the run.
#   - A key missing from a run's copy is filled from this list, with a warning
#     (the effective-config log shows it as shipped_default). A key missing
#     here as well stops the step.
#   - TUNING sections change results when edited; PLUMBING sections do not.
#
# Contents
#   0. themes:          researcher-supplied themes (empty: step 01 discovers them)
#   1. course:          settings tied to the course or corpus (read by 01 and 08)
#   2. shared:          settings with the same value in every step
#   3. step_01_scout:   step 01, corpus orientation
#   4. step_04_files:   step 04, input checks (R, no tuning settings)
#   5. step_06_map:     step 06, reading map
#   6. step_07_quotes:  step 07, quote extraction
#   7. step_08_verify:  step 08, independent cluster check
#   8. files:           corrections to the file list (empty: inferred from the file names)
#
# The random seed is one value (shared: seed). OCR thresholds, worker counts
# and figure sizes keep the values each step used before this list existed.
# ============================================================

# Files shipped in inst/ (stopwords/, resources/, profiles/). pkg_file() finds one whether the
# code runs as an installed or loaded package or is sourced from a clone's project root.
# shipped_path() keeps a path that exists as given (a user's own file, relative to the
# working directory) and otherwise looks for it among the shipped files.
pkg_file <- function(...){
  rel <- file.path(...)
  if(isNamespaceLoaded("CoRRpus")){
    p <- system.file(rel, package = "CoRRpus")
    if(nzchar(p)) return(p)
  }
  local <- file.path("inst", rel)
  if(file.exists(local)) return(local)
  system.file(rel, package = "CoRRpus")
}

shipped_path <- function(path){
  if(!is.character(path) || length(path) != 1L || file.exists(path)) return(path)
  shipped <- pkg_file(path)
  if(nzchar(shipped)) shipped else path
}

#' The shipped settings of the pipeline
#'
#' Every setting with its neutral default, in blocks: `themes`, `course`,
#' `shared`, `step_01_scout`, `step_04_files`, `step_06_map`, `step_07_quotes`,
#' `step_08_verify` and `files`. This is the single source of defaults; a profile
#' or a settings file (`config` in [run_pipeline()]) replaces individual settings (see [merge_profile()]).
#' Each setting is described in a comment beside its value in `R/defaults.R`.
#'
#' @return A named list of blocks.
#' @examples
#' defaults <- pipeline_defaults()
#' names(defaults)
#' defaults$step_01_scout$scout_num_themes_max
#' @export
pipeline_defaults <- function(){
  list(
  # ============================================================
  # 0. THEMES
  # themes: the researcher's own themes, a named list. Each name holds a
  # description: (one string) and keywords: (a list of strings), both optional
  # but recommended; 2 to 8 themes. Empty (the default): step 01
  # discovers the themes from the corpus (discovery mode). Non-empty: step 01
  # scores the readings against these themes (supplied mode; the evidence gates
  # are scout_supplied_* in step_01_scout), and steps 06 and 07 use the
  # resulting assignments. The full launcher writes this key from --themes=FILE
  # or from its prompt. A profile or pipeline_config.yaml replaces it as a
  # whole.
  # ============================================================
  themes = structure(list(), names = character()),

  # ============================================================
  # 1. COURSE SPECIFIC TUNING
  # Word lists that keep publisher names, boilerplate and organisation names
  # out of theme and cluster labels. Steps 01 and 08 both read them.
  # ============================================================
  course = list(
    # Stop words this course adds to the shared list in stopwords/stopwords.txt
    # (shared: stop_words_file): names and terms that are noise in this corpus
    # only, for example the organisations in its readings. Steps 01 and 08 both
    # add them to the file's words. Empty by default; a profile
    # (read_profile()) can supply them.
    extra_stop_words = list(),
    scout_artifact_stoplist = list(),
    scout_org_entity_patterns = c(
      "\\bdepartment\\b",
      "\\bagency\\b",
      "\\boffice\\b",
      "\\bbureau\\b",
      "\\bcenter(s)?\\b",
      "\\binstitute\\b",
      "\\buniversity\\b",
      "\\bschool\\b",
      "\\bcollege\\b",
      "\\bcommittee\\b",
      "\\bboard\\b",
      "\\bstaff\\b",
      "\\bchief(s)?\\b",
      "\\bchairman\\b",
      "\\binitiative\\b",
      "\\bfoundation\\b",
      "\\bpress\\b",
      "\\breview\\b",
      "\\bjournal\\b",
      "\\bpublisher\\b",
      "\\bpublication\\b",
      "\\blicen[cs]e\\b",
      "\\bcreative commons\\b",
      "\\bnational bureau\\b",
      "\\bthousand oaks\\b",
      "\\boaks ca\\b"
    ),

    # ----------------------------------------------------------
    # Theme and subtheme rules (read by step 01). Empty lists mean no course bias.
    # ----------------------------------------------------------
    # Regexes (case-insensitive) for source and author names that make a subtheme label weak.
    scout_weak_label_source_patterns = list(),
    # Regexes for source and role names rejected as subthemes (matched against normalized text).
    scout_source_artifact_patterns = list(),
    # Regexes (lower-case text) for phrases that can never become a theme or
    # subtheme. Any match in either list rejects the phrase; the two lists are
    # combined. This list is generic: publisher boilerplate, copyright text,
    # institution types, methods wording. It can be reused across courses.
    scout_bad_candidate_patterns = c(
      "^department of",
      "united states",
      "business school press",
      "permission of the",
      "permission of the authors",
      "all rights reserved",
      "copyright",
      "printed in",
      "school of",
      "college of",
      "institute for",
      "center for",
      "case study method",
      "case study approach",
      "research methodology",
      "literature review",
      "article review",
      "et al",
      "permission",
      "book chapter",
      "teaching case",
      "learning objective"
    ),
    # Course-specific rejects: organisations, course readings and authors that
    # appear in one course's PDFs. Empty by default; a profile
    # (read_profile()) can supply it.
    scout_course_bad_candidate_patterns = list(),
    # Keywords that classify each PDF into a document type (the most frequent
    # type wins; "General" if none occur). The types and keywords are also
    # written as reading_types in the draft codebook. Empty by default (every
    # document is "General"); a profile (read_profile()) can supply one.
    scout_document_type_lexicon = structure(list(), names = character()),
    # Tone keyword lists (course-specific). A PDF gets the tone with the most
    # keyword hits ("Neutral" if none); on a tie the earlier tone wins. Empty by
    # default (every document is "Neutral"); a profile (read_profile()) can supply them.
    scout_tone_keywords = structure(list(), names = character()),

    # ----------------------------------------------------------
    # Word and label normalization rules (step 01)
    # ----------------------------------------------------------
    # Regex rewrites (in order) applied before comparing labels, so that related
    # forms count as the same word (Meta Leader and Meta Leadership).
    scout_stem_rules = list(),
    # Main-theme names (normalized) treated as weak, in addition to the built-in
    # placeholders.
    scout_weak_main_theme_keys = list(),
    # Regex rewrites (in order) used when comparing subtheme labels. Empty:
    # hyphens, slashes and plural endings are already normalized in code.
    scout_subtheme_key_simple_replacements = list(),
    scout_subtheme_key_replacements = list()
  ),

  # ============================================================
  # 2. SHARED SETTINGS
  # Same value in every step that reads them.
  # ============================================================
  shared = list(
    # TUNING: one random seed for every step. It fixes k-means in 01, the
    # label placement in 06, and the UMAP layout in 08.
    seed = 42L,
    # Input folder (path, not tuning); also read by step 04.
    pdf_root_dir = "rawdata",
    # TUNING: the stop-word file (one entry per line) that steps 01 and 08 both
    # read, so keyphrases and label terms use one list. A course adds words with
    # course: extra_stop_words. See stopwords/README.md.
    stop_words_file = "stopwords/stopwords.txt",
    embedding_model = "all-mpnet-base-v2",
    embedding_batch_size = 8L,
    # TUNING: words per text chunk fed to the embedder, and words shared by neighbouring
    # chunks (steps 01 and 08). The model reads at most 384 word pieces, about 290
    # English words, and ignores the rest, so a chunk must stay below that (with 650-word
    # chunks the last half of each was never read).
    embedding_chunk_words = 250L,
    embedding_chunk_overlap = 25L,
    # TUNING: a PDF whose embedded text has fewer characters than this is re-read
    # with OCR (steps 01, 06 and 08). One value, so every step sees the same text
    # and steps 01, 07 and 08 can share one text cache. Step 01 once used 1500;
    # no PDF in the 35-PDF corpus falls between 1500 and 3000.
    ocr_fallback_threshold = 3000L,
    # A PDF that neither embedded text nor OCR can read.
    #   stop: halt the run (the default; the corpus is never changed silently).
    #   skip: leave the file out of every step. The launcher reads each PDF once
    #         before step 01, writes the unreadable ones to config/skipped_pdfs.txt
    #         in the run folder and names them in the run's alert file. Read only
    #         by run_pipeline().
    on_unreadable_pdf = "stop",

    # Embedded text cannot be read from a PDF (pdf_text raises an error); read
    # by steps 01, 06 and 08.
    #   ocr:  treat the text as empty, so the OCR fallback runs.
    #   stop: halt the run.
    on_pdf_text_error = "ocr",

    # Project name used in report titles and the draft codebook name.
    project_name = "Corpus_Analysis",

    # Body segmentation. true (the default) cuts front and back boilerplate (Project
    # Gutenberg header and licence, title and download banners, reference lists,
    # footnote tails, print footers) from the text that steps 01, 07 and 08 analyse,
    # so themes come from the core middle only. The raw text cache is kept, and
    # author and year still come from the metadata. It also removes running page
    # headers and footers (a word run that repeats once per page) and, in speaker-turn
    # transcripts ("NAME:" labels), every turn by the interviewer: only the interviewee's
    # words are analysed. Step 01 writes the cuts to csv/SCOUT_Segmentation_Audit.csv.
    # false analyses the whole text.
    segment_body = TRUE,
    # Repeated boilerplate that differs by source: a word sequence that opens or closes at
    # least 20% of the documents (and at least 5) is cut from the first and last 3,000
    # characters of each body (cover pages, download stamps, wrapper lines), and a theme
    # name is never taken from a phrase that sits at the start or end of documents. Thresholds
    # are constants in R/boilerplate.R. The detector needs segment_body true. Every cut is listed
    # in 01_scout/csv/SCOUT_Boilerplate_Audit.csv.
    detect_boilerplate = TRUE,
    # Regular expressions removed from the body wherever they occur
    # (case-sensitive unless they start with (?i)). The shipped entries are
    # publisher and repository boilerplate; headers and footers specific to one corpus
    # belong in a profile (read_profile()).
    publisher_phrases = c(
      "EBSCOhost: eBook Collection \\(EBSCOhost\\) printed on [^.]*? UTC via [A-Z' ]+\\. All use subject to https?://\\S+",
      "Reproduced with permission of the copyright owner\\. Further reproduction prohibited without permission\\.?",
      "\\d+ \\| P a g e",
      "Source notices and Project Gutenberg license",
      "Select a chapter title to navigate to its PDF section\\.?",
      "Stable URL: \\|?https?://www\\.jstor\\.org/stable/ ?\\S+",
      "JSTOR is a not-for-profit service.*?collaborating with JSTOR to digitize, preserve,? and extend access.{0,20}? to",
      "This content downloaded from \\S+ on [A-Za-z]{3}, \\d{1,2} [A-Za-z]{3} \\d{4} [\\d:]+ UTC All use subject to https?://about\\.jstor\\.org/terms",
      "(\\d{7,8}, )?\\d{4}, \\d+, Downloaded from https?://onlinelibrary\\.wiley\\.com/\\S+ by [^.\\[]*?, Wiley Online Library on \\[[\\d/]+\\]\\. See the Terms and Conditions \\(https?://onlinelibrary\\.wiley\\.com/\\S+\\) on Wiley Online Library for rules of use; OA articles are governed by the applicable Creative Commons License"
    ),
    # EBSCO download footer repeated on every page
    # Reproduction notices and running footers
    # Project Gutenberg PDF wrapper: page link at the end of each file and the
    # contents-list prompt
    # JSTOR cover page: stable URL, the not-for-profit notice with the publisher's
    # collaboration sentence, and the download stamp
    # Wiley Online Library download footer repeated on every page

    # Conversation words that name a transcript's format, not its subject ("thanks for talking
    # with us"). Step 01 ignores them when naming themes, in speaker-turn transcripts only
    # (found from repeated "NAME:" turns, see segment_body), so a
    # reading that is about talking or speaking still contributes them.
    transcript_filler_words = c(
      "talk",
      "talks",
      "talking",
      "talked",
      "speak",
      "speaking",
      "said",
      "say",
      "says",
      "asked",
      "ask",
      "interview",
      "interviewer",
      "podcast",
      "episode",
      "welcome",
      "thanks",
      "thank",
      "glad",
      "pleasure",
      "listeners",
      "host",
      "guest",
      "conversation",
      "chat",
      "laughs",
      "laughter",
      "yeah",
      "kind",
      "sort",
      "really",
      "actually",
      "mean",
      "feel"
    )
  ),

  # ============================================================
  # 3. STEP 01: CORPUS ORIENTATION (01_scout_corpus_orientation.R)
  # ============================================================
  step_01_scout = list(
    # Evidence gates for supplied themes (the top-level themes: setting; not
    # used in discovery mode). Initial conservative gates, not calibrated
    # probabilities. Evidence must recur in non-overlapping non-artifact chunks
    # and beat every other theme.
    scout_supplied_min_similarity = 0.35,
    scout_supplied_min_margin = 0.08,
    scout_supplied_min_support_chunks = 2L,
    # ============================================================
    # PLUMBING: PATHS AND OUTPUT FLAGS
    # Names, folders, parallelism, report and audit exports. They do not change themes.
    # ============================================================
    scout_export_final_outline_audit = TRUE,
    scout_export_method_audits = TRUE,
    scout_export_method_audit = TRUE,
    scout_export_doc_theme_score_matrix = TRUE,
    # Folder (relative to the project root, git-ignored) where step 01 keeps its
    # chunk-embedding matrix, so a new run on an unchanged corpus skips the
    # embedding. The file name carries a hash of the model, batch size, library
    # version and every chunk text; changed input is recomputed. "" turns it off.
    scout_embedding_cache_dir = "cache/embeddings",

    # ============================================================
    # TUNING: THEMES, CHUNKS, AND KEYPHRASES
    # Theme/subtheme counts, chunk size, minimum text length, and keyphrase rules.
    # ============================================================
    # auto (the default), or a whole number of at least 2. With auto the number is chosen from the PDF
    # clustering: every k from scout_num_themes_min to scout_num_themes_max is tried, and the k kept is
    # stable under resampling, well separated, still that many themes after the minimum-size fold, and
    # coherent (scout_num_themes_min_coherence below). When no k qualifies, 5 is used and the alert file
    # says so. A whole number turns the selection off. Discovery mode only.
    scout_num_themes = "auto",
    scout_num_themes_min = 3L,
    scout_num_themes_max = 8L,
    # With auto: false (off), or a number. A k whose least coherent theme (mean NPMI of its top 10 words
    # over 100-word windows) is below it is not chosen; if no stable k reaches it, 5 is used. 0.05 is a
    # sanity floor, not a significance test; a random partition scores about -0.2 to -0.5.
    scout_num_themes_min_coherence = 0.05,
    # With auto: a k is eligible only if its mean resample ARI (agreement of the PDF clustering when
    # some PDFs are left out) is at least this, a number from 0 to 1. Not calibrated. Raising it makes
    # the fallback of 5 more likely; lowering it accepts less stable groupings.
    scout_num_themes_ari_floor = 0.6,
    # The most subthemes listed per theme.
    scout_subthemes_per_theme = 5L,
    # A word can name a theme only if at least this share of the theme's PDFs use it.
    scout_theme_name_min_coverage = 0.4,
    # A theme must span at least this many PDFs, or its PDFs are folded into the nearest theme
    # (so a run can end with fewer than scout_num_themes themes).
    scout_theme_min_documents = 2L,
    # A theme whose name fell back to words (no keyphrase names it) is tried inside its nearest
    # theme; the merge is kept only if the merged theme earns a phrase name the absorbed PDFs use.
    scout_merge_diffuse_themes = TRUE,
    # How many of its nearest themes a diffuse theme is tried in (nearest first; the first that works is used).
    scout_merge_neighbours = 2L,
    # Semantic phrase coverage: a phrase's coverage of a theme is the share of the theme's PDFs
    # whose best chunks (mean of the top scout_phrase_semantic_top_chunks similarities) are close to the phrase,
    # so a paraphrase counts. A PDF covers a phrase when its score beats the 0.75 quantile of the scores
    # of the PDFs outside the theme. It replaces the literal text match in the name check and in the
    # diffuse-theme merge test.
    scout_phrase_semantic_coverage = FALSE,
    scout_phrase_semantic_top_chunks = 3L,
    # Cluster stability report (SCOUT_Cluster_Stability.csv, SCOUT_Document_Stability.csv): the PDF
    # clustering is repeated under this many other seeds, and on this many random subsets holding
    # this share of the PDFs. It does not change any theme.
    scout_stability_seeds = 10L,
    scout_stability_resamples = 50L,
    scout_stability_resample_fraction = 0.8,
    scout_doc_type_top_n = 3L,
    scout_min_chars = 300L,
    scout_max_ngram = 5L,
    scout_max_theme_label_words = 5L,
    scout_min_theme_doc_support = 3L,

    # ============================================================
    # TUNING: QUALITY GATES AND PROTECTED PHRASES
    # Word lists that reject low-value labels or keep key multiword concepts.
    # ============================================================
    scout_use_quality_gates = TRUE,
    # Phrase and cue lists for this section are under COURSE-SPECIFIC at the end of this block.
    scout_protected_phrase_bonus = 10L,
    scout_protected_phrases_per_cluster = 8L,

    # ============================================================
    # TUNING: SUBTHEME AND MAIN-THEME REPAIR
    # Removes duplicate or redundant subthemes and repairs short, weak or numbered themes.
    # ============================================================
    scout_suppress_subtheme_main_theme_duplicates = TRUE,
    scout_suppress_parent_child_redundancy = TRUE,
    scout_forbid_numbered_theme_suffixes = TRUE,

    # ============================================================
    # TUNING: FINAL OUTLINE GOVERNANCE
    # On/off switches for the cleanup run on the outline before PDFs are scored.
    # ============================================================
    scout_strict_theme_governance = TRUE,
    scout_final_outline_governance = TRUE,
    scout_global_subtheme_uniqueness = TRUE,

    # ============================================================
    # TUNING: METHOD VALIDATION GATES
    # Rejects subthemes that are names/sources, lack PDF support, or fit another theme better.
    # ============================================================
    scout_method_validation = TRUE,
    scout_entity_artifact_gate = TRUE,
    scout_min_subtheme_doc_support = 4L,
    scout_min_concept_likeness = 0.66,
    scout_min_distinctiveness_margin = 0.12,
    scout_replace_low_validity_labels = TRUE,
    # A replacement may not share a content word (3+ letters, not in the parent
    # theme's name) with the subthemes the theme keeps, so near-duplicates such as
    # "Cold War" / "World War" cannot fill one theme.
    scout_replacement_block_shared_words = TRUE,

    # ============================================================
    # TUNING: CONCEPT CHANNEL AND WEAK LABELS
    # Concept-vs-artifact thresholds (the weak-label list is under course:).
    # ============================================================
    scout_min_theme_document_ratio = 0.15,

    # ============================================================
    # TUNING: DOCUMENT ASSIGNMENT
    # A PDF's main theme is the one whose cluster holds most of its chunks; any
    # other theme holding at least this share of its chunks is listed as secondary.
    # ============================================================
    scout_doc_secondary_theme_min_share = 0.2,

    # ============================================================
    # GENERIC FILLER WORDS (course-neutral)
    # ============================================================
    # Words dropped before cluster naming and subtheme selection: number words, units
    # of time and measure, and everyday narrative verbs and adverbs that make
    # idioms such as "half an hour" or "shook his head" rank as themes.
    scout_filler_words = c(
      "one",
      "two",
      "three",
      "four",
      "five",
      "six",
      "seven",
      "eight",
      "nine",
      "ten",
      "eleven",
      "twelve",
      "thirteen",
      "fourteen",
      "fifteen",
      "twenty",
      "thirty",
      "forty",
      "fifty",
      "sixty",
      "hundred",
      "thousand",
      "million",
      "first",
      "second",
      "third",
      "half",
      "quarter",
      "dozen",
      "minute",
      "minutes",
      "hour",
      "hours",
      "day",
      "days",
      "week",
      "weeks",
      "month",
      "months",
      "year",
      "years",
      "ago",
      "morning",
      "evening",
      "night",
      "today",
      "yesterday",
      "tomorrow",
      "inch",
      "inches",
      "foot",
      "feet",
      "yard",
      "yards",
      "mile",
      "miles",
      "pound",
      "pounds",
      "said",
      "says",
      "asked",
      "replied",
      "cried",
      "answered",
      "exclaimed",
      "shook",
      "stood",
      "sat",
      "turned",
      "looked",
      "looking",
      "came",
      "went",
      "gone",
      "took",
      "made",
      "got",
      "gave",
      "seemed",
      "began",
      "bent",
      "forward",
      "backward",
      "back",
      "suddenly",
      "presently",
      "quite",
      "rather",
      "very",
      "nearly",
      "almost",
      "dear",
      "poor",
      "good",
      "old",
      "little",
      "great",
      "long",
      "short",
      "small",
      "large",
      "big",
      "high",
      "low",
      "front",
      "side",
      "head",
      "hand",
      "hands",
      "eyes",
      "face",
      "word",
      "thing",
      "things",
      "something",
      "nothing",
      "anything",
      "everything",
      "way",
      "time",
      "times",
      "drew",
      "caught",
      "rose",
      "ran",
      "fell",
      "heard",
      "saw",
      "knew",
      "felt",
      "found",
      "kept",
      "left",
      "held",
      "told",
      "thought",
      "walked",
      "stepped",
      "nearer",
      "sight",
      "quickly",
      "slowly",
      "softly",
      "loud",
      "cut",
      "met",
      "put",
      "set",
      "let",
      "bring",
      "bound",
      "happen",
      "start",
      "spend",
      "appears",
      "lot",
      "bit",
      "till",
      "sweet",
      "rare"
    ),

    # ============================================================
    # PREMISE PROBES (optional second view; does not change themes)
    # ============================================================
    # Scores each PDF against one-sentence premises in scout_premise_probe_file
    # (path from the project root) by the mean of its top scout_premise_probe_top_chunks
    # chunk similarities; writes SCOUT_Premise_Probe_Scores.csv.
    scout_premise_probes_enabled = FALSE,
    scout_premise_probe_file = "probes/generic_premises.yaml",
    scout_premise_probe_top_chunks = 3L,

    # ============================================================
    # COURSE-SPECIFIC: PHRASE AND CUE LISTS
    # Empty by default (no course bias). A profile (read_profile()) can supply them.
    # ============================================================
    # Words that suggest an abstract concept (used when scoring concept-likeness).
    scout_concept_cue_patterns = list(),
    # One-word main-theme labels treated as too generic.
    scout_generic_main_theme_patterns = list(),
    # Phrases kept intact and protected from stop-word and artifact filters.
    scout_protected_domain_phrases = list(),

    # ----------------------------------------------------------
    # FALLBACKS: what this step does when something goes wrong while it runs.
    # These are not tuning settings. Each is set to what the step already does
    # today. Every event is written to alert.md in the run folder and the console.
    # Setting one to `stop` halts the run at that point instead. Fixed hard
    # stops (no PDFs, fewer than 3 documents, missing packages and so on) are
    # not configurable, but are also written to the alert file before exit.
    # ----------------------------------------------------------
    fallbacks = NULL
  ),

  # ============================================================
  # 4. STEP 04: INPUT CHECKS (04_check_inputs.R)
  # Checks the supplied themes against the draft codebook and the PDF file names
  # (short cite and year), and writes the alert. It has no tuning settings, only fallbacks.
  # ============================================================
  step_04_files = list(
    # ----------------------------------------------------------
    # FALLBACKS (not tuning). The default is what happens today. The event is
    # written to alert.md in the run folder and the console; `stop` halts the run.
    # ----------------------------------------------------------
    fallbacks = list(
      on_missing_metadata = "nd"
    )
  ),
  # A PDF file name has no four-digit year (for example L1R40.pdf).
  #   nd:   mark the file n.d. and list it in the alert file. Step 06 then
  #         plots it as n.d. (it stops only if no file has a year).
  #   stop: halt the run, so the file can be renamed first.

  # ============================================================
  # 5. STEP 06: READING MAP (06_slrme_reading_map.R)
  # ============================================================
  step_06_map = list(

    # TUNING: figure size and transparency.
    figure_width = 16L,
    figure_height = 10L,
    alpha = 0.7,

    # TUNING: label overlap limit (ggrepel max.overlaps; it does not cap how
    # many labels appear), label font size and bubble size range.
    max_labels = 100L,
    bubble_size_min = 5L,
    bubble_size_max = 20L,
    label_font_size = 4L,

    # Plot title and subtitle. Empty (null) uses the built-in title
    # "CoRRpus Temporal Mapping of Main Themes" and subtitle "CoRRpus Reading Map".
    plot_title = NULL,
    plot_subtitle = NULL,

    # ----------------------------------------------------------
    # FALLBACKS: what this step does when something goes wrong while it runs.
    # These are not tuning settings. Each is set to what the step already does
    # today. Every event is written to alert.md in the run folder and the console.
    # Setting one to `stop` halts the run at that point instead. Fixed hard
    # stops (no PDFs, fewer than 3 documents, missing packages and so on) are
    # not configurable, but are also written to the alert file before exit.
    # ----------------------------------------------------------
    fallbacks = list(
      on_missing_year = "nd",
      on_short_year_span = "warn"
    )
  ),
  # Some PDFs have no publication year (YAML year, short cite and file name
  # all give none).
  #   nd:   plot those PDFs as n.d., one year before the earliest dated source.
  #         If no PDF has a year, plot all readings in alphabetical order.
  #   stop: halt the run.
  # The publication years span fewer than 2 years, which usually means a
  # metadata problem.
  #   warn: continue.
  #   stop: halt the run.

  # ============================================================
  # 6. STEP 07: QUOTE EXTRACTION (07_quote_extraction.R)
  # Quote length, counts and document pass/fail gates.
  # Every setting 07 reads is here (the quote: block holds most of them); the
  # effective-config log (07_quotes/07_effective_config.yaml) shows what a run used.
  # ============================================================
  step_07_quotes = list(
    # Folder (relative to the project root, git-ignored) where step 07 keeps the
    # embedding matrix of its candidate quotes, so a rerun on unchanged text skips
    # the embedding. The file name carries a hash of the model, batch size, library
    # version and every candidate text. "" turns it off.
    quote_embedding_cache_dir = "cache/embeddings",
    quote = list(
      min_quote_words = 20L,
      max_quote_words = 110L,
      max_sentence_window = 2L,
      phase1_quotes_per_article = 25L,
      final_quotes_per_article = 10L,
      diversity_similarity_threshold = 0.35,
      min_prose_coherence_score = 72L,
      min_prose_fracture_score_to_pass = 60L,
      catastrophic_prose_fracture_score = 78L,
      boilerplate_phrases = c(
        "All rights reserved",
        "EBSCOhost",
        "terms-of-use",
        "Copyright of",
        "may not be reproduced",
        "printed on",
        "Account:ehost",
        "Permission to post",
        "Downloaded by",
        "\\bReferences\\b",
        "Bibliography",
        "Biography",
        "Correspondence Address",
        "DOI:",
        "http://",
        "https://",
        "available at\\s*<",
        "available at",
        "www\\.",
        "accessed [0-9]",
        "Journal of",
        "Vol\\.",
        "ISBN",
        "ISSN",
        "Taylor & Francis",
        "Routledge",
        "ABSTRACT:",
        "KEY WORDS:",
        "Author:",
        "About the author",
        "The author is",
        "inside front cover",
        "this page intentionally left blank",
        "URL and email contact information"
      ),
      mojibake_patterns = c(
        "ZDV",
        "WKLV",
        "WKH",
        "DQG",
        "\u00b6",
        "\u00bf",
        "\u00c0"
      ),
      heading_patterns = c(
        "\\bINTRODUCTION\\b",
        "\\bCONCLUSION\\b",
        "\\bDISCUSSION\\b",
        "\\bABSTRACT\\b",
        "\\bPREFACE\\b",
        "\\bTHIS CHAPTER\\b",
        "\\bPART [IVX]+\\b",
        "\\bTABLE [0-9]+",
        "\\bFIGURE [0-9]+",
        "\\bEXECUTIVE SUMMARY\\b"
      ),
      title_author_patterns = list(),
      column_merge_patterns = list(),
      running_head_patterns = list(),
      clipped_word_fragments = list(),
      front_matter_patterns = c(
        "inside front cover",
        "this page intentionally left blank",
        "executive summary",
        "author's note",
        "the author is",
        "available at",
        "www\\.",
        "http"
      ),
      list_artifact_phrases = list(),
      table_terms = c(
        "table",
        "survey responses",
        "mean amount",
        "respondents",
        "source:",
        "note:",
        "range from",
        "performance standards",
        "budget allocations",
        "rules and procedures",
        "sample and procedure",
        "method",
        "hypothesis",
        "confidence interval",
        "95% CI"
      ),
      url_markers = c(
        "www\\.",
        "http",
        "available at"
      ),
      heading_density_terms = list()
    ),
    # Quote length bounds and how many quotes are kept

    # Per-quote prose cutoffs (0-100 scores)

    # Text-pattern lists for the per-quote filters. These are regular expressions
    # (single quotes keep backslashes literal), joined with "|" and matched per quote.
    # They are user-supplied: replace, add to or empty any list in the run's
    # execution_config.yaml for your own corpus; a list in a run replaces the
    # shipped list. The shipped entries are generic; a profile (read_profile()) can supply your own.
    # An invented example of the format is in profiles/example_quote_patterns.yaml.
    # An empty list switches that filter off.
    #   boilerplate_phrases     case-insensitive; rejects metadata and boilerplate
    #   list_artifact_phrases   case-insensitive, whole words; list-heading phrases
    #   mojibake_patterns       case-insensitive; garbled font decoding
    #   heading_patterns        case-SENSITIVE; all-caps headings
    #   title_author_patterns   case-insensitive; titles and author names (the generic
    #                           title and byline shapes are in the code, case-sensitive)
    #   column_merge_patterns   case-insensitive; known merged-column passages (none shipped)
    #   running_head_patterns   case-insensitive; deleted from the text before sentence splitting:
    #                           page headers, journal and article titles of one corpus (none shipped)
    #   clipped_word_fragments  case-insensitive; 2 or more hits reject the quote
    #   front_matter_patterns   case-insensitive; bios, covers, citations
    #   table_terms             case-insensitive, whole words; with 5+ numbers
    #   url_markers             case-insensitive, whole words
    #   heading_density_terms   case-insensitive, whole words; with 4+ title-case chunks

    # ----------------------------------------------------------
    # FALLBACKS: what this step does when something goes wrong while it runs.
    # These are not tuning settings. Each is set to what the step already does
    # today. Every event is written to alert.md in the run folder and the console.
    # Setting one to `stop` halts the run at that point instead. Fixed hard
    # stops (no PDFs, fewer than 3 documents, missing packages and so on) are
    # not configurable, but are also written to the alert file before exit.
    # ----------------------------------------------------------
    fallbacks = list(
      on_no_candidates = "stop"
    )
  ),
  # No quote candidate survives the filters for any article.
  #   stop:     write empty quote files and the report, then halt (an error).
  #   continue: write the same empty files, then end step 07 without an error
  #             so later steps still run.

  # ============================================================
  # 7. STEP 08: INDEPENDENT CLUSTER CHECK (08_verify_cluster_validation.R)
  # Step 08 clusters documents without using the themes. Every setting 08
  # reads is here or in the course: and shared: blocks.
  # ============================================================
  step_08_verify = list(
    # The seed and the OCR threshold are in shared:.
    verify_figure_width = 16L,
    verify_figure_height = 10L,
    # Resolution (pixels per inch) of the PNG copy of each cluster figure.
    output_dpi = 600L,

    # ============================================================
    # TUNING: DOCUMENT TEXT AND CHUNKING
    # ============================================================
    # Documents kept per cluster. The label text length (12000 characters), the longest term (4
    # words) and the terms kept per cluster (30) are fixed in the step 08 script.
    verify_representative_docs_per_cluster = 5L,

    # ============================================================
    # TUNING: CLUSTERING
    # ============================================================
    # The PCA dimensions of the clustering space are fixed at 12 in the step 08 script.
    # Which resolution is primary (feeds the main CSV, main plot and axis labels).
    # macro is the closest independent comparison to the ALL-level theme report.
    verify_primary_solution_id = "macro",
    # Cluster resolutions; "auto" sizes them from the document count.
    verify_macro_min_cluster_size = "auto",
    verify_meso_min_cluster_size = "auto",
    verify_micro_min_cluster_size = "auto",

    # ============================================================
    # TUNING: PLOT LAYOUT (UMAP affects the plot and axis labels, not clusters)
    # ============================================================
    verify_umap_n_neighbors = "auto",
    verify_umap_min_dist = 0.12,
    verify_umap_metric = "cosine",

    # ============================================================
    # TUNING: CLUSTER LABELS AND AXES
    # ============================================================
    # Labels shown on the plot, label length (also applied to CSV labels) and outline style.
    verify_max_cluster_labels = 24L,
    verify_max_label_chars = 38L,
    verify_cluster_enclosure = "auto",
    verify_micro_cluster_require_strong_label = TRUE,
    # Axis naming: share of documents at each end, terms compared, confidence needed.
    verify_axis_pole_percent = 0.15,
    verify_axis_top_terms = 12L,
    verify_axis_label_confidence_required = "High",

    # ============================================================
    # PLUMBING: SWITCHES THAT DO NOT CHANGE RESULTS
    # ============================================================
    # Folder (relative to the project root, git-ignored) where step 08 keeps its
    # window-embedding matrix, so a new run on an unchanged corpus skips the
    # embedding. The file name carries a hash of the model, batch size, library
    # version and every window text; changed input is recomputed. "" turns it off.
    verify_embedding_cache_dir = "cache/embeddings",
    # Adds stability columns from re-runs; off by default.
    verify_stability_enabled = FALSE,

    # ============================================================
    # INDEPENDENCE AUDIT AND PRIOR ASSIGNMENTS
    # ============================================================
    # Compare clusters with step 06's assignments after clustering; "auto"
    # means this run's 06_map/csv/06_slrme_reading_map.csv.
    verify_compare_to_prior_assignments = TRUE,
    verify_prior_assignment_csv = "auto",

    # ----------------------------------------------------------
    # FALLBACKS: what this step does when something goes wrong while it runs.
    # These are not tuning settings. Each is set to what the step already does
    # today. Every event is written to alert.md in the run folder and the console.
    # Setting one to `stop` halts the run at that point instead. Fixed hard
    # stops (no PDFs, fewer than 3 documents, missing packages and so on) are
    # not configurable, but are also written to the alert file before exit.
    # ----------------------------------------------------------
    fallbacks = list(
      on_missing_prior_assignments = "skip",
      on_metric_error = "na"
    )
  ),
  # The step 06 theme assignments file (verify_prior_assignment_csv) is not
  # found, so the theme comparison cannot be made.
  #   skip: leave the comparison out and say so in the independence audit.
  #   stop: halt the run.
  # A clustering diagnostic (HDBSCAN outlier scores, persistence, silhouette)
  # raises an error.
  #   na:   record it as missing (NA or empty) and continue.
  #   stop: halt the run.
  # ============================================================
  # 8. FILES (top level)
  # Optional corrections to the citation label and year that steps 06 and 07 take
  # from each PDF's file name. A list of entries, each with `file` (the PDF's path
  # under shared: pdf_root_dir) and `short_cite` and/or `year`. Empty: all inferred.
  # ============================================================
  files = list()
  )
}
