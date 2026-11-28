# Step 01 (scout corpus orientation): settings, fixed conventions and the resolved params list.
# Settings come from the run's config through get_cfg() in the caller; nothing here reads the config.

# The step's settings: the keys the caller reads, in the order they are read.
SCOUT_SETTINGS <- c(
  "themes",
  "embedding_chunk_words",
  "embedding_chunk_overlap",
  "project_name",
  "seed",
  "scout_num_themes",
  "scout_num_themes_min",
  "scout_num_themes_max",
  "scout_num_themes_min_coherence",
  "scout_num_themes_ari_floor",
  "scout_subthemes_per_theme",
  "scout_theme_name_min_coverage",
  "scout_theme_min_documents",
  "scout_merge_diffuse_themes",
  "scout_merge_neighbours",
  "scout_phrase_semantic_coverage",
  "scout_phrase_semantic_top_chunks",
  "scout_stability_seeds",
  "scout_stability_resamples",
  "scout_stability_resample_fraction",
  "scout_doc_type_top_n",
  "scout_min_chars",
  "scout_max_ngram",
  "stop_words_file",
  "extra_stop_words",
  "scout_min_theme_doc_support",
  "segment_body",
  "detect_boilerplate",
  "scout_max_theme_label_words",
  "scout_use_quality_gates",
  "scout_protected_domain_phrases",
  "scout_generic_main_theme_patterns",
  "scout_protected_phrase_bonus",
  "scout_protected_phrases_per_cluster",
  "scout_suppress_subtheme_main_theme_duplicates",
  "scout_suppress_parent_child_redundancy",
  "scout_doc_secondary_theme_min_share",
  "scout_filler_words",
  "transcript_filler_words",
  "scout_premise_probes_enabled",
  "scout_premise_probe_file",
  "scout_premise_probe_top_chunks",
  "scout_export_doc_theme_score_matrix",
  "scout_forbid_numbered_theme_suffixes",
  "scout_final_outline_governance",
  "scout_global_subtheme_uniqueness",
  "scout_strict_theme_governance",
  "scout_export_final_outline_audit",
  "scout_weak_label_source_patterns",
  "scout_source_artifact_patterns",
  "scout_bad_candidate_patterns",
  "scout_course_bad_candidate_patterns",
  "scout_tone_keywords",
  "on_pdf_text_error",
  "scout_stem_rules",
  "scout_weak_main_theme_keys",
  "scout_subtheme_key_simple_replacements",
  "scout_subtheme_key_replacements",
  "scout_method_validation",
  "scout_entity_artifact_gate",
  "scout_min_subtheme_doc_support",
  "scout_min_concept_likeness",
  "scout_min_distinctiveness_margin",
  "scout_replace_low_validity_labels",
  "scout_replacement_block_shared_words",
  "scout_export_method_audit",
  "scout_artifact_stoplist",
  "scout_org_entity_patterns",
  "scout_concept_cue_patterns",
  "scout_export_method_audits",
  "scout_min_theme_document_ratio",
  "ocr_fallback_threshold",
  "embedding_model",
  "embedding_batch_size",
  "scout_embedding_cache_dir",
  "pdf_root_dir",
  "scout_document_type_lexicon",
  "publisher_phrases"
)


# ============================================================
# FIXED CONVENTIONS (not settings: nothing here is swept or exposed in the YAML)
# Thresholds and limits inside the naming, subtheme and label rules. Each is
# moved verbatim from the code that used it.
# ============================================================

# Quantile for semantic phrase coverage. Unchanged names from 0.5 to 0.95 with coverage off; with it
# on the quantile moved names.
SCOUT_PHRASE_SEMANTIC_QUANTILE <- 0.75
# A theme with fewer subthemes than this is backfilled: in repair, in sanitize_subthemes and in the
# first-cut outline (fallback_outline_list). The two repair backfill branches never ran on the
# test corpora (hit counter).
SCOUT_MIN_SUBTHEMES_AFTER_REPAIR <- 3
# The pipeline needs at least this many documents (step 08 stops below it).
MIN_DOCUMENTS <- 3L
# Review flags for low resample stability and low theme cohesion. The 0.6 floor is the one used to
# choose k (uncalibrated).
SCOUT_STABILITY_FLAG_FLOOR <- 0.6

# Keyphrase filter: a phrase is dropped when this share of its non-stop words are filler words.
FILLER_SHARE_CUTOFF <- 0.5
# Subtheme label length in words (sanitize_subthemes, keyphrase and candidate pools), and the
# longest main-theme replacement.
SUBTHEME_MIN_WORDS <- 2
SUBTHEME_MAX_WORDS <- 6
MAIN_THEME_REPLACEMENT_MAX_WORDS <- 5
# pretty_theme_label prefers labels of at least this many words.
LABEL_MIN_WORDS <- 2
# Label rules: a label with this many words or fewer is weak; artifact risk adds the one-word
# weight at this length or shorter and the long-label weight at this length or longer.
WEAK_LABEL_MAX_WORDS <- 1
ARTIFACT_ONE_WORD_LABEL_WORDS <- 1
ARTIFACT_LONG_LABEL_WORDS <- 7
# Content words of the replacement shared-word block need at least this many characters.
REPLACEMENT_SHARED_WORD_MIN_CHARS <- 3

# Log-odds cluster naming: informative Dirichlet prior size; minimum occurrences and PDFs for a
# word and for a word pair; representative chunks per cluster; candidate terms for a theme name;
# candidate word pairs for subthemes; terms kept per cluster and type.
LOG_ODDS_PRIOR_SIZE <- 500
LOG_ODDS_WORD_MIN_TOTAL <- 5
LOG_ODDS_WORD_MIN_DOCS <- 2
LOG_ODDS_PAIR_MIN_TOTAL <- 4
LOG_ODDS_PAIR_MIN_DOCS <- 3
REPRESENTATIVE_CHUNKS_PER_CLUSTER <- 8
LOG_ODDS_TOP_TERMS <- 25

# Automatic number of themes (choose_num_themes): silhouette margin within which a smaller k wins,
# seeds and resamples per k, resample fraction, and the k used when no k qualifies.
SCOUT_NUM_THEMES_SIL_MARGIN <- 0
SCOUT_NUM_THEMES_SELECTION_SEEDS <- 3
SCOUT_NUM_THEMES_SELECTION_RESAMPLES <- 10
SCOUT_NUM_THEMES_SELECTION_RESAMPLE_FRACTION <- 0.8
SCOUT_NUM_THEMES_FALLBACK <- 5L
# Diffuse-theme merging stops when this many themes or fewer remain.
MIN_THEMES_AFTER_MERGE <- 2

# Theme naming (R/scout_naming.R). All relative: shares of the cluster's own best, percentile ranks, shares of a phrase.
# The phrase margin, the eligibility floor and the inner-stop penalty were chosen on three corpora; the
# rest are plain limits. See the header of R/scout_naming.R for the rule.
NAME_MAX_WORDS <- 4                # longest candidate, in words
NAME_MIN_DOCS <- 2L                # a candidate must be used in at least this many of the cluster's PDFs ...
NAME_MIN_DOCS_SHARE <- 0.25        # ... and in this share of them
NAME_SPREAD_MIN_USES <- 20L        # uses a stop word needs before its spread over the PDFs is judged
NAME_FUNCTION_EDGE_FACTOR <- 0.1   # factor for a phrase that starts or ends with a function word, instead of that word's spread factor (a theme name is not "among the rocks")
NAME_PRONOUN_FACTOR <- 0.1         # factor for a phrase containing a personal pronoun (the lower of this and the edge factor applies)
NAME_PRONOUNS <- c("i", "me", "my", "we", "us", "our", "you", "your", "he", "him", "his", "she", "her", "it", "they", "them", "their")
# Closed-class words only: the run's stop list (scout_stop_words) also holds many content words ("culture", "advantage").
NAME_FUNCTION_WORDS <- c(
  "a", "an", "the", "this", "that", "these", "those", "some", "any", "each", "every", "all", "both", "either", "neither", "such", "no", "nor",
  "of", "in", "on", "at", "by", "for", "with", "from", "to", "into", "onto", "upon", "among", "amongst", "between", "against", "about", "above",
  "below", "under", "over", "through", "during", "before", "after", "within", "without", "toward", "towards", "across", "along", "around", "behind",
  "beside", "besides", "beyond", "near", "off", "out", "up", "down", "per", "via", "than", "like", "until", "unless", "although", "though",
  "and", "or", "but", "if", "as", "so", "because", "while", "whether", "since", "yet", "nor",
  "is", "are", "was", "were", "be", "been", "being", "am", "do", "does", "did", "done", "have", "has", "had", "having",
  "will", "would", "shall", "should", "can", "could", "may", "might", "must", "ought",
  "not", "very", "too", "also", "just", "only", "even", "still", "then", "there", "here", "now", "when", "where", "why", "how", "what", "which", "who", "whom", "whose",
  NAME_PRONOUNS, "myself", "himself", "herself", "itself", "themselves", "ourselves", "yourself", "one", "its", "mine", "his", "hers", "ours", "theirs", "yours")
NAME_ACRONYM_MIN_USES <- 3          # a word is an acronym when written in capitals at least this often ...
NAME_ACRONYM_MIN_SHARE <- 0.8       # ... and in at least this share of its uses
NAME_VERB_ADV_FACTOR <- 0.5        # factor for a phrase ending in -ed or -ly
NAME_FRAGMENT_SHARE <- 0.8         # a word is a hyphenation fragment when this share of its uses sit at a line-break hyphen
NAME_CAP_MIN_USES <- 3L            # a word pair seen fewer times than this is not judged capitalised or not
NAME_CAP_DROP_SHARE <- 0.8         # a phrase written capitalised at least this share of the time is a name: penalised as a name candidate, dropped as a keyphrase
NAME_PAIR_CAP_MIN_USES <- 2L       # a word pair seen fewer times than this is not judged capitalised or not, for the fallback name choice
NAME_FALLBACK_PHRASE_SIM <- 0.8    # fallback step 1: a phrase replaces a word-list name only if its centre similarity is at least this share of the best word's
NAME_ARTICLES <- c("the", "a", "an")   # fallback step 2: "article + one word" terms may name a theme by that word
NAME_ARTICLE_GAIN <- 5           # ... if they score at least this many times the best phrase (Cabinet "the darkness" 11, "the mystery" 3.5)
NAME_FALLBACK_MIN_COVER <- 1 / 3   # fallback step 1: a phrase used by fewer than this share of the theme's PDFs is marked low-confidence
NAME_WIDE_MAX_WORDS <- 3L          # fallback step 2: longest phrase considered
NAME_WIDE_COVER_POWER <- 0.5       # fallback step 2: score = centre similarity x penalties x (share of the theme's PDFs using the phrase)^this
NAME_TOP_FOR_GUARDS <- 300L        # candidates per list that go through the cover-page guard
NAME_SUBSUME_KEEP <- 0.9           # a shorter candidate survives only if it beats a containing one by this factor
NAME_PHRASE_MARGIN <- 0.75         # the best phrase names the theme when its pooled score is at least this share of the best word's
NAME_ELIGIBLE_FLOOR <- 0.25        # a candidate can name or be a subtheme only at this share of the cluster's best pooled score
NAME_MMR_LAMBDA <- 0.7             # weight of score against redundancy when picking name words and subthemes
NAME_MMR_POOL_NAME <- 40L          # best words considered for a word name
NAME_MMR_POOL_SUBTHEME <- 60L      # best candidates considered per list for the subthemes
NAME_WORDS <- 3L                   # words in a word name
NAME_AUDIT_ROWS <- 25L             # eligible candidates per list written to SCOUT_Name_Candidates.csv

# TUNING: fixed, not a setting. Most PDFs listed on page 2 of the report (display only).
SCOUT_PDF_DOC_LIST_LIMIT <- 60
# TUNING: fixed, not settings. A label at or above ARTIFACT_CUTOFF risk is rejected as an artifact;
# a first-cycle code is in the concept channel only at or below ARTIFACT_RISK_MAX. Sweeps of
# 0.35 to 0.75 (cut-off) and 0.10 to 0.35 (risk max) changed no name or concept/artifact count on
# the test corpora; risk max 0.05 moved some codes out of the concept channel.
SCOUT_ARTIFACT_RISK_MAX <- 0.15
SCOUT_ARTIFACT_CUTOFF <- 0.55
# Weights of the artifact-risk score: label risk is the sum for each sign present, capped at 1. Fixed,
# not settings: each moved nothing at a low and a high value (0.02 to 1.0) on the test corpora.
SCOUT_ARTIFACT_WEIGHTS <- list(
  stoplist = 0.75, org_entity = 0.35, publisher_cue = 0.45, placeholder = 0.90, one_word = 0.25,
  long_label = 0.20, single_document = 0.10, proper_noun = 0.15, acronym = 0.10
)
# TUNING: fixed, not settings. Weights in the concept-likeness score of a label: subtract
# SCOUT_CONCEPT_RISK_WEIGHT x artifact risk (without document support); with document support add
# SCOUT_CONCEPT_SUPPORT_BONUS and subtract SCOUT_CONCEPT_SUPPORT_RISK_WEIGHT x artifact risk.
# Sweeps at a low and a high value changed no theme name, subtheme, label source, coherence or stability on
# the test corpora; at an extreme value they changed only candidate-code scores.
SCOUT_CONCEPT_RISK_WEIGHT <- 0.55
SCOUT_CONCEPT_SUPPORT_BONUS <- 0.05
SCOUT_CONCEPT_SUPPORT_RISK_WEIGHT <- 0.15
# TUNING: fixed, not settings. Sweeps at low and high values (and at extremes: factor 0 and 10, margin
# floor 0.9, support cap 5, log-odds bonus 10) changed no theme outline, subtheme hierarchy, repair log,
# second-cycle theme or label source on the test corpora; they only rank candidates.
# Score factor for a phrase of 4 or more words found in one PDF (1 means no penalty).
SCOUT_ONE_OFF_LONG_PHRASE_FACTOR <- 0.72
# Subtheme label ranking: the document-support bonus is capped at this value, the distinctiveness
# margin counts down to minus this floor, and log-odds terms get this bonus.
SCOUT_SUBTHEME_SUPPORT_BONUS_CAP <- 0.30
SCOUT_SUBTHEME_MARGIN_FLOOR <- 0.20
SCOUT_SUBTHEME_LOG_ODDS_BONUS <- 0.5

# Checks the step 01 settings and returns them. Stops on a missing key or a value that is not allowed.
check_scout_settings <- function(settings){
  missing <- setdiff(SCOUT_SETTINGS, names(settings))
  if(length(missing) > 0){
    stop("Step 01 settings missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  settings$on_pdf_text_error <- check_failover_setting(
    "on_pdf_text_error", settings$on_pdf_text_error, c("ocr", "stop"))
  n_themes <- settings$scout_num_themes
  if(!identical(as.character(n_themes), "auto") && !(is.numeric(n_themes) && length(n_themes) == 1L && n_themes >= 2)){
    stop("Setting 'scout_num_themes' must be a whole number of at least 2, or auto (found '", n_themes, "').", call. = FALSE)
  }
  ari <- settings$scout_num_themes_ari_floor
  if(!(is.numeric(ari) && length(ari) == 1L && ari >= 0 && ari <= 1)){
    stop("Setting 'scout_num_themes_ari_floor' must be one number from 0 to 1 (found '", paste(ari, collapse = ", "), "').", call. = FALSE)
  }
  coh <- settings$scout_num_themes_min_coherence
  if(!isFALSE(coh) && !(is.numeric(coh) && length(coh) == 1L)){
    stop("Setting 'scout_num_themes_min_coherence' must be false or one number (found '", coh, "').", call. = FALSE)
  }
  settings
}

# Turns the checked settings into the params list that the step's functions take.
# Reads, in supplied-theme mode only, the three scout_supplied_* gate settings through `get`. The mode is supplied when `themes` is non-empty.
resolve_scout_params <- function(settings, get = get_cfg){
  SCOUT_THEME_MODE <- if (length(settings[["themes"]]) > 0) "supplied" else "discovery"
  SUPPLIED_THEMES <- NULL
  SUPPLIED_GATES <- NULL
  if (SCOUT_THEME_MODE == "supplied") {
    SUPPLIED_THEMES <- validate_supplied_themes(settings[["themes"]])
    SUPPLIED_GATES <- validate_supplied_gates(list(
      min_similarity = get("scout_supplied_min_similarity"),
      min_margin = get("scout_supplied_min_margin"),
      min_support_chunks = get("scout_supplied_min_support_chunks"),
      chunk_words = settings[["embedding_chunk_words"]], chunk_overlap = settings[["embedding_chunk_overlap"]]))
  }

  PROJECT_NAME <- settings[["project_name"]]
  # TUNING: random seed (R and k-means clustering).
  SEED <- settings[["seed"]]

  # ============================================================
  # TUNING: THEMES, CHUNKS, AND KEYPHRASES
  # Theme/subtheme counts, report list lengths, chunking, minimum text length, and keyphrase rules.
  # ============================================================

  SCOUT_NUM_THEMES <- settings[["scout_num_themes"]]
  # "auto": the number of themes is chosen from the PDF clustering (R/choose_num_themes.R).
  SCOUT_NUM_THEMES_AUTO <- identical(as.character(SCOUT_NUM_THEMES), "auto")
  SCOUT_NUM_THEMES_MIN <- settings[["scout_num_themes_min"]]
  SCOUT_NUM_THEMES_MAX <- settings[["scout_num_themes_max"]]
  # false, or a number: with auto, a k whose least coherent theme scores below it is not chosen.
  SCOUT_NUM_THEMES_MIN_COHERENCE <- settings[["scout_num_themes_min_coherence"]]
  SCOUT_NUM_THEMES_ARI_FLOOR <- settings[["scout_num_themes_ari_floor"]]
  SCOUT_NUM_THEMES_COHERENCE_ON <- !isFALSE(SCOUT_NUM_THEMES_MIN_COHERENCE)

  SCOUT_SUBTHEMES_PER_THEME <- settings[["scout_subthemes_per_theme"]]

  SCOUT_THEME_NAME_MIN_COVERAGE <- settings[["scout_theme_name_min_coverage"]]
  SCOUT_THEME_MIN_DOCUMENTS <- settings[["scout_theme_min_documents"]]
  SCOUT_MERGE_DIFFUSE_THEMES <- settings[["scout_merge_diffuse_themes"]]
  SCOUT_MERGE_NEIGHBOURS <- settings[["scout_merge_neighbours"]]
  SCOUT_PHRASE_SEMANTIC_COVERAGE <- isTRUE(settings[["scout_phrase_semantic_coverage"]])
  SCOUT_PHRASE_SEMANTIC_TOP_CHUNKS <- settings[["scout_phrase_semantic_top_chunks"]]
  SCOUT_STABILITY_SEEDS <- settings[["scout_stability_seeds"]]
  SCOUT_STABILITY_RESAMPLES <- settings[["scout_stability_resamples"]]
  SCOUT_STABILITY_FRACTION <- settings[["scout_stability_resample_fraction"]]

  SCOUT_DOC_TYPE_TOP_N <- settings[["scout_doc_type_top_n"]]

  SCOUT_CHUNK_WORDS <- settings[["embedding_chunk_words"]]

  SCOUT_CHUNK_OVERLAP <- settings[["embedding_chunk_overlap"]]

  SCOUT_MIN_CHARS <- settings[["scout_min_chars"]]

  SCOUT_MAX_NGRAM <- settings[["scout_max_ngram"]]

  # The shared stop-word file plus the course's own words (also read by step 08).
  SCOUT_STOP_WORDS <- load_stop_words(settings[["stop_words_file"]], settings[["extra_stop_words"]])

  # Noise control (not a topic prior): with segment_body true, front and back
  # boilerplate is cut so title-page and publisher text stay out of the themes.
  SCOUT_MIN_THEME_DOC_SUPPORT <- settings[["scout_min_theme_doc_support"]]
  SEGMENT_BODY <- isTRUE(settings[["segment_body"]])
  DETECT_BOILERPLATE <- isTRUE(settings[["detect_boilerplate"]])
  SCOUT_MAX_THEME_LABEL_WORDS <- settings[["scout_max_theme_label_words"]]

  # ============================================================
  # TUNING: QUALITY GATES AND PROTECTED PHRASES
  # Word lists that reject low-value labels or keep key multiword concepts.
  # ============================================================
  # Protected phrases are searched for in each cluster and favored as labels
  # only when found. Low-value patterns reject any label containing them.
  # Generic patterns reject one-word main themes.
  # TUNING: the lists below come from the course: block of the YAML.

  SCOUT_USE_QUALITY_GATES <- settings[["scout_use_quality_gates"]]
  SCOUT_PROTECTED_DOMAIN_PHRASES <- settings[["scout_protected_domain_phrases"]]
  if(is.list(SCOUT_PROTECTED_DOMAIN_PHRASES)){
    SCOUT_PROTECTED_DOMAIN_PHRASES <- unlist(SCOUT_PROTECTED_DOMAIN_PHRASES)
  }
  SCOUT_PROTECTED_DOMAIN_PHRASES <- as.character(SCOUT_PROTECTED_DOMAIN_PHRASES)

  SCOUT_GENERIC_MAIN_THEME_PATTERNS <- settings[["scout_generic_main_theme_patterns"]]
  if(is.list(SCOUT_GENERIC_MAIN_THEME_PATTERNS)){
    SCOUT_GENERIC_MAIN_THEME_PATTERNS <- unlist(SCOUT_GENERIC_MAIN_THEME_PATTERNS)
  }
  SCOUT_GENERIC_MAIN_THEME_PATTERNS <- stringr::str_to_lower(as.character(SCOUT_GENERIC_MAIN_THEME_PATTERNS))

  # Bonus = protected-phrase score per supporting PDF; per-cluster = how many
  # protected phrases join a cluster's keyphrases.
  SCOUT_PROTECTED_PHRASE_BONUS <- settings[["scout_protected_phrase_bonus"]]
  SCOUT_PROTECTED_PHRASES_PER_CLUSTER <- settings[["scout_protected_phrases_per_cluster"]]

  # ============================================================
  # TUNING: SUBTHEME REFINEMENT
  # Removes duplicate/redundant subthemes and repairs short or weak subtheme lists.
  # ============================================================

  SCOUT_SUPPRESS_SUBTHEME_MAIN_THEME_DUPLICATES <- settings[["scout_suppress_subtheme_main_theme_duplicates"]]
  SCOUT_SUPPRESS_PARENT_CHILD_REDUNDANCY <- settings[["scout_suppress_parent_child_redundancy"]]

  # ============================================================
  # TUNING: DOCUMENT ASSIGNMENT (PAGE 2)
  # ============================================================
  # A PDF's chunk share for a theme is the fraction of its chunks in that theme's
  # k-means cluster. Its main theme is the theme with the largest share; any other
  # theme with at least this share is listed as a secondary theme.

  SCOUT_DOC_SECONDARY_THEME_MIN_SHARE <- settings[["scout_doc_secondary_theme_min_share"]]
  SCOUT_FILLER_WORDS <- as.character(unlist(settings[["scout_filler_words"]]))
  SCOUT_TRANSCRIPT_FILLER_WORDS <- as.character(unlist(settings[["transcript_filler_words"]]))
  SCOUT_PREMISE_PROBES_ENABLED <- isTRUE(settings[["scout_premise_probes_enabled"]])
  SCOUT_PREMISE_PROBE_FILE <- as.character(settings[["scout_premise_probe_file"]])
  SCOUT_PREMISE_PROBE_TOP_CHUNKS <- settings[["scout_premise_probe_top_chunks"]]
  SCOUT_EXPORT_DOC_THEME_SCORE_MATRIX <- settings[["scout_export_doc_theme_score_matrix"]]

  # ============================================================
  # TUNING: MAIN-THEME REPAIR
  # Repairs duplicate, numbered ("X 1"), or placeholder main themes before scoring.
  # ============================================================

  SCOUT_FORBID_NUMBERED_THEME_SUFFIXES <- settings[["scout_forbid_numbered_theme_suffixes"]]

  # ============================================================
  # TUNING: FINAL OUTLINE GOVERNANCE
  # On/off switches for the cleanup run on the outline before PDFs are scored.
  # ============================================================

  SCOUT_FINAL_OUTLINE_GOVERNANCE <- settings[["scout_final_outline_governance"]]
  SCOUT_GLOBAL_SUBTHEME_UNIQUENESS <- settings[["scout_global_subtheme_uniqueness"]]
  SCOUT_STRICT_THEME_GOVERNANCE <- settings[["scout_strict_theme_governance"]]
  SCOUT_EXPORT_FINAL_OUTLINE_AUDIT <- settings[["scout_export_final_outline_audit"]]

  # ============================================================
  # COURSE-SPECIFIC RULES (course: block of pipeline_defaults())
  # Pattern lists that shape theme and subtheme choices. An empty list means no
  # course bias. Patterns are regular expressions matched against normalized
  # (lower-case) text.
  # ============================================================
  SCOUT_WEAK_LABEL_SOURCE_PATTERNS <- as.character(unlist(settings[["scout_weak_label_source_patterns"]]))
  SCOUT_SOURCE_ARTIFACT_PATTERNS <- as.character(unlist(settings[["scout_source_artifact_patterns"]]))
  # Generic list plus the course-specific list; a match in either rejects the phrase.
  SCOUT_BAD_CANDIDATE_PATTERNS <- unique(c(
    as.character(unlist(settings[["scout_bad_candidate_patterns"]])),
    as.character(unlist(settings[["scout_course_bad_candidate_patterns"]]))
  ))
  # Tone keyword lists (tone -> words), course-specific.
  SCOUT_TONE_KEYWORDS <- lapply(settings[["scout_tone_keywords"]], function(x) as.character(unlist(x)))
  # Fallbacks (YAML step_01_scout.fallbacks): runtime failures go to alert.md in the run folder.
  SCOUT_ON_PDF_TEXT_ERROR <- settings[["on_pdf_text_error"]]
  SCOUT_STEM_RULES <- settings[["scout_stem_rules"]]
  SCOUT_WEAK_MAIN_THEME_KEYS <- as.character(unlist(settings[["scout_weak_main_theme_keys"]]))
  SCOUT_SUBTHEME_KEY_SIMPLE_REPLACEMENTS <- settings[["scout_subtheme_key_simple_replacements"]]
  SCOUT_SUBTHEME_KEY_REPLACEMENTS <- settings[["scout_subtheme_key_replacements"]]

  # ============================================================
  # TUNING: METHOD VALIDATION GATES
  # Rejects subthemes that are names/sources, lack PDF support, or fit another theme better.
  # ============================================================
  # The thresholds are generic. TUNING: the stoplist, organization, and concept-cue
  # lists below come from the course: block of the YAML.

  SCOUT_METHOD_VALIDATION <- settings[["scout_method_validation"]]
  SCOUT_ENTITY_ARTIFACT_GATE <- settings[["scout_entity_artifact_gate"]]
  SCOUT_MIN_SUBTHEME_DOC_SUPPORT <- settings[["scout_min_subtheme_doc_support"]]
  SCOUT_MIN_CONCEPT_LIKENESS <- settings[["scout_min_concept_likeness"]]
  SCOUT_MIN_DISTINCTIVENESS_MARGIN <- settings[["scout_min_distinctiveness_margin"]]
  SCOUT_REPLACE_LOW_VALIDITY_LABELS <- settings[["scout_replace_low_validity_labels"]]
  SCOUT_REPLACEMENT_BLOCK_SHARED_WORDS <- settings[["scout_replacement_block_shared_words"]]
  SCOUT_EXPORT_METHOD_AUDIT <- settings[["scout_export_method_audit"]]

  SCOUT_ARTIFACT_STOPLIST <- settings[["scout_artifact_stoplist"]]
  if(is.list(SCOUT_ARTIFACT_STOPLIST)){ SCOUT_ARTIFACT_STOPLIST <- unlist(SCOUT_ARTIFACT_STOPLIST) }
  SCOUT_ARTIFACT_STOPLIST <- stringr::str_squish(stringr::str_to_lower(as.character(SCOUT_ARTIFACT_STOPLIST)))

  SCOUT_ORG_ENTITY_PATTERNS <- settings[["scout_org_entity_patterns"]]
  if(is.list(SCOUT_ORG_ENTITY_PATTERNS)){ SCOUT_ORG_ENTITY_PATTERNS <- unlist(SCOUT_ORG_ENTITY_PATTERNS) }
  SCOUT_ORG_ENTITY_PATTERNS <- as.character(SCOUT_ORG_ENTITY_PATTERNS)

  SCOUT_CONCEPT_CUE_PATTERNS <- settings[["scout_concept_cue_patterns"]]
  if(is.list(SCOUT_CONCEPT_CUE_PATTERNS)){ SCOUT_CONCEPT_CUE_PATTERNS <- unlist(SCOUT_CONCEPT_CUE_PATTERNS) }
  SCOUT_CONCEPT_CUE_PATTERNS <- stringr::str_squish(stringr::str_to_lower(as.character(SCOUT_CONCEPT_CUE_PATTERNS)))

  # ============================================================
  # TUNING: TEXT ZONING, CONCEPT CHANNEL, AND WEAK LABELS
  # Zone boundaries, concept-vs-artifact thresholds, audit flags, and the weak-label list.
  # ============================================================
  # The subtheme-support, concept-likeness and distinctiveness-margin thresholds
  # (scout_min_subtheme_doc_support, scout_min_concept_likeness,
  # scout_min_distinctiveness_margin) are read once in the method-validation
  # section above. They also drive the first-cycle concept channel and the
  # distinctiveness audit CSV.

  SCOUT_EXPORT_METHOD_AUDITS <- settings[["scout_export_method_audits"]]

  SCOUT_MIN_THEME_DOCUMENT_RATIO <- settings[["scout_min_theme_document_ratio"]]


  # ============================================================
  # TUNING: TEXT EXTRACTION AND EMBEDDINGS
  # OCR trigger, embedding model, and batch size (also sets the k-means batch size).
  # ============================================================

  # OCR runs when a PDF yields fewer characters than this.
  OCR_THRESHOLD <- settings[["ocr_fallback_threshold"]]

  EMBEDDING_MODEL <- settings[["embedding_model"]]

  EMBEDDING_BATCH_SIZE <- settings[["embedding_batch_size"]]

  # Folder (relative to the project root) that keeps the chunk-embedding matrix
  # between runs; "" turns the cache off. A cached file is used only when the
  # model, batch size, embedding library version and every chunk text match.
  SCOUT_EMBEDDING_CACHE_DIR <- as.character(settings[["scout_embedding_cache_dir"]])

  # Input folder (path, not tuning).
  PDF_ROOT <- settings[["pdf_root_dir"]]

  SCOUT_DOCUMENT_TYPE_LEXICON <- lapply(settings[["scout_document_type_lexicon"]], function(x) as.character(unlist(x)))

  list(
    detect_boilerplate = DETECT_BOILERPLATE,
    embedding_batch_size = EMBEDDING_BATCH_SIZE,
    embedding_model = EMBEDDING_MODEL,
    ocr_threshold = OCR_THRESHOLD,
    pdf_root = PDF_ROOT,
    project_name = PROJECT_NAME,
    publisher_phrases = settings[["publisher_phrases"]],
    scout_artifact_stoplist = SCOUT_ARTIFACT_STOPLIST,
    scout_bad_candidate_patterns = SCOUT_BAD_CANDIDATE_PATTERNS,
    scout_chunk_overlap = SCOUT_CHUNK_OVERLAP,
    scout_chunk_words = SCOUT_CHUNK_WORDS,
    scout_concept_cue_patterns = SCOUT_CONCEPT_CUE_PATTERNS,
    scout_doc_secondary_theme_min_share = SCOUT_DOC_SECONDARY_THEME_MIN_SHARE,
    scout_doc_type_top_n = SCOUT_DOC_TYPE_TOP_N,
    scout_document_type_lexicon = SCOUT_DOCUMENT_TYPE_LEXICON,
    scout_embedding_cache_dir = SCOUT_EMBEDDING_CACHE_DIR,
    scout_entity_artifact_gate = SCOUT_ENTITY_ARTIFACT_GATE,
    scout_export_doc_theme_score_matrix = SCOUT_EXPORT_DOC_THEME_SCORE_MATRIX,
    scout_export_final_outline_audit = SCOUT_EXPORT_FINAL_OUTLINE_AUDIT,
    scout_export_method_audit = SCOUT_EXPORT_METHOD_AUDIT,
    scout_export_method_audits = SCOUT_EXPORT_METHOD_AUDITS,
    scout_filler_words = SCOUT_FILLER_WORDS,
    scout_final_outline_governance = SCOUT_FINAL_OUTLINE_GOVERNANCE,
    scout_forbid_numbered_theme_suffixes = SCOUT_FORBID_NUMBERED_THEME_SUFFIXES,
    scout_generic_main_theme_patterns = SCOUT_GENERIC_MAIN_THEME_PATTERNS,
    scout_global_subtheme_uniqueness = SCOUT_GLOBAL_SUBTHEME_UNIQUENESS,
    scout_max_ngram = SCOUT_MAX_NGRAM,
    scout_max_theme_label_words = SCOUT_MAX_THEME_LABEL_WORDS,
    scout_merge_diffuse_themes = SCOUT_MERGE_DIFFUSE_THEMES,
    scout_merge_neighbours = SCOUT_MERGE_NEIGHBOURS,
    scout_method_validation = SCOUT_METHOD_VALIDATION,
    scout_min_chars = SCOUT_MIN_CHARS,
    scout_min_concept_likeness = SCOUT_MIN_CONCEPT_LIKENESS,
    scout_min_distinctiveness_margin = SCOUT_MIN_DISTINCTIVENESS_MARGIN,
    scout_min_subtheme_doc_support = SCOUT_MIN_SUBTHEME_DOC_SUPPORT,
    scout_min_theme_doc_support = SCOUT_MIN_THEME_DOC_SUPPORT,
    scout_min_theme_document_ratio = SCOUT_MIN_THEME_DOCUMENT_RATIO,
    scout_num_themes = SCOUT_NUM_THEMES,
    scout_num_themes_ari_floor = SCOUT_NUM_THEMES_ARI_FLOOR,
    scout_num_themes_auto = SCOUT_NUM_THEMES_AUTO,
    scout_num_themes_coherence_on = SCOUT_NUM_THEMES_COHERENCE_ON,
    scout_num_themes_max = SCOUT_NUM_THEMES_MAX,
    scout_num_themes_min = SCOUT_NUM_THEMES_MIN,
    scout_num_themes_min_coherence = SCOUT_NUM_THEMES_MIN_COHERENCE,
    scout_on_pdf_text_error = SCOUT_ON_PDF_TEXT_ERROR,
    scout_org_entity_patterns = SCOUT_ORG_ENTITY_PATTERNS,
    scout_phrase_semantic_coverage = SCOUT_PHRASE_SEMANTIC_COVERAGE,
    scout_phrase_semantic_top_chunks = SCOUT_PHRASE_SEMANTIC_TOP_CHUNKS,
    scout_premise_probe_file = SCOUT_PREMISE_PROBE_FILE,
    scout_premise_probe_top_chunks = SCOUT_PREMISE_PROBE_TOP_CHUNKS,
    scout_premise_probes_enabled = SCOUT_PREMISE_PROBES_ENABLED,
    scout_protected_domain_phrases = SCOUT_PROTECTED_DOMAIN_PHRASES,
    scout_protected_phrase_bonus = SCOUT_PROTECTED_PHRASE_BONUS,
    scout_protected_phrases_per_cluster = SCOUT_PROTECTED_PHRASES_PER_CLUSTER,
    scout_replace_low_validity_labels = SCOUT_REPLACE_LOW_VALIDITY_LABELS,
    scout_replacement_block_shared_words = SCOUT_REPLACEMENT_BLOCK_SHARED_WORDS,
    scout_source_artifact_patterns = SCOUT_SOURCE_ARTIFACT_PATTERNS,
    scout_stability_fraction = SCOUT_STABILITY_FRACTION,
    scout_stability_resamples = SCOUT_STABILITY_RESAMPLES,
    scout_stability_seeds = SCOUT_STABILITY_SEEDS,
    scout_stem_rules = SCOUT_STEM_RULES,
scout_stop_words = SCOUT_STOP_WORDS,
    scout_strict_theme_governance = SCOUT_STRICT_THEME_GOVERNANCE,
    scout_subtheme_key_replacements = SCOUT_SUBTHEME_KEY_REPLACEMENTS,
    scout_subtheme_key_simple_replacements = SCOUT_SUBTHEME_KEY_SIMPLE_REPLACEMENTS,
    scout_subthemes_per_theme = SCOUT_SUBTHEMES_PER_THEME,
    scout_suppress_parent_child_redundancy = SCOUT_SUPPRESS_PARENT_CHILD_REDUNDANCY,
    scout_suppress_subtheme_main_theme_duplicates = SCOUT_SUPPRESS_SUBTHEME_MAIN_THEME_DUPLICATES,
    scout_theme_min_documents = SCOUT_THEME_MIN_DOCUMENTS,
    scout_theme_mode = SCOUT_THEME_MODE,
    scout_theme_name_min_coverage = SCOUT_THEME_NAME_MIN_COVERAGE,
    scout_tone_keywords = SCOUT_TONE_KEYWORDS,
    scout_transcript_filler_words = SCOUT_TRANSCRIPT_FILLER_WORDS,
    scout_use_quality_gates = SCOUT_USE_QUALITY_GATES,
    scout_weak_label_source_patterns = SCOUT_WEAK_LABEL_SOURCE_PATTERNS,
    scout_weak_main_theme_keys = SCOUT_WEAK_MAIN_THEME_KEYS,
    seed = SEED,
    segment_body = SEGMENT_BODY,
    supplied_gates = SUPPLIED_GATES,
    supplied_themes = SUPPLIED_THEMES
  )
}

#' Path under the step-01 output folder
#'
#' Everything step 01 writes goes under `<run folder>/01_scout/` (needs the run
#' folder, see `run_path()`).
#'
#' @param ... Path parts, as for `file.path()`.
#' @return The path.
#' @keywords internal
#' @noRd
scout_out_path <- function(...) run_path("01_scout", ...)
