# Further reference

Detail behind the [README](https://github.com/CoRRpus/CoRRpus/blob/main/README.md): how a run treats its input, how themes are found and checked, what the text cleaning does, what each run writes, and how settings work. For a first run, start with the README and `vignette("curiosity-cabinet")`.

## Prerequisites in full

- R packages: the `Imports` of `DESCRIPTION`, which installing the package pulls in.
- `sbert` computes the embeddings in steps 01, 07 and 08 (model `all-mpnet-base-v2`, through ONNX Runtime). Its dependency `tok` is built from Rust source, so a Rust toolchain (`rustc` 1.77.2 or newer) is needed to install it (for example `sudo dnf install rust cargo` on Fedora). After installing, run once in R: `sbert::install_runtime(cuda = FALSE)` and `sbert::model_download("all-mpnet-base-v2")`. These download the ONNX Runtime (to `~/.local/share/R/onnxr`) and the model (to `~/.cache/R/sbert`). A run stops with a message if the runtime is missing and never downloads anything itself.
- System: Poppler (used by `pdftools`).
- Optional: `tesseract` and `png` (both `Suggests`; install them with `install.packages(c("tesseract", "png"))`). With both installed, intake runs OCR on pages with no text layer and also looks in the page image for an author the text layer lacks. `tesseract` needs the libtesseract and Leptonica system libraries and the `eng` training data. Without them `run_pipeline()` says so, intake reads the text layer only, and a PDF with no text layer stops the run with a message that asks you to install them; an author missing from the text layer is then flagged for review instead of searched for.
- `check_pipeline_setup()` reports what is missing and installs nothing. Each run saves its own check as `provenance/dependency_audit.csv`.

## Preparing a run

**Input layout.** Put the PDFs in one folder, or one subfolder level (for example one folder per week). Mixed levels are rejected. Originals are never changed: intake copies them into the run folder (`00_intake/pdfs/`) under author-and-year names, and later steps read the copies.

**Author and year** come from each PDF's printed front matter. A file name is used in two narrow ways: a family name in it picks among name lines the front matter already prints, and a single year or ISO date in it supplies a year when the front matter prints none (`date_source` is `filename_date` and `needs_review` is set). A Project Gutenberg release date is never used as a year; without a printed original publication year the label is `nd`. Uncertain records are flagged in `00_intake/audit/Pipeline_00_results.csv` without pausing the run.

**Bibliography.** `bibliography =` takes one or more `.csv`, `.ris` or `.bib` files. A record is matched to a PDF only through an identifier read from the PDF itself (a DOI, ISBN, URL or a report number printed on its title page, which must also agree on title); a matching record supplies author and year. A PDF with no printed identifier is never matched, so check `catalog_status` in `00_intake/audit/Pipeline_00_results.csv`. The files' paths and checksums are saved in `provenance/bibliography_md5.csv`. A catalog CSV uses the columns `id`, `type`, `title`, `authors`, `editors`, `doi`, `isbn`, `url`, `report_number`, `edition`, `parent_id`, `parent_title`, `chapter_number`, `publication_print`, `publication_online`, `publication_other`, `accepted_date`, `received_date`, `accessed_date`, `downloaded_date`, `date_status` and `provenance` (other columns are ignored). `date_status` is blank or `undated`; `undated` overrides a printed date and gives the `nd` label. The bundled `inst/extdata/catalog.csv` has none of the identifier columns and matches nothing.

**Corrections.** To fix a citation label or year, add entries under `files:` in the YAML you pass as `config =`, and start a new run (`config` does not apply with `run =`). Each entry has `file` (the path of the prepared copy under `00_intake/pdfs/`, which has the author-and-year name intake gave it) and `short_cite` and/or `year`, and replaces the inferred value for that PDF in steps 04, 06 and 07. An entry naming a PDF that is not in the folder stops the run. Step 04 lists PDFs that have no year in the alert file.

**Inspect first.** `run_pipeline(..., prepare_only = TRUE)` runs intake only; read the audit, then start the analysis steps on that run with `run_pipeline(run = <run folder>)`.

**Unreadable PDFs.** A PDF that neither embedded text nor OCR can read stops the run by default. With `shared: on_unreadable_pdf: skip` in your settings, every PDF is read once before the analysis steps, the unreadable ones are listed in `config/skipped_pdfs.txt` and in the alert file, and the analysis steps work on the rest. `run_info.yaml` records the mode and the skipped names. The setting applies after intake: a PDF that intake itself cannot read still stops the run.

**Minimum size.** Step 01 stops if the folder holds fewer than 3 PDFs, and again after text extraction if fewer than 3 documents have at least `scout_min_chars` characters.

**Running steps again.** `run_pipeline(run = <run folder>, steps = c("06", "07"))` reruns some steps in an existing run. A run's own `config/execution_config.yaml` is a record: change settings in your own file and start a new run, and use `run =` to repeat steps unchanged. Changing themes, evidence thresholds or the prepared PDFs requires rerunning step 01 before the later steps. Steps 06 and 08 should not run at the same time.

## Themes

### Discovery mode

By default (no `themes =`) step 01 discovers its own themes and no prompt appears. Themes of a discovery run stay provisional until you review them. To review them, copy each theme name from `01_scout/yaml/02_scout_draft_codebook.yaml` into a `themes:` block in your settings file (or pass it as `themes =`), put that theme's terms under `keywords:`, and start a new run: step 01 then scores the readings against them.

**Number of themes.** `scout_num_themes: auto` is the default. Step 01 clusters the PDFs for every k from `scout_num_themes_min` (3) to `scout_num_themes_max` (8) and keeps the k that:

1. gives exactly k themes after the minimum-size fold (`scout_theme_min_documents`);
2. has a mean resample adjusted Rand index of at least `scout_num_themes_ari_floor` (0.6; 3 seeds, 10 resamples of 80% of the PDFs), and among those the highest cosine silhouette;
3. has a least coherent theme of at least `scout_num_themes_min_coherence` (0.05; mean NPMI of its top 10 words over 100-word windows).

If no k reaches the stability floor, the most stable eligible k is used (tier `most_stable`). If no k is eligible, or no stable k reaches the coherence floor, 5 themes are used, the alert file says so and the run is flagged `default_k_used`. `01_scout/csv/SCOUT_Num_Themes_Selection.csv` lists every k tried with its scores and tier (`selection_failed`, `no_coherent_k`, `most_stable` and others), and `01_scout/logs/01_effective_config.yaml` records the k chosen. Set a whole number to turn the selection off. Limits: the scores describe the clustering before the diffuse-theme merge, so a chosen k can still end with fewer themes; the 0.05 and 0.6 floors are sanity checks, not significance tests (a shuffled-feature null gives a 95th-percentile resample index of 0.53 to 0.72); and the choice between eligible k rests on silhouette differences of about 0.05 at most.

### Supplied-theme mode

Pass `themes =` (a named list, or the path of a YAML file), or set `themes:` in `config` or a profile. Each theme has a name and, for each, `keywords:` and optionally `description:`; 2 to 8 themes are allowed. A non-empty `themes:` makes the run a supplied-theme run, and `themes =` overrides a `themes:` setting. To reuse the themes of an earlier run, pass `<run folder>/provenance/supplied_themes.yaml`. Changes to themes affect new runs only.

Step 01 tests the themes with local sentence embeddings, bypassing its discovery, renaming and backfill rules. No language model is used. A reading gets a primary theme only when at least two non-overlapping, non-artifact chunks each have cosine similarity of at least 0.35 and exceed every competing theme by at least 0.08. These values are initial thresholds, not calibrated probabilities. Short readings, weak evidence, close competitors, and readings with more than one supported theme stay **Unassigned**. A reading with nothing accepted and exactly one theme with exactly one supporting chunk gets status `weak_match` and the theme in `weak_theme`; its `main_theme` stays Unassigned. All supplied themes stay in the codebook even if no reading qualifies. The thresholds are settings under `step_01_scout` (`scout_supplied_*`); check them against evidence you have reviewed before relaxing them. Read `01_scout/csv/SCOUT_Supplied_Assignments.csv`, `SCOUT_Supplied_Theme_Scores.csv` and `SCOUT_Supplied_Evidence.csv` for the decisions and the supporting text.

**Writing theme descriptions.** For a definition, write one or two sentences saying what evidence would support the theme, not another label, for example "How leaders improve decision speed and quality when information is incomplete or changing." Keywords should be concrete phrases or alternate wording ("decision quality, incomplete information, adaptive decisions"); they feed the embedding comparison and are not an exact-match checklist. Write narrow, concrete descriptions: a broad theme takes most of the assignments, and rewording a theme can move many readings between themes. Treat weak-match readings as pointers.

### What the later steps do with the themes

- Step 06 assigns no themes of its own and does not embed text. Each reading carries the theme step 01 gave it: in discovery mode from `SCOUT_Document_Reconnaissance.csv`, with the share of its chunks that lean to that theme as `relevance`; in supplied mode from `SCOUT_Supplied_Assignments.csv`, with the strongest cosine similarity as `relevance`. In discovery mode a reading whose step 01 theme is not among the configured themes is shown as Unassigned; rerun step 01 with the reviewed themes. Readings that step 01 did not analyse (too little text) are left out of the map, and an alert names them.
- Step 07 drops passages that fail structural filters (length, citations, boilerplate, layout damage, incoherent prose), then ranks the rest by embedding similarity to the centre of the theme step 01 gave the article (supplied mode: the embedded theme definition). An article with no theme is ranked against its own centre and flagged `document_centroid` in the `scoring_basis` column. There are no word lists or weights. Filtering is per quote, so a weak document does not block its other passages; `quote_document_quality.csv` reports each document's yield but gates nothing. A high similarity marks a passage typical of the theme; it does not establish that the quote supports the theme.
- Step 08 clusters independently of steps 01 to 07. It writes `08_verify_prior_theme_agreement.csv`: the adjusted Rand index between each independent solution and the themes, over documents in a cluster that carry a theme (1 is the same grouping, about 0 is chance). Its theme summaries exclude Unassigned readings and keep them in the full comparison audit.

## Text cleaning

### Body segmentation

`shared: segment_body: true` (the default; `false` analyses the whole text) removes front and back matter before analysis: the Project Gutenberg header and licence, title and download banners, reference lists, footnote tails, print footers, closing author biographies, web comment widgets, bare page numbers at either end, running page headers and footers (a word run that repeats once per page), every regular expression in `publisher_phrases`, and, in speaker-turn transcripts (repeated `NAME:` labels), every turn by the interviewer, so only the interviewee's words are analysed. Steps 01, 06, 07 and 08 read the body; the raw text is kept in `cache/text` and the body is written to `cache/text_body`. Author and year come from the metadata, not the body.

Step 01 records each cut and detector in `01_scout/csv/SCOUT_Segmentation_Audit.csv` and in new columns of `SCOUT_Metadata.csv`. The default `publisher_phrases` in `R/defaults.R` are generic download and licence notices; add the notices that appear in your own readings. Turning segmentation on or off can change the step 08 clusters, so compare runs only at the same setting.

### Repeated boilerplate

`shared: detect_boilerplate: true` (the default) adds a corpus-level cut after the segmentation: a five-word sequence (digits read as one) that opens or closes at least 20% of the documents, and at least 5, is removed from the first and last 3,000 characters of each body. This takes cover pages, download stamps and wrapper lines that differ only in a title or number. After text extraction, step 01 scans every body, saves the flag set in `cache/boilerplate/flags.txt` so steps 06 and 08 cut the same text, and lists every cut in `01_scout/csv/SCOUT_Boilerplate_Audit.csv`.

The same setting turns on a guard on theme names: a keyphrase or author keyword is not used as a name when at least half its occurrences are in the first or last 1% of a document, in at least 3 documents; rejections are in `SCOUT_Phrase_Edge_Rejections.csv`. Under 5 documents the detector is off (an alert says so) and the guard stays on. Limits: it needs `segment_body: true`; a cover that differs in every document, and sequences in fewer than 5 documents, are not cut; the thresholds are constants in `R/boilerplate.R`.

### Chunks that are not argument text

Step 01 also drops whole chunks that are reference lists (5 or more author-date entries), contents lists (5 or more entries such as "Book I 3" or "Chapter 4 79") and acknowledgments (2 or more thanks or permission phrases). Each drop is listed in `01_scout/csv/SCOUT_Chunks_Dropped.csv`. The rules are constants in `R/chunk_filter.R`. A review header such as "..., 272 pp. Name, Institution, Country" is cut from the start of the document.

### PDF text repairs

Three repairs run when a PDF's text is first extracted (`R/text_repair.R`, `R/utils.R`), because some PDFs store text in ways `pdftools` cannot read faithfully.

- Scanned pages are read with Tesseract page segmentation mode 3 (automatic layout), so a two-column scan is read one column at a time. The `tesseract` default, mode 6, reads across the columns.
- A page whose font has no Unicode map reads as a shifted alphabet ("WKH" for "the"). The page is detected by its function words ("the", "and", "that" and others) written in an alphabet shifted by one fixed amount (at least 3 such words of at least 2 kinds, and at least 0.5% of the page's tokens) and is read again with OCR. The run reports it (`OCR PAGES`) and the document's `used_ocr` is `TRUE`.
- A font that stores ff, fi, fl, ffi or ffl as one glyph with no Unicode value leaves an f in the text ("ofcers" for "officers"). A word that is not in the word list `inst/resources/english_words.txt` is repaired when exactly one way of reading one of its f letters as a ligature gives a word in the list. The repair applies to a document only when it reaches 10 repairs per 10,000 words and at least 3 repairs. A damaged word whose repair is not in the list (about 21,000 common words) stays as extracted.

## Theme names, stability and flags

Theme names and subthemes come from one scorer (`R/scout_naming.R`; the rule is in its header). Every 1-to-4-word phrase used in at least 2 PDFs of the theme, and in at least a quarter of them, is scored on how close it is to the theme's centre, how much more the theme covers it than any other theme, and how many of the theme's PDFs use it. Names, -ed/-ly endings and line-break fragments are penalised, and cover-page phrases are dropped. A function word at the start or end of a phrase, or a personal pronoun anywhere in it, cuts the score to a tenth; other stop words at an end keep a smaller penalty. A theme name starts with a capital letter, and a word the corpus writes in capitals (at least 3 times, and in 80% of its uses, such as "AI") keeps them in names and subthemes.

The best phrase names the theme when it scores at least 0.75 of the best single word. Otherwise the name falls back in two steps, still with no language model:

1. The phrase with the best contrast, own coverage and literal coverage, if its centre similarity is at least 0.8 of the best word's (`label_source` is `phrase`).
2. The 2-to-3-word term used in the theme's PDFs that is closest to this theme's centre and closer to it than to any other theme (`label_source` is `similarity`). Here an "article + one word" term ("the darkness") also competes, and if it scores at least five times the best phrase the theme is named by the word alone.

Only if neither exists is the name three words, joined with commas. A phrase whose adjacent word pairs are capitalised in at least 80% of at least 2 uses ("Notre Dame") is skipped as a name and as a subtheme. `SCOUT_Theme_Outline.csv` has a `name_confidence` column: "low" for word names, `similarity` names, fallback phrases used by under a third of the theme's PDFs (`thin_phrase`) and the deterministic fallback, "normal" otherwise. The name is not changed by it; read the representative chunks before relying on any name.

`SCOUT_Cluster_Stability.csv` and `SCOUT_Document_Stability.csv` describe the final themes. When a diffuse-theme merge is accepted, each re-made cluster takes the final theme most of its PDFs belong to. The numbers before the merge are in `SCOUT_Cluster_Stability_Pre_Merge.csv` and the original clusters in `SCOUT_Pre_Merge_Clusters.csv`. `SCOUT_Run_Flags.csv`, the alert file and the top of the outline PDF list the flags:

- `default_k_used`: the number of themes fell back to the default;
- `themes_merged`: a diffuse-theme merge was accepted;
- `low_resample_stability`: mean resample ARI under 0.6;
- `low_theme_cohesion`: a theme whose PDFs stay together in under 60% of resamples.

The 0.6 floor is uncalibrated. No flag does not mean the themes are valid: the flags measure reproducibility and fallbacks, not whether a reader would agree with a theme.

## Step 08 clustering

Step 08 clusters in a 12-dimensional PCA space, not on the full embeddings and not on the UMAP map (UMAP is used only for the figures). Each document is split into text windows, which are embedded, averaged per document and scaled to unit length; `build_cluster_space_pca()` runs `prcomp`, keeps the first 12 components and rescales each row to unit length. The 12 is a fixed constant, not a setting, and cluster boundaries depend on it, so read the result as one reasonable partition at this document count and not the only one. The batch size for window embeddings is capped at 4, the label text at 12000 characters per document, the longest label term at 4 words, and the terms kept per cluster at 30; these are fixed too.

`run_hdbscan()` calls `dbscan::hdbscan` with `minPts` taken from each resolution's `min_cluster_size`. A resolution whose `min_cluster_size` repeats a coarser one (macro and meso are both 3 below about 50 documents) would give the same clusters, so it is not built: `08_verify_resolution_ladder_summary.csv` lists it with `same_as` set, and it has no figure or rows in the other step 08 files. Step 08 is slow (several minutes on a cold run, including text extraction and embeddings).

## What a run writes

`run_pipeline(input = ...)` creates `<output_dir>/<YYYYMMDD_HHMMSS>_full/` (with `input = NULL` the folder has no `_full` suffix, and no `00_intake/` or `provenance/`) and writes nothing outside `output_dir` and the embedding cache. The folder holds:

| Item | Contents |
|---|---|
| `config/execution_config.yaml` | the settings the run used (a record; do not edit it) |
| `00_intake/` | the prepared PDFs and the intake audit |
| `01_scout/`, `06_map/`, `07_quotes/`, `08_verify/` | each step's CSVs, figures and reports |
| `alert.md` | suggestions (theme review), runtime failovers and hard stops, each with the run ID, config checksum and, when the working directory is a git repository, its commit |
| `logs/` | each step's console output |
| `provenance/` | input and bibliography MD5 checksums, the CoRRpus version (`package.yaml`), installed package versions, R session information, the seed (`invocation.yaml`), the initial config, supplied themes, the dependency audit |
| `run_info.yaml` | step status and timings, the theme mode and source, the profile used (a path or shipped name) |

These records support reproducing a run with the same inputs and environment. They do not install a locked environment or guarantee identical results across R, package, embedding-model or platform changes.

**Alerts and fallbacks.** The fallback choices live in the `fallbacks:` blocks of steps 04, 06, 07 and 08 and, for PDF reading, in `shared:` (`on_unreadable_pdf`, `on_pdf_text_error`); defaults are in `R/defaults.R`, and setting one to `stop` halts the run at that point. Missing-key warnings stay in the `*_effective_config.yaml` logs, not in the alert file.

**Caches.** Steps 01, 06 and 08 share one text cache per run (`cache/text` and `cache/metadata`): whichever reads a PDF first writes the text, and the others reuse it. Step 07 reads the cached text (the body, `cache/text_body`, when `segment_body` is on) and does not write it. The cache metadata records the OCR threshold, and an entry made with a different threshold is ignored. The embeddings of steps 01, 07 and 08 are kept in `<cache_dir>/embeddings` (`cache_dir` defaults to `<output_dir>/cache`), shared by the runs that use it. Each file name carries a hash of the model, batch size, `sbert` package version and every embedded text, so a new run on an unchanged corpus and settings skips the embedding, and any change recomputes it. Old files are not deleted automatically. The settings `scout_embedding_cache_dir`, `quote_embedding_cache_dir` and `verify_embedding_cache_dir` take effect only with `cache_dir = NULL` (relative paths are then resolved from the working directory; `""` turns a cache off). Delete a run folder to discard it.

## Settings

Every setting has a default in `pipeline_defaults()` (`R/defaults.R`), which documents each one. Your own settings file (passed as `config =`) holds only what you change and may be nearly empty. A run starts from `pipeline_defaults()`, applies `config`, then `profile`, and writes the result to `config/execution_config.yaml`. Keys keep the layout of the defaults, and a key the defaults do not have stops the run. A list you give replaces the default list as a whole. The sections of the defaults, in order:

- `themes:` your own themes (empty by default: step 01 discovers them, and step 04 adds a suggestion to the alert file listing the discovered ones). `run_info.yaml` records the theme mode, the themes' source and, in supplied mode, the supplied themes.
- `course:` word lists tied to a particular set of readings (extra stop words, artifact terms, organisation patterns, `scout_tone_keywords`). The shared stop-word list is `inst/stopwords/stopwords.txt` (`shared: stop_words_file`; a path that does not exist is looked up among the files shipped in `inst/`); `extra_stop_words` adds your own words to it. In the defaults most of these lists are empty.
- `shared:` settings with the same value in every step (for example `seed`, `pdf_root_dir`, `embedding_model`, `embedding_batch_size`, `embedding_chunk_words`, `embedding_chunk_overlap`, `segment_body`, `detect_boilerplate`, `ocr_fallback_threshold`, `stop_words_file`, `publisher_phrases`, `on_unreadable_pdf`, `on_pdf_text_error`; a setting belongs to exactly one block). The default seed is 42.
- `step_01_scout:`, `step_04_files:` (only a `fallbacks:` block, `on_missing_metadata`: `nd` or `stop`), `step_06_map:`, `step_07_quotes:` (the `quote:` block holds all of step 07's quote settings), `step_08_verify:`: each step's own settings.
- `files:` (top level, empty by default): corrections to the citation label and year, described under "Preparing a run".

The defaults are neutral. Lists tied to one set of readings (the `course:` block, `scout_tone_keywords`, `scout_document_type_lexicon`, and in step 07's `quote:` block `clipped_word_fragments`, `title_author_patterns`, `running_head_patterns` and `list_artifact_phrases`, among others) are empty or hold only generic notices (JSTOR, EBSCO, Wiley, Project Gutenberg). Values tuned to your readings belong in a profile.

**Profiles.** A profile (`profile =`: a YAML path, the name of a profile shipped in `inst/profiles/`, or a named list) is applied over the defaults and your `config`, in that order. A profile setting replaces the shipped value as a whole, except inside `step_07_quotes: quote:`, where each setting is replaced on its own. An unknown block or setting stops the run. `profile` does not apply when you rerun steps with `run =`. A profile given as a path or shipped name is recorded in `run_info.yaml` (`profile`, `profile_md5`) when the run executes steps, and its file is copied to `provenance/`.

A step reads `course` + `shared` + its own block + `themes` + `files`. A setting defined in more than one of those stops the run. If a run's `config/execution_config.yaml` lacks a key, the loader fills it from `pipeline_defaults()` and warns; a key missing from both stops the step with a message that names it. Each run records the settings it used, and whether each came from the run's YAML or from `pipeline_defaults()` (`shipped_default`), in `01_scout/logs/01_effective_config.yaml`, `07_quotes/07_effective_config.yaml` and `08_verify/logs/08_effective_config.yaml`. Check `n_from_shipped_defaults` in these files (0 for a normal run). Step 06 reads its settings directly and does not write one.

**Defaults that were not tuned.** These are starting values, not results of a sweep: `embedding_chunk_words: 250` and `embedding_chunk_overlap: 25` (the chunk size only has to stay below the embedding model's 384-word-piece limit), `scout_min_chars: 300`, `scout_max_ngram: 5`, and the `step_07_quotes:` settings (quote length bounds, window sizes, quotes per article and the filter thresholds). Step 07 has no intrinsic quality metric until a human has checked its quotes, so its settings cannot be tuned on a score. Review them for your corpus.

To see what a profile or settings file does without starting a run:

```r
library(CoRRpus)
cfg <- resolve_config(profile = NULL, user_config = "my_settings.yaml")
cfg$step_07_quotes$quote$max_sentence_window
cfg$themes   # empty: discovery mode; a non-empty list: supplied-theme mode
cfg$files    # empty: citation label and year inferred
```

## Exported functions

`?CoRRpus::pipeline_defaults` and so on.

| Function | Arguments | Use |
|---|---|---|
| `run_pipeline()` | see `?run_pipeline` | A whole run in a new run folder, or some steps again in an existing one. |
| `check_pipeline_setup(input, prepare_only)` | optional; `prepare_only` limits the check to what intake needs | Reports missing packages, system tools, the ONNX Runtime and the embedding model; installs nothing. |
| `pipeline_defaults()` | none | The neutral settings, as a named list of blocks (`themes`, `course`, `shared`, `step_01_scout`, `step_04_files`, `step_06_map`, `step_07_quotes`, `step_08_verify`, `files`). |
| `read_profile(x)` | `x`: `NULL`, a YAML path, a shipped profile name, or a named list | A profile as a list. |
| `merge_profile(base, profile)` | `base`: a settings list; `profile`: a list in the same layout | `base` with the profile's settings replacing the defaults. An unknown block or setting is an error. |
| `resolve_config(profile, user_config, base)` | `profile`: path or list, `NULL` for none; `user_config`: path or list (default: `pipeline_config.yaml` in the working directory if it exists; pass `NULL` for none); `base`: default `pipeline_defaults()` | The settings a run would use, without writing anything. |
| `write_run_config(out_path, profile, user_config, base)` | as `resolve_config()`, plus the file to write | Writes the merged settings as a run's `execution_config.yaml`. |

The package also exports lower-level step functions and run-folder helpers (`run_intake()`, `run_dir()`, `run_path()`, `load_run_config()`, `run_scout_corpus_orientation()`, `run_reading_map()`, `run_quote_extraction()`, `run_verify_cluster_validation()`). They need a run folder (`QRP_RUN_DIR`) and settings read the way the steps read them, so use `run_pipeline()` rather than calling them directly.

## Limitations in full

- The automatic themes are candidates for human review, not findings. ARI (agreement between the pipeline's own clusterings) and the quality flags measure reproducibility and rule compliance; they do not show that a theme is valid or useful.
- Results are sensitive to small changes in the cleaned text. Compare runs only at the same settings.
- The supplied-theme thresholds (cosine 0.35, margin 0.08) are initial values, not calibrated probabilities.
- With few documents (a few dozen), the number-of-themes selection and the step 08 clusters are one reasonable partition, not the only one.
- No generative model is used. Quotes are chosen by structure and embedding similarity, and a reader must still check that each one stands on its own.
