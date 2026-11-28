# CoRRpus: Two-Page User Guide


**What it does.** A local, full-text pipeline that orients you on a
qualitative literature corpus: it discovers themes, maps each reading to
them, pulls quotable passages, and independently checks the theme
structure by clustering. Everything runs on your machine. A human
reviews the themes between runs.

## 1. Set up

| Need | Detail |
|----|----|
| Install | R 4.1 or newer, then `pak::pak("CoRRpus/CoRRpus")`. The R packages it needs come with it. |
| System | poppler (for pdftools) |
| Optional | the `tesseract` R package (OCR for scanned PDFs with no text layer; install it with `install.packages("tesseract")`) |
| Embeddings (sbert) | Needs a Rust toolchain to install (its dependency `tok` builds from Rust source). Then run once in R: `sbert::install_runtime(cuda = FALSE)` and `sbert::model_download("all-mpnet-base-v2")`. Both are cached locally, so later runs work offline. |

**Corpus.** Put the PDFs in one folder, or one subfolder level (for
example one folder per week). Intake (step 00) reads the author and year
from each PDF’s front matter and flags uncertain records; pass
`bibliography =` (a `.csv`, `.ris` or `.bib` file) to correct them. At
least 3 readable PDFs are needed. `check_pipeline_setup()` lists
anything missing on your machine and installs nothing.

## 2. Run it

**Discovery mode (default):**
`run_pipeline("path/to/pdfs", output_dir = "corrpus_runs")` runs intake
(00), then steps 01, 04, 06, 07 and 08 with step 01 discovering its own
themes, and returns the run folder. **Supplied-theme mode:** pass
`themes =` (a named list, or the path of a YAML file). Step 01
deductively scores them with local embeddings; no LLM is used. Weak,
short or ambiguous cases stay **Unassigned**, and a broad theme takes
most assignments, so write narrow descriptions. The thresholds (cosine
\>= 0.35, margin \>= 0.08, two supporting chunks) are not calibrated
probabilities. Steps 06-07 keep the assignment status; 08 still clusters
independently. Saved themes: `<run>/provenance/supplied_themes.yaml`;
reuse them with `themes =`.

**Writing themes:** use a short name, a 1-2 sentence definition of what
supporting evidence would discuss, and concrete keyword phrases.

``` r
run <- run_pipeline("pdfs", "corrpus_runs")                        # all steps, new run folder
run_pipeline(run = run, steps = c("06", "07"))                     # some steps, existing run
run_pipeline("pdfs", "corrpus_runs", profile = "example_quote_patterns")  # new run with a shipped profile
```

The example corpus (“The Curiosity Cabinet”, 25 public-domain readings)
is in `system.file("extdata", package = "CoRRpus")`; a run on it takes
about 16 minutes. Each step runs in its own R process, and its console
output is in `logs/` in the run folder. Do not run steps 06 and 08 at
the same time.

| Step | Purpose | Main output (inside the run folder) |
|----|----|----|
| 01 Scout | Supplied mode: deductive scoring with abstentions. Discovery mode: passage clustering and a governed theme outline | `01_scout/scout/` PDF report, `01_scout/csv/SCOUT_*.csv`, `01_scout/yaml/02_scout_draft_codebook.yaml` |
| 04 Input check | Checks the themes against the draft codebook and the PDF file names, and writes the alert file | `<run>/alert.md` |
| 06 Reading map | Places each reading on a map by theme and year | `06_map/figures/06_slrme_reading_map.pdf` and `06_map/csv/` |
| 07 Quotes | Selects about 10 diverse passages per article that pass structural filters, ranked by embedding similarity to the article’s theme centre | `07_quotes/quote_final_top_quotes.csv`, `quote_final_report.pdf` |
| 08 Verify | Independent, inductive check: clusters documents without prior themes or assignments, labels emergent clusters, then compares with step 06’s theme assignments | `08_verify/csv/08_verify_*.csv`, cluster maps in `08_verify/figures/` |

Step 08 clusters documents without prior themes or assignments; its
comparison with step 06 is an agreement audit, not proof that the
codebook is valid. Do not force the results to agree.

## 3. Review loop (discovery mode)

1.  Run all steps once. Open `<run>/alert.md`. It lists theme
    suggestions, failovers and hard stops, each with the run ID, git
    commit and config checksum.
2.  Read the draft themes in the step 01 report and the step 04 alert.
    Copy the theme names and terms from
    `<run>/01_scout/yaml/02_scout_draft_codebook.yaml`, edit them, and
    paste them under `themes:` in your settings file (passed as
    `config =`) (each theme as `keywords:`, optionally with a
    `description:`). Check the `name_confidence` column of
    `SCOUT_Theme_Outline.csv` first: “low” marks a name that is a weaker
    pointer (built from words, chosen by closeness to the theme’s
    centre, or a phrase used by under a third of the theme’s PDFs), so
    read that theme’s representative chunks before keeping the name. The
    naming rule is in
    [further_reference.md](https://github.com/CoRRpus/CoRRpus/blob/main/inst/doc/further_reference.md).
3.  Run again with `themes =` or `config =`. Step 01 now scores the
    readings against your themes (supplied mode), and steps 06 and 07
    use the result.
4.  Use the step 08 output (resolution ladder, prior-theme validation,
    stability) to judge whether your themes hold up independently.

## 4. Configuration

Every setting has a neutral default in `pipeline_defaults()`. Put only
your changes in a YAML file and pass it as `config =`; never edit a
run’s copy in `<run>/config/`, which records what that run used.

| Block | Holds |
|----|----|
| `course:` | Course-specific word lists (stop words, artifact terms, organisation patterns, tone keywords). Empty by default; fill them or load a profile for a course. |
| `shared:` | Settings common to all steps: `seed` (42), `pdf_root_dir`, `embedding_model`, `embedding_batch_size`, `ocr_fallback_threshold`, `on_unreadable_pdf`, `segment_body`, `detect_boilerplate` |
| `step_NN_*:` | Each step’s settings and `fallbacks:` (01: `scout_num_themes: auto`, theme count) |
| `files:` | Optional corrections to the citation label (`short_cite`) and `year` of a PDF; each entry names the PDF by its `file` path under `pdf_root_dir`. |

**Profiles.** The defaults are neutral. `profile =` (new runs only; a
YAML path, a shipped profile name such as `"example_quote_patterns"`, or
a list) applies a profile over them: a profile setting replaces the
default as a whole, except inside `step_07_quotes: quote:`, where each
setting is replaced on its own; an unknown block or setting stops the
run. `run_info.yaml` records the profile and its md5.

**Seeing the settings.**
`resolve_config(profile = "example_quote_patterns")` shows the settings
a run would use without starting one. Help: `?CoRRpus::resolve_config`.
Each run logs the settings it used in `0N_effective_config.yaml` (N = 1,
7, 8); `n_from_shipped_defaults` should be 0.

**Body segmentation.** `shared: segment_body: true` (the default) cuts
front and back boilerplate (Project Gutenberg header and licence,
download banners, reference lists, footnote tails, print footers) from
the text that steps 01, 07 and 08 analyse; the raw text cache is kept,
and author and year still come from the metadata. Step 01 lists every
cut in `01_scout/csv/SCOUT_Segmentation_Audit.csv`; correct a wrong cut
with `segment_overrides`. `false` analyses the whole text. It changes
the clusters and themes, so compare runs only at the same setting.

**Repeated boilerplate.** `shared: detect_boilerplate: true` (the
default) removes five-word sequences that open or close at least 20% of
the documents (and at least 5) from the first and last 3,000 characters
of each body, and stops a phrase concentrated at document edges from
naming a theme. Cuts are listed in
`01_scout/csv/SCOUT_Boilerplate_Audit.csv` and
`SCOUT_Phrase_Edge_Rejections.csv`. Under 5 documents the detector is
off and an alert says so; it needs `segment_body: true`.

**Failovers and hard stops.** Each `fallbacks:` setting chooses what a
step does when something goes wrong; `stop` halts the run, and every
failover is written to the alert file. An unreadable PDF stops the run
by default; `shared: on_unreadable_pdf: skip` lists such files in
`config/skipped_pdfs.txt` and continues.

## 5. What makes a run reproducible

- One seed (`shared: seed: 42`) for all steps. The same corpus, settings
  and seed give identical outputs, with no generative model in the loop.
- Each run is its own folder under `output_dir`. Outside it, a run
  writes only the embedding cache (`<output_dir>/cache/embeddings/` by
  default; set `cache_dir`). `run_info.yaml` records the code version,
  step status and timings; `logs/` has each step’s console output.
- Embeddings of steps 01, 07 and 08 are keyed by a hash of the model,
  batch size, library version and every embedded text. Delete the
  embedding cache if you re-download a model at a new revision under the
  same name.
- Text extraction repairs three PDF defects
  ([further_reference.md](https://github.com/CoRRpus/CoRRpus/blob/main/inst/doc/further_reference.md)):
  scanned columns (Tesseract mode 3), pages in a font with no Unicode
  map (read again with OCR; `used_ocr` is `TRUE`), and dropped ff/fi/fl
  ligatures (“ofcers”, repaired only in clearly damaged documents).

## 6. Limits, and where the detail is

Automatic themes are candidates for review: ARI and the quality flags
measure reproducibility and rule compliance, not validity, and chunk
size, `scout_min_chars`, `scout_max_ngram` and the step 07 settings are
untuned defaults.

The method, the full configuration reference, and the caches and outputs
are in
[further_reference.md](https://github.com/CoRRpus/CoRRpus/blob/main/inst/doc/further_reference.md).
