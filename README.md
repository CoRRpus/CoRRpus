# CoRRpus <img src="man/figures/logo.png" align="right" height="139" alt="CoRRpus hex sticker: a skull with crossed bones and the letters RR for eyes" />

CoRRpus orients you on a corpus of PDF readings. It finds candidate themes, maps each reading to a theme and a publication year, pulls out quotable passages, and checks the theme structure with an independent clustering. Everything runs locally in R: text is embedded with a local sentence-embedding model, and no generative model or web service is used. Human review is expected between steps. The themes it proposes are candidates for you to judge, not findings.

![Reading map from the bundled example corpus](man/figures/reading_map.png)

## Install

You need R 4.1 or newer and the system library poppler (for `pdftools`). The embeddings come from the `sbert` package, which builds from Rust source, so install a Rust toolchain (`rustc` 1.77.2 or newer) first.

```r
# install.packages("pak")
pak::pak("CoRRpus/CoRRpus")

# once, to fetch the ONNX runtime and the embedding model
sbert::install_runtime(cuda = FALSE)
sbert::model_download("all-mpnet-base-v2")
```

Optional: the `tesseract` and `png` packages let intake read scanned PDFs (pages with no text layer) and look for a missing author in the page image. `tesseract` needs the Tesseract and Leptonica system libraries and the English training data. Without them, a scanned PDF stops the run with a message. A run never downloads anything itself, and stops with a message if the runtime is missing.

## Quick start

The package bundles 25 public-domain stories, essays and lectures, "The Curiosity Cabinet". Check your setup, then run it with the neutral defaults:

```r
library(CoRRpus)
check_pipeline_setup()   # reports what is missing; installs nothing

src <- system.file("extdata", package = "CoRRpus")
run <- run_pipeline(src, output_dir = "corrpus_runs")
```

A run takes about 16 minutes and writes everything to a new folder under `corrpus_runs/`; `run_pipeline()` returns its path. A saved result is in `inst/extdata/example_output/`, and `vignette("curiosity-cabinet")` walks through it and compares it with the groups the corpus was built around.

## What a run does

| Step | What it does | Main output |
|---|---|---|
| 00 intake | Reads author and year from each PDF's front matter and flags uncertain records | `00_intake/audit/` |
| 01 scout | Finds themes and subthemes, assigns each reading a theme and drafts a codebook | `01_scout/csv/`, outline and report |
| 04 check | Checks the inputs and themes, and writes the run's alert file | `alert.md` in the run folder |
| 06 map | Plots each reading by theme, reading type and year | `06_map/` |
| 07 quotes | Picks the most citable passages from each reading | `07_quotes/` |
| 08 verify | Clusters the readings independently of steps 01 to 07 and compares the result with the themes | `08_verify/` |

Start with `check_pipeline_setup()`. Use `run_pipeline(..., prepare_only = TRUE)` to run intake and inspect the audit before analysis.

## Your own corpus

Put the PDFs in one folder (or one subfolder level, such as one folder per week), then run:

```r
run <- run_pipeline("/path/to/pdfs", output_dir = "corrpus_runs")
```

By default step 01 discovers its own themes. To use your own, pass `themes =` (a named list, or the path of a YAML file). Settings have neutral defaults in `pipeline_defaults()`; put only your changes in a YAML file passed as `config =`, or in a profile passed as `profile =`. `resolve_config()` shows the settings a run would use without starting one.

Read the alert file and the outline first. The flags in `01_scout/csv/SCOUT_Run_Flags.csv` measure reproducibility and fallbacks, not whether a theme is valid.

## Limitations

- Automatic themes are candidates for review. Agreement between the pipeline's own clusterings (ARI) shows reproducibility, not validity.
- Results are sensitive to small changes in the cleaned text, so compare runs only at the same settings.
- Quotes are chosen by structure and embedding similarity. A reader must still check that each one stands on its own.
- When no number of themes passes the stability and coherence checks, the run uses 5 and says so in the alert file.

## More

- Website: https://corrpus.org/ (reference pages, the Curiosity Cabinet article, the changelog and the PDF guide)
- [further_reference.md](https://github.com/CoRRpus/CoRRpus/blob/main/inst/doc/further_reference.md): input and intake details, how themes are found and checked, text cleaning, what a run writes, and settings and profiles
- `vignette("curiosity-cabinet")`: the example run in detail
- `Guide/Pipeline_User_Guide.md`: user guide

## License

Released under the MIT License (see `LICENSE`). The license covers this repository's code and documentation only. The pipeline uses third-party R packages under their own licenses (several, such as uwot, ggrepel, dbscan and cluster, are GPL) and downloads the `all-mpnet-base-v2` model (Apache-2.0) on request. The word-frequency list in `inst/resources/` has narrower terms (see `inst/resources/README.md`). No corpus PDFs are included other than the public-domain example; you are responsible for the rights to the documents you analyze.
