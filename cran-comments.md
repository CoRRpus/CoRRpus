## Submission

First submission of CoRRpus 0.1.0.

## Test environments

* Local: Fedora Linux 45, R 4.6.2 (2026-10-29), `R CMD check --as-cran` on the built tarball, with network access (12 Dec 2026)
* Docker (rocker/r-devel): Debian, R Under development (2026-12-07 r91037), `R CMD check --as-cran` on the same tarball, with network access (12 Dec 2026)
* win-builder (R-devel) and rhub: to be filled in after the checks on the public repository
* GitHub Actions (Linux, macOS, Windows): to be filled in after the workflow runs

## R CMD check results

0 errors | 0 warnings | 1 note on R 4.6.2 and on R-devel.

The note is the incoming-feasibility check. It reports "New submission" and the two repository URLs in `DESCRIPTION` (`https://github.com/CoRRpus/CoRRpus` and its `/issues` page) as 404. At the time of these runs the repository was still private. To be updated with the result once the repository is public, before submission.

The R-devel run reports one further note, "Skipping checking HTML validation: no command 'tidy' found", which comes from the check container and not from the package. The container also lacked `tesseract` and `tidyverse` (both in `Suggests`) and the embedding model, so it skipped more tests than the local run.

Local R 4.6.2 test results: 0 failures, 0 warnings, 15 skips, 840 passes. R-devel container: 0 failures, 0 warnings, 19 skips, 615 passes. The skipped tests need the embedding model, `tesseract` or other optional components.

## Notes for the reviewer

* Dependency check (12 Dec 2026): `DESCRIPTION` requires `sbert (>= 0.5.8)` and `onnxr (>= 0.1.2)`. The current CRAN versions are sbert 0.6.0 (published 17 Nov 2026) and onnxr 0.1.2. The package was developed with sbert 0.5.8. With sbert 0.6.0 (and tok 0.2.3) in a separate library, the test suite had no failures, and step 01 on the bundled example gave the same theme outline, number-of-themes table, document-to-theme assignments and cohesion values as the saved output in `inst/extdata/example_output/` (all numeric differences 0). The R-devel check above used sbert 0.6.0.
* `sbert` and `onnxr`, which provide the sentence embeddings, are in `Imports`. The ONNX runtime and the embedding model are installed by the user outside the package (see the README); nothing is downloaded during installation, checks or tests. Examples that need them are in `\dontrun{}` or `\donttest{}`, and tests that need them are skipped when they are missing.
* The vignette shows a saved result from `inst/extdata/example_output/` and does not run the pipeline (a run takes about 16 minutes and needs the embedding model).
* The package bundles 25 public-domain texts in `inst/extdata/` (sources and rights in `inst/extdata/README`).
