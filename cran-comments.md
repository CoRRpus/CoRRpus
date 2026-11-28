## Submission

First submission of CoRRpus 0.1.0.

## Test environments

* Local: Fedora Linux, R 4.6.2 (`R CMD check --as-cran`, offline)
* GitHub Actions: Linux, macOS and Windows (to be filled in after the workflow runs)
* win-builder (R-devel) and rhub: to be filled in

## R CMD check results

0 errors | 0 warnings | 0 notes (to be updated with the final run, including any note the network checks add)

## Notes for the reviewer

* Dependency check (28 Nov 2026): `DESCRIPTION` requires `sbert (>= 0.5.8)` and `onnxr (>= 0.1.2)`. The package was developed with sbert 0.5.8 and onnxr 0.1.2. With the current CRAN sbert 0.6.0 (onnxr 0.1.2 unchanged) in a separate library, the test suite (891 expectations, none failing or skipped), the offline `R CMD check --as-cran` and the step 01 output for the bundled example were the same as with 0.5.8. To be re-checked against the CRAN versions before submission.
* `sbert` and `onnxr`, which provide the sentence embeddings, are in `Imports`. The ONNX runtime and the embedding model are installed by the user outside the package (see the README); nothing is downloaded during installation, checks or tests. Examples that need them are in `\dontrun{}` or `\donttest{}`, and tests that need them are skipped when they are missing.
* The vignette shows a saved result from `inst/extdata/example_output/` and does not run the pipeline (a run takes about 16 minutes and needs the embedding model).
* The package bundles 25 public-domain texts in `inst/extdata/` (sources and rights in `inst/extdata/README`).
