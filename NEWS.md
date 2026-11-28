# CoRRpus 0.1.0

First release.

* `run_pipeline()` runs a whole corpus: intake (step 00) and the analysis steps 01 (themes), 04 (input and theme checks), 06 (reading map), 07 (quotes) and 08 (independent verification), each in its own R process, in a new run folder. `check_pipeline_setup()` reports what is missing on the machine and installs nothing.
* Everything runs locally. Text is embedded with a sentence-embedding model through the `sbert` and `onnxr` packages; the ONNX runtime and the model are installed outside this package, and no generative model or web service is used.
* Settings: `pipeline_defaults()` holds the neutral defaults; `resolve_config()`, `read_profile()`, `merge_profile()` and `write_run_config()` show and write the settings a run uses, and a profile file can be passed by path.
* The package ships "The Curiosity Cabinet", 25 public-domain readings with a catalog, and the saved result of one run; `vignette("curiosity-cabinet")` compares that result with the groups the corpus was built around.
* The SCOUT word tokenizers keep accented and non-Latin letters inside a word ("Čapek", "café"), so proper-noun and name-phrase lists no longer contain fragments such as "apek".
