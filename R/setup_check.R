# ============================================================
# R/setup_check.R
# What run_pipeline() needs on this machine: R packages, Poppler, Tesseract data,
# the ONNX runtime and the embedding model. It reports; it never installs.
# ============================================================

# R packages a run needs: the package's Imports. A prepare-only run needs only the
# intake packages. tesseract and png (Suggests) are optional: they add OCR.
pipeline_required_packages <- function(prepare_only = FALSE){
  if(prepare_only) return(c("yaml", "pdftools"))
  description <- read.dcf(system.file("DESCRIPTION", package = "CoRRpus"), fields = "Imports")
  imports <- trimws(strsplit(description[1, "Imports"], ",")[[1]])
  # Drop version constraints such as "sbert (>= 0.5.8)".
  sort(unique(trimws(sub("\\(.*$", "", imports))))
}

# TRUE for the statuses that do not stop a run: "ok" and the optional ones.
setup_passed <- function(status) status == "ok" | startsWith(status, "optional:")

# OCR needs both tesseract and png.
ocr_available <- function() all(vapply(c("tesseract", "png"), requireNamespace, logical(1L), quietly = TRUE))

# One row per package: version and whether it is installed and loads.
pipeline_package_audit <- function(packages,
                                   installed = utils::installed.packages,
                                   loadable = function(p) requireNamespace(p, quietly = TRUE)){
  after <- installed()
  missing <- setdiff(packages, after[, "Package"])
  if(length(missing)) message("Missing R packages: ", paste(missing, collapse = ", "))
  present <- packages %in% after[, "Package"]
  versions <- after[match(packages, after[, "Package"]), "Version"]
  works <- vapply(packages, function(p) p %in% after[, "Package"] && loadable(p), logical(1))
  data.frame(dependency = packages, kind = "R package", version = unname(versions),
    status = ifelse(!present, "missing", ifelse(works, "ok", "installed but cannot load")),
    newly_installed = FALSE, stringsAsFactors = FALSE)
}

#' Check that this machine can run the pipeline
#'
#' Looks for the R packages, Poppler PDF rendering, Tesseract English data (for
#' PDFs with no text layer), the ONNX runtime and the embedding model that
#' [run_pipeline()] uses, prints one row per item and returns the table. It
#' installs nothing: install what it lists as missing, and for the runtime and the
#' model follow the message in the `status` column (see the `sbert` package).
#'
#' @param input Optional folder of PDFs; when given, also check that it holds PDFs
#'   in a layout [run_pipeline()] accepts (flat, or one subfolder level).
#' @param prepare_only When `TRUE`, check only what intake (step 00) needs.
#' @return A data frame with the columns `dependency`, `kind`, `version` and
#'   `status` (`"ok"` when nothing is missing), invisibly.
#' @examples
#' \donttest{
#' check_pipeline_setup(prepare_only = TRUE)
#' }
#' @export
check_pipeline_setup <- function(input = NULL, prepare_only = FALSE){
  if(!is.null(input)) inspect_input(input)
  report <- pipeline_package_audit(pipeline_required_packages(prepare_only))
  add <- function(name, status, version = NA_character_){
    report[nrow(report) + 1L, ] <<- list(name, "external", version, status, FALSE)
  }
  probe <- function(name, f){
    tryCatch({ f(); add(name, "ok") }, error = function(e) add(name, conditionMessage(e)))
  }
  add("git (optional metadata)", if(nzchar(Sys.which("git"))) "ok" else "optional: missing")
  if("pdftools" %in% report$dependency[report$status == "ok"]) probe("Poppler PDF rendering", function(){
    if(!isTRUE(pdftools::poppler_config()$can_render)) stop("PDF rendering unavailable")
  })
  if(requireNamespace("tesseract", quietly = TRUE)) probe("Tesseract English OCR data", function(){
    if(!"eng" %in% tesseract::tesseract_info()$available) stop("English OCR data (eng) missing")
    tesseract::tesseract("eng")
  }) else add("Tesseract English OCR data",
              "optional: tesseract not installed (needed only for PDFs with no text layer)")
  if(!requireNamespace("png", quietly = TRUE)) add("png",
    "optional: png not installed (needed only for PDFs with no text layer)")
  if(!prepare_only){
    ready <- report$dependency[report$status == "ok"]
    if("onnxr" %in% ready) probe("ONNX Runtime", function(){
      if(!isTRUE(onnxr::onnx_is_installed())) stop("Run sbert::install_runtime(cuda = FALSE) in R")
    }) else add("ONNX Runtime", "not checked: onnxr unavailable")
    if(all(c("sbert", "yaml") %in% ready) &&
       "ok" %in% report$status[report$dependency == "ONNX Runtime"]){
      probe("Configured embedding model", function(){
        model <- pipeline_defaults()$shared$embedding_model
        if(is.null(model) || !nzchar(model)) stop("shared.embedding_model missing from configuration")
        # The pipeline uses this same loader; it requires locally installed model files.
        object <- sbert::load_model(model, threads = "auto")
        rm(object)
        invisible(gc())
      })
    } else add("Configured embedding model", "not checked: sbert or ONNX Runtime unavailable")
  }
  print(report, row.names = FALSE)
  invisible(report)
}
