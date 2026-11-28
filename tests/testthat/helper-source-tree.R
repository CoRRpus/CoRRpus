# Tests source the package's R files from a clone's project root (two folders up). An installed
# package has no R/ folder: there the functions come from the package itself, and tests that
# need a fresh copy of the code in their own environment (to replace a function) are skipped.
source_tree_root <- function(){
  root <- file.path("..", "..")
  if(dir.exists(file.path(root, "R")) && file.exists(file.path(root, "DESCRIPTION"))) root else NULL
}

source_r <- function(...){
  root <- source_tree_root()
  if(is.null(root)) return(invisible(FALSE))
  for(f in c(...)) source(file.path(root, "R", f))
  invisible(TRUE)
}

sys_source_r <- function(files, envir){
  root <- source_tree_root()
  testthat::skip_if(is.null(root), "needs the project source tree")
  for(f in files) sys.source(file.path(root, "R", f), envir = envir)
  invisible(envir)
}
