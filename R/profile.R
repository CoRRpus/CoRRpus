# Course profiles and the run's config writer.
#
# pipeline_defaults() (R/defaults.R) holds the shipped settings; with no profile
# they are the neutral configuration. A profile is a set of overrides on them: a
# YAML file or a named list with the same layout (block -> setting) that holds
# only the settings that differ (profiles/example_quote_patterns.yaml). A run's
# config/execution_config.yaml is written from the defaults by write_run_config(),
# with two overlays merged on top in order: the project's pipeline_config.yaml
# (your own settings, if the file exists) and then the profile (the `profile`
# argument of run_pipeline()). resolve_config() returns the merged settings without writing.
#
# Rules: an overlay setting replaces the default as a whole (a list is not
# appended to). The one nested block is step_07_quotes: quote:, where each
# setting inside it is replaced on its own. The top-level themes and files lists
# are replaced as a whole. A setting the defaults do not have is an error, so a typo
# cannot pass silently.

#' Merge a profile onto a settings list
#'
#' A profile holds only the settings that differ from `base`. A setting in the
#' profile replaces the default as a whole (a list is not appended to), except
#' inside `step_07_quotes: quote:`, where each setting is replaced on its own. The
#' top-level `themes` and `files` lists are replaced as a whole.
#'
#' @param base Settings list, normally from [pipeline_defaults()].
#' @param profile Named list in the layout of `base` (block, then setting).
#' @return `base` with the profile's settings applied. A block or setting that
#'   `base` does not have stops with an error, so a typo cannot pass silently.
#' @examples
#' profile <- list(step_01_scout = list(scout_num_themes_max = 6L))
#' merged <- merge_profile(pipeline_defaults(), profile)
#' merged$step_01_scout$scout_num_themes_max
#' @export
merge_profile <- function(base, profile){
  for(block in names(profile)){
    if(!block %in% names(base)){
      stop("Profile block '", block, "' is not a block of pipeline_defaults().", call. = FALSE)
    }
    # The themes and files lists are replaced as a whole; their entries are the researcher's, not settings.
    if(identical(block, "themes")){
      base["themes"] <- list(if(length(profile$themes)) profile$themes else structure(list(), names = character()))
      next
    }
    if(identical(block, "files")){
      base["files"] <- list(if(length(profile$files)) profile$files else list())
      next
    }
    for(setting in names(profile[[block]])){
      if(!setting %in% names(base[[block]])){
        stop("Profile setting '", block, ": ", setting,
             "' does not exist in pipeline_defaults().", call. = FALSE)
      }
      if(identical(block, "step_07_quotes") && identical(setting, "quote")){
        for(q in names(profile[[block]]$quote)){
          if(!q %in% names(base[[block]]$quote)){
            stop("Profile setting 'step_07_quotes: quote: ", q,
                 "' does not exist in pipeline_defaults().", call. = FALSE)
          }
          base[[block]]$quote[q] <- list(profile[[block]]$quote[[q]])
        }
      } else {
        base[[block]][setting] <- list(profile[[block]][[setting]])
      }
    }
  }
  base
}

# Stops unless the profile file exists. Needs no packages, so drivers can call it
# before anything is installed.
check_profile_path <- function(path){
  if(!nzchar(resolve_profile(path))) stop("Profile not found: ", path, call. = FALSE)
  invisible(path)
}

# The file a profile names: a file that exists as given, a shipped file ("profiles/x.yaml"), or
# a shipped profile by name ("x" or "x.yaml"). "" when there is none.
resolve_profile <- function(x){
  if(!is.character(x) || length(x) != 1L || is.na(x)) return("")
  if(file.exists(x)) return(x)
  for(rel in unique(c(x, file.path("profiles", x), file.path("profiles", paste0(x, ".yaml"))))){
    p <- pkg_file(rel)
    if(nzchar(p) && file.exists(p) && !dir.exists(p)) return(p)
  }
  ""
}

#' Read a profile
#'
#' @param x `NULL` or an empty character vector (the neutral profile, no
#'   overrides), the path of a YAML file, the name of a shipped profile (for
#'   example `"example_quote_patterns"`), or a named list (returned as it is).
#' @return A named list of overrides; `list()` for the neutral profile.
#' @examples
#' read_profile()
#' read_profile(list(step_01_scout = list(scout_num_themes_max = 6L)))
#' shipped <- system.file("profiles", "example_quote_patterns.yaml", package = "CoRRpus")
#' names(read_profile(shipped))
#' @export
read_profile <- function(x = NULL){
  if(is.null(x) || (is.character(x) && length(x) == 0L)) return(list())
  if(is.list(x)) return(x)
  if(!(is.character(x) && length(x) == 1L)){
    stop("A profile is a YAML file path or a named list.", call. = FALSE)
  }
  check_profile_path(x)
  profile <- yaml::read_yaml(resolve_profile(x))
  if(is.null(profile)) list() else profile
}

# The project's own settings file, when it exists, as an overlay.
user_config_overlay <- function(){
  if(file.exists("pipeline_config.yaml")) "pipeline_config.yaml" else character()
}

#' The settings of a run
#'
#' Starts from `base` and merges `user_config` and then `profile` on top, with
#' [merge_profile()]. Nothing is written.
#'
#' @param profile Profile path or list, or `NULL` for none.
#' @param user_config Path or list of the project's own settings. The default is
#'   `pipeline_config.yaml` in the working directory, when it exists.
#' @param base Settings list to start from; default [pipeline_defaults()].
#' @return The merged settings list.
#' @examples
#' cfg <- resolve_config(profile = list(step_01_scout = list(scout_num_themes_max = 6L)),
#'                       user_config = NULL)
#' cfg$step_01_scout$scout_num_themes_max
#' @export
resolve_config <- function(profile = NULL, user_config = user_config_overlay(),
                           base = pipeline_defaults()){
  merged <- merge_profile(base, read_profile(user_config))
  merged <- merge_profile(merged, read_profile(profile))
  merged
}

#' Write a run's config file
#'
#' Writes the settings from [resolve_config()] as YAML. Comments are not kept in
#' the written copy.
#'
#' @param out_path File to write, normally `<run folder>/config/execution_config.yaml`.
#' @inheritParams resolve_config
#' @return `out_path`, invisibly.
#' @examples
#' out <- tempfile(fileext = ".yaml")
#' write_run_config(out, profile = list(step_01_scout = list(scout_num_themes_max = 6L)),
#'                  user_config = NULL)
#' readLines(out, n = 2)
#' unlink(out)
#' @export
write_run_config <- function(out_path, profile = NULL, user_config = user_config_overlay(),
                             base = pipeline_defaults()){
  merged <- resolve_config(profile, user_config, base)
  applied <- vapply(list(user_config, profile), function(x){
    if(is.character(x) && length(x) == 1L) basename(x) else if(is.list(x)) "(list)" else NA_character_
  }, character(1))
  applied <- applied[!is.na(applied)]
  header <- paste0("# Written by run_pipeline() from pipeline_defaults()",
                   if(length(applied)) paste0(" with ", paste(applied, collapse = ", "), " applied"),
                   ".")
  writeLines(c(header,
               yaml::as.yaml(merged, indent.mapping.sequence = TRUE,
                             handlers = list(logical = yaml::verbatim_logical))),
             out_path)
  invisible(out_path)
}

# Adds to `cfg` the settings that `profile` names and `cfg` lacks, with their shipped
# values, so merge_profile() can replace them. For the config of an older run
# made before those settings existed.
backfill_config <- function(cfg, profile, shipped = pipeline_defaults()){
  profile <- read_profile(profile)
  for(b in setdiff(names(profile), c("themes", "files"))) for(s in names(profile[[b]])){
    if(identical(b, "step_07_quotes") && identical(s, "quote")){
      for(q in names(profile[[b]]$quote)){
        if(!q %in% names(cfg[[b]]$quote)) cfg[[b]]$quote[q] <- list(shipped[[b]]$quote[[q]])
      }
    } else if(!s %in% names(cfg[[b]])){
      cfg[[b]][s] <- list(shipped[[b]][[s]])
    }
  }
  cfg
}
