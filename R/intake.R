## To change PDF file names to author and year.
# CoRRpus R/intake.R (formerly Pipeline_00.R) | 4.1.0 | 04 November 2026
# Local R packages only. No AI, web service, API key, Python, or shell commands.
#
# Needs the pdftools package; OCR of front pages that have no text layer needs
# tesseract and png (both in Suggests). Linux may additionally require Poppler
# and Tesseract development libraries.
# Run through run_intake() (exported) or, for a whole pipeline run, run_pipeline().
# Default: copy the PDFs under their new names to a new folder, with an audit CSV.
# Optional scan without changes: run_intake("~/path/to/rawdata", dry_run=TRUE)
# Rename in place instead: run_intake("~/path/to/rawdata", operation="rename")
# Local source citations: run_intake("~/path/to/rawdata", dry_run=TRUE,
#   bibliography=c("references.ris", "books.bib"), date_policy="print_preferred")
# Bibliography formats: RIS, BibTeX, or bibliographic CSV. No network requests.
# Matching requires a printed identifier AND corroborating title, plus agreement
# of explicit editions. Conflicts are flagged; filenames are not matching keys.
# Chapter authors remain separate from parent-book authors/editors. Parent dates
# are inherited only through a confirmed book identity or a validated parent link.
# Date policy: preferred medium, then untyped publication date, then other medium.
# Acceptance/received/access/download/browser-print dates never supply the year.
# Generic RIS/BibTeX date fields stay untyped; they are not relabelled print dates.
# Save source records during acquisition with pipeline_00_save_sources(data, file).
# Authors/editors in CSV use "Family, Given | Family, Given" in printed order;
# corporate names can be braced, e.g. "{Research Council}". Dates use ISO precision.
# pipeline_00_read_bibliography(files) validates catalogs independently.
# No approval CSV, manual metadata entry, network call, or interactive prompt.
#
# NAMING:
#   Smith_2007.pdf             one listed author
#   Smith_et_al_2007.pdf       two or more listed authors
#   Smith_nd.pdf              no publication year identified in front matter
#   missingauthor_2007.pdf     no author identified in front matter
#   missingauthor_nd.pdf      neither identified
#   Smith_2007a.pdf, ...b.pdf  distinct items in same author/year group
# Multiple-author groups retain et_al: Smith_et_al_2007a.pdf.
# For undated collisions use Smith_nda.pdf, Smith_ndb.pdf.
#
# SCAN SCOPE:
# Only opening pages, one page at a time (default hard limit 3). Native extraction
# ALWAYS receives a one-page temporary PDF, never the whole document. Main
# front matter ends at abstract/introduction/body prose. Opening-page running
# headers, publication footers and explicit bibliographic notices are included.
# After the body begins, subsequent pages contribute ONLY header/footer strips.
# OCR renders one page and reads selected front-matter/header/footer crops.
# On an image-only opening page, an initial page OCR locates the front matter;
# bibliographic interpretation still discards the body. No whole-document OCR.
# Page count and checksums are structural/byte operations, not a full-text scan.
# Stops once author/date and an identifier are found, or the body has begun.
# Cover-only pages can lead to an opening imprint page within the same page cap.
# No reference-list scan.
#
# DATE / ORDER POLICY:
# Prefer journal issue/edition and citation dates over online-first/copyright.
# File names serve only as a flagged last-resort year (see .p00_filename_hints).
# Never use filesystem dates, PDF creation dates, received/accepted
# dates, browser print timestamps, or dates inside ordinary body text.
# Use actual publication months and days to order same-author/same-year items.
# Month ranges and quarters are intervals, NOT invented exact dates. Overlapping
# intervals, missing months, or exact ties cannot establish strict chronology:
# preserve known ordering where possible and use title/checksum as a stable tie
# break; record the limitation in chronology_note. Season names are not assumed
# to imply a month or hemisphere. Never attach an online month to a print year.
# Group duplicates across ALL lesson subfolders. Identical-byte copies are one
# item for suffix allocation; copies in one folder get _copy2, _copy3 as needed.
# New items can require suffix changes; verified staging prevents rename cycles.
#
# LIMITS: heuristics cannot guarantee 100% bibliographic accuracy on arbitrary
# layouts. nd/missingauthor mean NOT IDENTIFIED IN SCANNED FRONT MATTER, not proof
# of absence. Read/render/OCR failures retain the original filename and are logged
# as errors, never disguised as missing metadata. Uncertain authorship is logged.
# Editor-led works use the first listed editor as a naming attribution, flagged
# contributor_role=editor. This is not a claim that the editor wrote the work.
# Copyright-only dates remain explicitly flagged proxies requiring audit.
# Transcripts use the opening host label, or a named talk speaker in its browser
# title. Sparse report covers can supply a printed signatory. These roles remain
# explicit in the audit; affiliations and PDF Creator/Author tags are not bylines.
# A dated canonical browser source URL is a flagged year/month proxy. Browser
# print timestamps remain excluded. The needs_review column marks these cases.
# No human answers are loaded, embedded, replayed, or used to choose filenames.
#
# OUTPUTS (sibling folder rawdata_intake_v2): audit CSV, reusable extraction cache,
# verified original backups, transaction journal and Pipeline_00_intake.csv source
# manifest. Only bounded front-matter metadata is cached; no full-document text.
# Re-runs reuse metadata by checksum. Use refresh=TRUE to repeat extraction.
# R package documentation:
# https://docs.ropensci.org/pdftools/reference/pdftools.html
# https://docs.ropensci.org/tesseract/reference/ocr.html

# FIXED CONVENTIONS. Cutoffs and weights of the front-matter heuristics. They are
# not settings: a change alters which author and date are found.
P00_OCR_DPI <- 300L                    # render resolution for OCR of a front page
P00_OCR_MIN_WORD_CONF <- 45            # OCR words below this confidence are dropped
P00_OCR_MIN_CROP_PX <- 3               # an OCR crop smaller than this is skipped
P00_GRAPHIC_MIN_LINES <- 35L           # complex-graphic flag: more lines than this,
P00_GRAPHIC_MAX_MEDIAN_CHARS <- 30     #   median line shorter than this,
P00_GRAPHIC_MAX_WIDTH_SHARE <- 0.4     #   and median width under this share of the page
P00_BAD_TEXT_MIN_CHARS <- 80L          # native text is bad (forces OCR) below this length,
P00_BAD_TEXT_MIN_ALPHA_SHARE <- 0.45   #   below this alphabetic share,
P00_BAD_TEXT_MAX_CONTROL_SHARE <- 0.02 #   or above this share of control characters
P00_AUTHOR_MIN_CONFIDENCE <- 75        # OCR author lines below this confidence are ignored
P00_AUTHOR_RERUN_CONFIDENCE <- 50      # the same floor for the native-OCR agreement rerun
P00_AUTHOR_SCORE_EXPLICIT <- 4L        # explicit byline ("By ...", "edited by ...")
P00_AUTHOR_SCORE_RANKED <- 3L          # name with a rank or title; also the explicit_byline floor
P00_AUTHOR_SCORE_LAYOUT <- 2L          # name found by layout alone
P00_DATE_SCORE <- c(issue_or_edition = 10L, publication = 10L, citation = 9L,
                    byline_date = 8L, front_matter_date = 8L, issue_season = 8L,
                    publisher_imprint = 8L, front_matter_numeric_date = 8L,
                    online_publication = 7L, first_edition = 6L, copyright_proxy = 4L,
                    source_url_date_proxy = 3L)  # the highest score wins; ties are flagged
P00_MIN_YEAR <- 1500L                  # earliest accepted year
# Latest accepted year: next calendar year.
.p00_max_year <- function() as.integer(format(Sys.Date(),"%Y"))+1L

.p00_clean <- function(s) trimws(gsub("[[:space:]]+", " ", s))
.p00_ascii <- function(s) iconv(s, from="UTF-8", to="ASCII//TRANSLIT", sub="")
.p00_slug <- function(s) {
  s <- gsub("['\u2019]", "", .p00_ascii(s))
  s <- gsub("[^A-Za-z0-9-]+", "_", s)
  substr(gsub("^[_-]+|[_-]+$", "", s), 1L, 100L)
}
.p00_case <- function(s) {
  if (s == toupper(s)) {
    s <- tools::toTitleCase(tolower(s))
    s <- gsub("\\bMc([a-z])", "Mc\\U\\1", s, perl=TRUE)
  }
  s
}
.p00_suffix <- function(i) {
  s <- ""
  while (i > 0L) { i <- i-1L; s <- paste0(letters[i %% 26L+1L],s); i <- i %/% 26L }
  s
}
.p00_csv <- function(x, path) {
  tmp <- tempfile("p00-", tmpdir=dirname(path)); on.exit(unlink(tmp))
  write.csv(x,tmp,row.names=FALSE,na="",fileEncoding="UTF-8")
  if (!file.copy(tmp,path,overwrite=TRUE)) stop("Cannot write audit: ",path)
}
.p00_rank <- paste0("^(?:(?:dr|professor|prof|mr|mrs|ms|colonel|col|major|maj|general|gen|",
                       "captain|capt|captain|capt|capt|admiral|adm|brigadier|brig|lieutenant|lt|",
                       "commander|cdr|wing|group|retired)\\.?[[:space:]]+)+")
.p00_person <- function(s) {
  s <- .p00_clean(s)
  if(grepl("^(U[.]?S[.]?|United States) (Air Force|Army|Navy|Marine Corps|Space Force|Coast Guard)$",s,ignore.case=TRUE)) return(NULL)
  s <- gsub("([[:upper:]])\\.([[:upper:]][[:alpha:]]{2,})","\\1. \\2",s,perl=TRUE)
  s <- gsub("[0-9*\u2020\u2021]+$", "", s)
  s <- sub(.p00_rank,"",s,ignore.case=TRUE,perl=TRUE)
  s <- gsub("\\s*\\((?:ed|eds|editor|editors)\\.?\\)\\s*", "", s,ignore.case=TRUE,perl=TRUE)
  s <- sub("[, ]+(Jr\\.?|Sr\\.?|II|III|IV|Dr\\.?)$", "",s,ignore.case=TRUE)
  s <- .p00_clean(s)
  if (!nzchar(s) || nchar(s)>75L) return(NULL)
  tok <- strsplit(s," ",fixed=TRUE)[[1L]]
  if (length(tok)<2L || length(tok)>6L) return(NULL)
  initial <- grepl("^[[:upper:]]$",tok) & seq_along(tok)<length(tok)
  tok[initial] <- paste0(tok[initial],".")
  bad <- c("the","by","of","for","in","to","from","on","a","an","and","with","this",
    "strategic","strategy","leadership","leader","leaders","military","national","international",
    "university","college","school","press","army","navy","force","forces","air","usaf","usn",
    "united","states","department","defense","defence","security","journal","review","research",
    "management","organization","organizations","organizational","culture","cultural","thinking",
    "decision","making","decisions","environment","vision","mission","command","government",
    "publication","edition","chapter","part","foreword","contents","ethics","ethical","power",
    "spring","summer","fall","autumn","winter","quarter","january","february","march","april",
    "may","june","july","august","september","october","november","december","copyright",
    "integrity","politics","professional","development","innovation","communication","communications",
    "policy","policies","advice","dissent","information","science","study","studies","abstract",
    "introduction","thinking","change","available","online","published","peril","promise",
    "lecture","lectures","book","volume","canto","act","scene","section","appendix","preface")
  bad <- c(bad,"managing","chaos","feature","views","view","digital-only","forum","commentary","reply",
           "we","you","your","how","will","our","their","measure","life","ir","much","new",
           "training","deployable","paper","report","briefing","handbook","manual")
  if (any(tolower(tok[!grepl("^[[:upper:]]\\.$",tok)]) %in% bad)) return(NULL)
  particles <- c("de","del","la","van","von","der","den","da","dos","di","du","le")
  valid <- vapply(tok,function(t) {
    t <- .p00_ascii(t)
    if(grepl("[a-z][A-Z]",t) && !grepl("^(Mc|Mac|De|La|Le|Van|Von|Di|Du)[A-Z]",t)) return(FALSE)
    tolower(t) %in% particles || grepl("^(?:[[:upper:]][[:alpha:]'\u2019-]*\\.?|[[:upper:]](?:\\.[[:upper:]])+\\.?)$",t,perl=TRUE)
  },logical(1L))
  if (!all(valid) || nchar(gsub("[^[:alpha:]]","",tail(tok,1L)))<2L) return(NULL)
  start <- length(tok)
  while(start>1L && tolower(tok[start-1L]) %in% particles) start <- start-1L
  list(full=s, family=.p00_case(paste(tok[start:length(tok)],collapse=" ")))
}
.p00_people <- function(s) {
  explicit_byline <- grepl("^(by|authors?|written by)[ :]+",s,ignore.case=TRUE)
  s <- sub("^(by|authors?|written by|edited by)[ :]+","",s,ignore.case=TRUE)
  s <- sub("[\u00b7|].*$","",s)
  s <- gsub("[, ]+(Jr\\.?|Sr\\.?|II|III|IV)(?=,|$|[[:space:]]+(?:with|and))", "",s,ignore.case=TRUE,perl=TRUE)
  # Degrees are not coauthors, and affiliations after commas are not people.
  s <- gsub("[,]?[[:space:]]+(Ph\\.?D\\.?|M\\.?D\\.?|MPHM|MPA|MA|MBA|J\\.?D\\.?)(?=,|$|[[:space:]])", "",s,ignore.case=TRUE,perl=TRUE)
  s <- gsub("[[:space:]]+(and|with)[[:space:]]+|[[:space:]]*&[[:space:]]*", ";",s,ignore.case=TRUE,perl=TRUE)
  parts <- trimws(strsplit(s,"[,;]",perl=TRUE)[[1L]])
  people <- list(); i <- 1L
  while (i<=length(parts)) {
    # Support surname, initials citation style as well as natural name order.
    if (i<length(parts) && grepl("^[[:upper:]][[:alpha:]'\u2019-]+$",parts[i]) &&
        grepl("^(?:[[:upper:]]\\.[[:space:]]*)+$",parts[i+1L],perl=TRUE)) {
      person <- .p00_person(paste(parts[i+1L],parts[i])); i <- i+1L
    } else person <- .p00_person(parts[i])
    # Never silently promote a later coauthor when the first byline name failed.
    if(is.null(person) && i==1L && explicit_byline) return(list())
    if (!is.null(person)) people[[length(people)+1L]] <- person
    i <- i+1L
  }
  people
}
.p00_lines <- function(words) {
  empty <- data.frame(text=character(),x=numeric(),y=numeric(),right=numeric(),bottom=numeric(),size=numeric(),confidence=numeric(),complex_graphic=logical())
  if (!nrow(words)) return(empty)
  words <- words[is.finite(words$x)&is.finite(words$y)&nzchar(trimws(words$text)),,drop=FALSE]
  if (!nrow(words)) return(empty)
  words <- words[order(words$y,words$x),,drop=FALSE]
  if (!"font_size" %in% names(words)) words$font_size <- words$height
  if (!"confidence" %in% names(words)) words$confidence <- 100
  # Baselines, rather than tops, keep initials and superscripts near the same line.
  baseline <- words$y+words$height
  groups <- integer(nrow(words)); centers <- numeric()
  for(i in seq_len(nrow(words))) {
    near <- which(abs(centers-baseline[i])<=3)
    g <- if(length(near)) near[which.min(abs(centers[near]-baseline[i]))] else length(centers)+1L
    if(g>length(centers)) centers[g] <- baseline[i]
    groups[i] <- g
  }
  rows <- list()
  for(g in unique(groups)) {
    w <- words[groups==g,,drop=FALSE];w <- w[order(w$x),,drop=FALSE]
    word_gap <- tail(w$x,-1L)-(head(w$x,-1L)+head(w$width,-1L))
    gaps <- c(FALSE,word_gap>25 |
      ("space" %in% names(w) & word_gap>2.5 & abs(head(w$font_size,-1L)-tail(w$font_size,-1L))>3))
    segment <- cumsum(gaps)
    for(k in unique(segment)) {
      z <- w[segment==k,,drop=FALSE]
      substantive_words <- nchar(gsub("[^[:alpha:]]","",z$text))>=2 & !tolower(z$text)%in%c("by","and","with")
      line_confidence <- if(any(substantive_words)) min(z$confidence[substantive_words]) else min(z$confidence)
      separators <- rep(" ",nrow(z))
      if("space" %in% names(z) && nrow(z)>1L)
        separators[-nrow(z)] <- ifelse(!head(z$space,-1L) &
          tail(z$x,-1L)-(head(z$x,-1L)+head(z$width,-1L))<2.5,""," ")
      rows[[length(rows)+1L]] <- data.frame(text=.p00_clean(paste0(z$text,separators,collapse="")),
        x=min(z$x),y=min(z$y),right=max(z$x+z$width),bottom=max(z$y+z$height),size=median(z$font_size),confidence=line_confidence,complex_graphic=FALSE)
    }
  }
  ans <- do.call(rbind,rows);ans <- ans[order(ans$y,ans$x),,drop=FALSE]
  ans <- ans[!duplicated(paste(round(ans$x),round(ans$y),ans$text)),,drop=FALSE]
  i <- 1L
  while(i<nrow(ans)) {
    j <- i+1L;gap <- ans$x[j]-ans$right[i]
    if(abs(ans$y[j]-ans$y[i])<2.5 && gap>=-3 && gap<25 && abs(ans$size[j]-ans$size[i])<4) {
      ans$text[i] <- paste(ans$text[i],ans$text[j]);ans$right[i] <- max(ans$right[i],ans$right[j])
      ans$bottom[i] <- max(ans$bottom[i],ans$bottom[j]);ans$confidence[i] <- min(ans$confidence[i],ans$confidence[j])
      ans <- ans[-j,,drop=FALSE]
    } else i <- i+1L
  }
  ans
}
# Document interpretation uses printed evidence only. There is no answer registry,
# source-path rule, corpus-specific name, publication-year lookup, or network call.
.p00_person_cluster <- function(lines, i) {
  # Decorative logos must not disqualify a well-aligned cover author block.
  nearby <- which(abs(lines$y-lines$y[i])<=65 & abs(lines$size-lines$size[i])<=1.5)
  # All-caps slogans in infographics also resemble two-token personal names.
  # Require at least two names with mixed case or personal initials before
  # relaxing the graphic-page exclusion. Explicit bylines are handled separately.
  sum(vapply(lines$text[nearby],function(s)
    (grepl("[[:lower:]]",s) || grepl("\\b[[:upper:]]\\.",s)) &&
      !is.null(.p00_person(s)),logical(1L)))>=2L
}
.p00_org <- function(lines) {
  if(!nrow(lines)) return(NULL)
  for(i in seq_len(nrow(lines))) {
    if("confidence" %in% names(lines) && lines$confidence[i]<75) next
    s <- trimws(lines$text[i])
    # Naming policy for a source-course credit: retain the final unit in a
    # slash-separated credit. Keep the complete credit as evidence for review.
    m <- regmatches(s,regexec("^\\(?From ([A-Z]{2,8}(?:/[A-Z]{2,8})*)[ :]+",s,perl=TRUE))[[1L]]
    if(length(m)) return(list(author=tail(strsplit(m[2L],"/",fixed=TRUE)[[1L]],1L),
      count=1L,role="source_organization",confidence="printed_source_credit",evidence=s))
    # Explicit institutional bylines, not an author's affiliation or PDF creator.
    m <- regmatches(s,regexec("^(?:Prepared|Issued|Produced|Published|Written) by[: ]+(.+)$",s,ignore.case=TRUE,perl=TRUE))[[1L]]
    if(length(m) && grepl("division|department|university|institute|college|agency|commission|committee|association|council",m[2L],ignore.case=TRUE)) {
      label <- sub(".*\\(([A-Z][A-Z0-9-]{1,10})\\).*$","\\1",m[2L])
      if(identical(label,m[2L])) label <- .p00_slug(label)
      return(list(author=label,count=1L,role="issuing_organization",
                  confidence="explicit_institutional_credit",evidence=s))
    }
    # Standalone national service imprints are corporate attributions. The label
    # is derived from the printed words (U.S. Air Force -> USAF), not a title map.
    if(grepl("^(U[.]?S[.]?|United States) (Air Force|Army|Navy|Marine Corps|Space Force|Coast Guard)$",s,ignore.case=TRUE)) {
      branch <- sub("^(U[.]?S[.]?|United States) +","",s,ignore.case=TRUE)
      label <- paste0("US",paste0(substr(strsplit(toupper(branch)," ",fixed=TRUE)[[1L]],1L,1L),collapse=""))
      return(list(author=label,count=1L,role="issuing_organization",
                  confidence="printed_service_imprint",evidence=s))
    }
  }
  NULL
}
.p00_special_attribution <- function(lines) {
  if(!nrow(lines) || !"zone" %in% names(lines)) return(NULL)
  for(zone in c("opening_host","speaker_title","cover_signatory")) {
    ids <- which(lines$zone==zone)
    for(i in ids) {
      if("confidence" %in% names(lines) && lines$confidence[i]<75) next
      p <- .p00_person(lines$text[i])
      if(!is.null(p)) return(list(author=p$family,count=1L,evidence=lines$text[i],
        role=switch(zone,opening_host="host",speaker_title="speaker",cover_signatory="signatory"),
        confidence=paste0("printed_",zone)))
    }
  }
  NULL
}
.p00_extra_regions <- function(lines,height,width,cutoff,browser,header_only) {
  extra <- lines[FALSE,,drop=FALSE]
  if(!nrow(lines)) return(extra)
  # The first speaker label is metadata. Retain only the name, not the dialogue.
  # Limit to the very first dialogue boundary on the opening page.
  if(!header_only) {
    ids <- which(lines$y<=cutoff+.5 & lines$y<height*.4 &
      grepl("^[[:upper:] .'-]{5,}:.*(Welcome|welcome|Hello|hello|I.m |I am |This is |here today)",lines$text))
    if(length(ids)) {
      i <- ids[1L];label <- trimws(sub(":.*$","",lines$text[i]))
      if(!is.null(.p00_person(label))) {
        z <- lines[i,,drop=FALSE];z$text <- label;z$zone <- "opening_host";extra <- rbind(extra,z)
      }
    }
  }
  # Browser title metadata can identify a talk speaker even without a byline.
  # Require a talk/lecture/speech context; never treat any colon title as a name.
  if(browser) {
    title_ids <- which(lines$y<height*.05 & nchar(lines$text)>8 &
      !grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}|^https?://",lines$text))
    for(i in title_ids) {
      z <- lines[i,,drop=FALSE];z$zone <- "document_title";extra <- rbind(extra,z)
    }
    ids <- which(lines$y<height*.05 & grepl(":.*\\b(Talk|Lecture|Speech|Transcript)\\b",lines$text))
    for(i in ids) {
      label <- trimws(sub(":.*$","",lines$text[i]))
      if(!is.null(.p00_person(label))) {
        z <- lines[i,,drop=FALSE];z$text <- label;z$zone <- "speaker_title";extra <- rbind(extra,z)
      }
    }
  }
  # Sparse report covers sometimes place the signatory below an epigraph.
  # This does not search the body or the end of a letter for a signature.
  sparse_cover <- !header_only && sum(nchar(lines$text))<1700 &&
    any(grepl("^(white paper|report|memorandum|directive|policy|manual)$",lines$text,ignore.case=TRUE))
  if(sparse_cover) {
    for(i in which(lines$y>height*.55 & lines$y<height*.94)) {
      if(is.null(.p00_person(lines$text[i])) || i==nrow(lines)) next
      nextline <- lines$text[i+1L]
      if(grepl("^(General|Admiral|Colonel|Director|Chairman|Chairperson|President|Chief|Secretary)[ ,]",paste0(nextline," "),ignore.case=TRUE) &&
         lines$y[i+1L]-lines$y[i]<30) {
        z <- lines[i,,drop=FALSE];z$zone <- "cover_signatory";extra <- rbind(extra,z)
      }
    }
  }
  extra
}

.p00_regions <- function(lines, height, width, header_only=FALSE) {
  lines$zone <- rep("front",nrow(lines))
  if (!nrow(lines)) return(list(lines=lines,body=FALSE,cut=height))
  # Browser timestamp/title bars are not the work's bibliographic front matter.
  browser <- any(grepl("\\b[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4},.*[AP]M",lines$text[lines$y<height*.05]))
  top <- if(browser) height*.035 else 0
  if(header_only) {
    keep <- (lines$y>=top & lines$y<height*.12) | (lines$y>height*.80 & grepl("[12][0-9]{3}|doi|issn|isbn|https?://",lines$text,ignore.case=TRUE))
    lines$zone <- ifelse(lines$y>height*.80,"footer","header")
    return(list(lines=lines[keep,,drop=FALSE],body=TRUE,cut=height*.12))
  }
  eligible <- which(lines$y>=top & lines$y<height*.89)
  cutoff <- height; body <- FALSE
  meaningful <- which(nchar(lines$text)>8L & lines$y<height*.8)
  main_x <- if(length(meaningful)) lines$x[meaningful[which.max(lines$size[meaningful])]] else 0
  if(length(eligible)) {
    for(i in eligible) {
      s <- lines$text[i]; n <- length(strsplit(s," ",fixed=TRUE)[[1L]])
      meta <- grepl("^(by |written by |edited by |copyright|\u00a9|to cite|published|permission|recommended citation|issn|isbn|https?://|first edition|second edition|third edition)",s,ignore.case=TRUE) ||
        grepl("^This (paper|document) is (distributed|published)|^The views expressed|^All rights reserved",s,ignore.case=TRUE)
      boundary <- grepl("^(abstract|introduction|executive summary|scope|table of contents|contents|references|notes|bibliography|acknowledg|contacts?)[ :.]",paste0(s," "),ignore.case=TRUE) ||
        grepl("^This (commentary|reply|response) is",s,ignore.case=TRUE)
      # A prose or dialogue line starts the body. Long author/affiliation lines
      # with mostly capitalized tokens and explicit bylines are exempt.
      tokens <- strsplit(s," ",fixed=TRUE)[[1L]]
      lower <- mean(grepl("^[[:lower:]]",tokens))
      next_prose <- FALSE
      if(i<nrow(lines)) {
        nt <- strsplit(lines$text[i+1L]," ",fixed=TRUE)[[1L]]
        next_prose <- length(nt)>=5L && mean(grepl("^[[:lower:]]",nt))>.48 &&
          lines$y[i+1L]-lines$y[i]<30 && !grepl("^by ",lines$text[i+1L],ignore.case=TRUE)
      }
      prose <- n>=10L && lower>.48 && (next_prose || n>=18L) && !meta && !grepl(.p00_rank,s,ignore.case=TRUE,perl=TRUE)
      dialogue <- grepl("^[[:upper:] .'-]{5,}:.*[[:lower:]]",s)
      if((boundary || prose || dialogue) && lines$x[i]<main_x+width*.18) {cutoff <- lines$y[i];body <- TRUE;break}
    }
  }
  # Include only publication-like footer lines, not the last paragraph of a page.
  footer <- lines$y>height*.80 & grepl("(?:[12][0-9]{3}.*\\b(?:journal|review|quarter(?:ly)?|issue)\\b|(?:\\b(?:journal|review|quarter(?:ly)?|issue|copyright|published)\\b|\u00a9).*?[12][0-9]{3})|\\bdoi\\b|issn|isbn|https?://|EBSCO",lines$text,ignore.case=TRUE,perl=TRUE)
  footer <- footer | (lines$y>height*.80 & nchar(lines$text)<75L &
    grepl("^(?:[0-9]{1,2} +)?(?:jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec|spring|summer|fall|autumn|winter).*[12][0-9]{3}",lines$text,ignore.case=TRUE,perl=TRUE))
  catalog <- which(lines$y>height*.80 & grepl("EBSCO",lines$text,ignore.case=TRUE))
  for(j in catalog) footer <- footer | (lines$y>=lines$y[j] & lines$y<=lines$y[j]+28 & lines$size<=lines$size[j]+1)
  keep <- (lines$y>=top & lines$y<cutoff) | footer
  # A magazine title/byline can be an island between columns of body text.
  # Retain only a short explicit byline block beneath a larger nearby title.
  islands <- .p00_byline_islands(lines,width,height)
  if(length(islands)) keep[islands] <- TRUE
  lines$zone[footer] <- "footer"
  if(browser) lines$zone[footer & grepl("^https?://",lines$text)] <- "source_url"
  extra <- .p00_extra_regions(lines,height,width,cutoff,browser,header_only)
  ocr_cut <- if(length(islands)) max(c(cutoff,lines$bottom[islands]+8)) else cutoff
  list(lines=rbind(lines[keep,,drop=FALSE],extra),body=body,cut=ocr_cut)
}
.p00_byline_islands <- function(lines,width,height) {
  out <- integer()
  anchors <- which(grepl("^(by|written by)[ :]+",lines$text,ignore.case=TRUE) & lines$y<height*.75)
  for(i in anchors) {
    title <- which(lines$y<lines$y[i] & lines$y>lines$y[i]-160 &
      abs(lines$x-lines$x[i])<width*.12 & lines$size>lines$size[i]*1.12 & nchar(lines$text)>6)
    if(!length(title)) next
    block <- which(lines$y>=lines$y[i] & lines$y<=lines$y[i]+65 &
      abs(lines$x-lines$x[i])<18 & abs(lines$size-lines$size[i])<2)
    block <- block[lengths(strsplit(lines$text[block]," ",fixed=TRUE))<=9]
    out <- c(out,head(block,4L))
  }
  unique(out)
}
.p00_authors <- function(lines,min_confidence=P00_AUTHOR_MIN_CONFIDENCE) {
  if(!nrow(lines)) return(list(author="",count=0L,evidence="",role="",confidence="not_identified"))
  special <- .p00_special_attribution(lines)
  explicit_credit <- any(grepl("^(by|authors?|written by|edited by)[ :]+",lines$text,ignore.case=TRUE))
  if(!is.null(special) && !explicit_credit) return(special)
  # Rejoin wrapped author lists, e.g. "Austin Long, Linda" / "Robinson".
  drop <- integer()
  for(i in seq_len(nrow(lines))) {
    if(i %in% drop) next
    if(i<nrow(lines) && length(strsplit(lines$text[i]," ",fixed=TRUE)[[1L]])==1L &&
       length(strsplit(lines$text[i+1L]," ",fixed=TRUE)[[1L]])==1L &&
       abs(lines$x[i+1L]-lines$x[i])<12 && abs(lines$size[i+1L]-lines$size[i])<2 &&
       lines$y[i+1L]>lines$y[i] && lines$y[i+1L]-lines$y[i]<35 &&
       !is.null(.p00_person(paste(lines$text[i],lines$text[i+1L])))) {
      lines$text[i] <- paste(lines$text[i],lines$text[i+1L]);drop <- c(drop,i+1L)
    }
    j <- i
    repeat {
      pieces <- strsplit(lines$text[i],",",fixed=TRUE)[[1L]]
      tailname <- sub("^[[:space:]]*(and|with)[[:space:]]+","",tail(pieces,1L),ignore.case=TRUE)
      unfinished <- grepl(",$",lines$text[i]) || (length(pieces)>1L &&
         grepl("^(?:and )?[[:upper:]][[:alpha:]]*(?: [[:upper:]]\\.)?$",trimws(tailname),perl=TRUE) &&
         !toupper(trimws(tailname)) %in% c("USA","USAF","USN","USMC","ARNG","PHD","PH.D.","MD","MPHM","MPA","MA","MBA"))
      if(!unfinished || j>=nrow(lines) || j-i>=3L ||
         abs(lines$size[j+1L]-lines$size[i])>3L ||
         lines$y[j+1L]-lines$y[j]>30L || lines$y[j+1L]<lines$y[j] ||
         grepl("[0-9]{4}|^\u00a9|^copyright",lines$text[j+1L],ignore.case=TRUE)) break
      lines$text[i] <- paste(lines$text[i],lines$text[j+1L]);drop <- c(drop,j+1L);j <- j+1L
    }
  }
  if(length(drop)) lines <- lines[-unique(drop),,drop=FALSE]
  hits <- list()
  substantive <- nchar(lines$text)>8L & lengths(strsplit(lines$text," ",fixed=TRUE))>=2L
  largest <- if(any(substantive)) max(lines$size[substantive]) else Inf
  for(i in seq_len(nrow(lines))) {
    s <- lines$text[i]
    if("zone" %in% names(lines) && lines$zone[i] %in%
       c("document_title","opening_host","speaker_title","cover_signatory")) next
    if("confidence" %in% names(lines) && lines$confidence[i]<min_confidence) next
    if(lines$size[i]<7.5 || grepl("https?://|\u00a9|copyright|^to cite|^recommended citation|^ISSN|^ISBN|Routledge|publisher",s,ignore.case=TRUE)) next
    explicit <- grepl("^(by|authors?|written by|edited by)[ :]+",s,ignore.case=TRUE)
    if(!explicit && grepl("[0-9]{4}",s)) next
    ranked <- grepl(.p00_rank,s,ignore.case=TRUE,perl=TRUE)
    if("complex_graphic" %in% names(lines) && lines$complex_graphic[i] && !explicit && !ranked && !.p00_person_cluster(lines,i)) next
    if("header_only" %in% names(lines) && lines$header_only[i] && !explicit && !ranked && !grepl("\\b[[:upper:]]\\.",s)) next
    if(!explicit && !ranked && largest>14 && lines$size[i]>=largest-.1 &&
       !grepl("\\b[[:upper:]]\\.",s)) next
    # Suppress attribution under an epigraph, photo credits, publishers and hosts.
    prev <- if(i>1L) paste(lines$text[max(1L,i-2L):(i-1L)],collapse=" ") else ""
    if(!explicit && !ranked && grepl('[\u201c\u201d"\u2014]|\\(.*photo|illustrat|photograph|foreword',prev,ignore.case=TRUE)) next
    people <- .p00_people(s)
    if(!length(people)) next
    # Reject sentence fragments even if a capitalized name is embedded after a comma.
    raw_start <- sub("^(by|authors?|written by|edited by)[ :]+","",s,ignore.case=TRUE)
    if(is.null(.p00_person(trimws(strsplit(raw_start,"[,;&]",perl=TRUE)[[1L]][1L]))) && !explicit && !ranked &&
       !grepl("[[:space:]]and[[:space:]]",s,ignore.case=TRUE)) next
    score <- if(explicit) P00_AUTHOR_SCORE_EXPLICIT else if(ranked) P00_AUTHOR_SCORE_RANKED else P00_AUTHOR_SCORE_LAYOUT
    role <- if(grepl("\\(eds?\\.?\\)|edited by",s,ignore.case=TRUE)) "editor" else "author"
    hits[[length(hits)+1L]] <- list(i=i,people=people,score=score,role=role)
  }
  if(!length(hits)) {
    footer <- paste(lines$text[if("zone"%in%names(lines)) lines$zone=="footer" else rep(FALSE,nrow(lines))],collapse=" ")
    if(grepl("EBSCO",footer,ignore.case=TRUE)) {
      match <- regmatches(footer,regexec("[0-9]{3,};[[:space:]]*([^;]+);",footer,perl=TRUE))[[1L]]
      if(length(match)) {
        p <- .p00_people(match[2L])
        if(length(p)) return(list(author=p[[1L]]$family,count=length(p),evidence=match[1L],role="author",confidence="publisher_footer_metadata"))
      }
    }
    if(!is.null(special)) return(special)
    organization <- .p00_org(lines)
    if(!is.null(organization)) return(organization)
    return(list(author="",count=0L,evidence="",role="",confidence="not_identified"))
  }
  # Keep the first connected byline block; a later credit is not another author.
  best <- which.max(vapply(hits,`[[`,integer(1L),"score"))
  h <- hits[[best]]; selected <- h$people; indices <- h$i
  # Preceding/following neighboring personal-name lines are the same author block.
  for(other in hits) {
    if(other$i==h$i) next
    dist <- abs(lines$y[other$i]-lines$y[h$i])
    if(dist<=65 && abs(lines$size[other$i]-lines$size[h$i])<=1.5 &&
       (h$score<P00_AUTHOR_SCORE_EXPLICIT || other$i>h$i)) {
      selected <- c(selected,other$people);indices <- c(indices,other$i)
    }
  }
  indices <- sort(unique(indices))
  # Restore printed order across separate lines and columns.
  selected <- unlist(lapply(indices,function(j) .p00_people(lines$text[j])),recursive=FALSE)
  names <- vapply(selected,`[[`,character(1L),"full")
  selected <- selected[!duplicated(tolower(names))]
  if(h$role=="editor") return(list(author=h$people[[1L]]$family,count=1L,evidence=lines$text[h$i],
    role="editor",confidence="first_listed_editor"))
  # Every name line seen, so a file name can pick among them (.p00_filename_author).
  cand <- lapply(hits,function(x) list(families=vapply(x$people,`[[`,character(1L),"family"),
    count=length(x$people),line=lines$text[x$i],role=x$role))
  list(author=selected[[1L]]$family,count=length(selected),evidence=paste(lines$text[indices],collapse=" | "),
       role=h$role,confidence=if(h$score>=P00_AUTHOR_SCORE_RANKED) "explicit_byline" else "layout_name_block",candidates=cand)
}
.p00_date_one <- function(s) {
  years <- regmatches(s,gregexpr("(?<![0-9])(?:1[5-9][0-9]{2}|20[0-9]{2})(?![0-9])",s,perl=TRUE))[[1L]]
  if(length(unique(years))!=1L) return(NULL)
  year <- as.integer(years[1L]);if(year>.p00_max_year()) return(NULL)
  lower <- tolower(s); mon <- NA_integer_; end <- NA_integer_; day <- NA_integer_;precision <- "year"
  # ISO dates are unambiguous. Other all-numeric dates contribute the year only.
  iso <- regmatches(s,regexec("(1[5-9][0-9]{2}|20[0-9]{2})-([01][0-9])-([0-3][0-9])",s,perl=TRUE))[[1L]]
  if(length(iso)) {mon <- as.integer(iso[3L]);day <- as.integer(iso[4L]);end <- mon;precision <- "day"}
  numeric_date <- regmatches(s,regexec("\\b([0-3]?[0-9])[/]([0-3]?[0-9])[/](1[5-9][0-9]{2}|20[0-9]{2})\\b",s,perl=TRUE))[[1L]]
  if(length(numeric_date)) {
    a <- as.integer(numeric_date[2L]);b <- as.integer(numeric_date[3L])
    if(a<=12L && b>12L) {mon <- a;day <- b;end <- mon;precision <- "day"}
    if(a>12L && b<=12L) {mon <- b;day <- a;end <- mon;precision <- "day"}
  }
  months <- c("jan(?:uary)?","feb(?:ruary)?","mar(?:ch)?","apr(?:il)?","may","jun(?:e)?","jul(?:y)?","aug(?:ust)?","sep(?:t(?:ember)?)?","oct(?:ober)?","nov(?:ember)?","dec(?:ember)?")
  found <- which(vapply(months,function(m) grepl(paste0("\\b",m,"\\b"),lower,perl=TRUE),logical(1L)))
  if(length(found)) {
    mon <- min(found);end <- max(found);precision <- if(length(found)>1L) "month_range" else "month"
    if(length(found)==1L) {
      m <- months[found]
      a <- regmatches(lower,regexec(paste0("\\b([0-3]?[0-9])[[:space:]]+",m,"\\b"),lower,perl=TRUE))[[1L]]
      b <- regmatches(lower,regexec(paste0("\\b",m,"[.]?[[:space:]]+([0-3]?[0-9])(?:st|nd|rd|th)?[,]?[[:space:]]+",year),lower,perl=TRUE))[[1L]]
      if(length(a)) day <- as.integer(a[2L]) else if(length(b)) day <- as.integer(b[2L])
      if(!is.na(day)) precision <- "day"
    }
  } else {
    q <- regmatches(lower,regexec("([1-4])(?:st|nd|rd|th|d)?[[:space:]]+quarter|quarter[[:space:]]+([1-4])",lower,perl=TRUE))[[1L]]
    if(length(q)) {n <- as.integer(q[which(nzchar(q[-1L]))[1L]+1L]);mon <- 3L*n-2L;end <- 3L*n;precision <- "quarter"}
    else if(grepl("\\b(spring|summer|fall|autumn|winter)\\b",lower)) precision <- "season"
  }
  if(!is.na(mon) && (mon<1L || end>12L)) return(NULL)
  if(!is.na(day)) {
    date <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d",year,mon,day)))
    if(is.na(date)) return(NULL)
  }
  list(year=year,month=mon,month_end=end,day=day,precision=precision)
}
.p00_dates <- function(lines) {
  empty <- list(year=NA_integer_,month=NA_integer_,month_end=NA_integer_,day=NA_integer_,precision="not_identified",evidence="",source="",conflict=FALSE)
  candidates <- list()
  for(i in seq_len(nrow(lines))) {
    s <- lines$text[i];lo <- tolower(s)
    if("zone" %in% names(lines) && lines$zone[i]=="document_title") next
    # A browser's canonical source URL can contain a publication year/month.
    # Treat it as a proxy, never as a verified date or a source of a day.
    if("zone" %in% names(lines) && lines$zone[i]=="source_url") {
      m <- regmatches(s,regexec("^https?://[^/ ]+/(?:[^/?# ]+/)*((?:19|20)[0-9]{2})/(0[1-9]|1[0-2])/(?:[^/?# ]+)",s,perl=TRUE))[[1L]]
      if(length(m)) {
        candidates[[length(candidates)+1L]] <- list(year=as.integer(m[2L]),
          month=as.integer(m[3L]),month_end=as.integer(m[3L]),day=NA_integer_,
          precision="month",evidence=s,source="source_url_date_proxy",score=P00_DATE_SCORE[["source_url_date_proxy"]],order=i)
      }
      next
    }
    if(i>1L) {
      previous <- trimws(tolower(lines$text[i-1L]))
      if(grepl("^(accepted|received|revised|downloaded|accessed|retrieved)[ :]*$",previous)) next
      if(grepl("^(published|publication date|release date)[ :]*$",previous)) {
        s <- paste(lines$text[i-1L],s);lo <- tolower(s)
      }
    }
    if(grepl("\\([12][0-9]{3}\\)[ :]+[0-9]+[-\u2013]|^[0-9]{1,3}[.] +|[12][0-9]{3}\\):",lo,perl=TRUE)) next
    if(grepl("accepted|received|revised|download|accessed|retrieved|printed on|print date|file created|photo|photograph|copyright clearance|^issn|^isbn",lo)) next
    if(grepl("[\u201c\u201d].*published in|in response to|in reply to",lo) && !grepl("^to cite|^recommended citation",lo)) next
    # Do not mine publication years out of DOI strings or reference URLs.
    if(grepl("doi\\.?org/|10\\.[0-9]{4,9}/",lo) && !grepl("to cite|vol|issue",lo)) next
    score <- 0L;type <- ""
    if(grepl("\\b(vol|volume|issue|quarter|journal|review|quarterly|edition)\\b",lo,perl=TRUE)) {score <- P00_DATE_SCORE[["issue_or_edition"]];type <- "issue_or_edition"}
    if(grepl("^to cite this|recommended citation",lo)) {score <- P00_DATE_SCORE[["citation"]];type <- "citation"}
    if(grepl("^(first )?published|^publication date|^release date",lo)) {score <- P00_DATE_SCORE[["publication"]];type <- "publication"}
    if(grepl("published online|online first|first published online",lo)) {score <- P00_DATE_SCORE[["online_publication"]];type <- "online_publication"}
    if(grepl("copyright|\u00a9",lo)) {score <- P00_DATE_SCORE[["copyright_proxy"]];type <- "copyright_proxy"}
    if(grepl("^first edition",lo)) {score <- P00_DATE_SCORE[["first_edition"]];type <- "first_edition"}
    if(grepl("^by .*[0-9]{4}",lo)) {score <- P00_DATE_SCORE[["byline_date"]];type <- "byline_date"}
    if(grepl("^(jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec).*[12][0-9]{3}",lo) && nchar(lo)<75L) {score <- max(score,P00_DATE_SCORE[["front_matter_date"]]);if(!nzchar(type)) type <- "front_matter_date"}
    if(grepl("\\b(spring|summer|fall|autumn|winter)\\b.*[0-9]{4}",lo) && nchar(lo)<100L) {score <- max(score,P00_DATE_SCORE[["issue_season"]]);if(!nzchar(type)) type <- "issue_season"}
    if(grepl("^(?:(?:[0-9]{1,2}[[:space:]]+)?(?:jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)[[:alpha:].]*[[:space:]]+|[12][0-9]{3}$|[0-9]{1,2}[-/][0-9]{1,2}[-/][12][0-9]{3}$|[12][0-9]{3}-[01][0-9]-[0-3][0-9]$)",lo,perl=TRUE)) {score <- max(score,P00_DATE_SCORE[["front_matter_date"]]);if(!nzchar(type)) type <- "front_matter_date"}
    if(grepl("^[12][0-9]{3}[.]?[[:space:]].*(press|publishing|publisher)",lo)) {score <- P00_DATE_SCORE[["publisher_imprint"]];type <- "publisher_imprint"}
    # An unlabelled numeric date in a browser footer is usually the print date.
    if(grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}",lo)) {
      if(!"zone" %in% names(lines) || lines$zone[i]!="front") next
      score <- P00_DATE_SCORE[["front_matter_numeric_date"]];type <- "front_matter_numeric_date"
    }
    if(score==0L) next
    d <- .p00_date_one(s)
    if(is.null(d)) next
    d$evidence <- s;d$source <- type;d$score <- score;d$order <- i
    candidates[[length(candidates)+1L]] <- d
  }
  if(!length(candidates)) return(empty)
  score <- vapply(candidates,`[[`,integer(1L),"score")
  top <- which(score==max(score));winner <- candidates[[top[1L]]]
  # Equal-priority contradictory years are kept visible, never silently merged.
  winner$conflict <- length(unique(vapply(candidates[top],`[[`,integer(1L),"year")))>1L
  winner[c("year","month","month_end","day","precision","evidence","source","conflict")]
}
.p00_ocr <- function(onepage, cut, header_only, width, height, language, boxes=NULL) {
  pattern <- paste0(tempfile(),"-page%d.%s")
  pngfile <- sprintf(pattern,1L,"png");cropfile <- tempfile(fileext=".png")
  on.exit(unlink(c(pngfile,cropfile)))
  pdftools::pdf_convert(onepage,format="png",pages=1L,filenames=pattern,dpi=P00_OCR_DPI,verbose=FALSE)
  im <- png::readPNG(pngfile);H <- dim(im)[1L];W <- dim(im)[2L]
  limit <- min(.89,max(.12,cut/height))
  regions <- if(cut>=height*.98 && !header_only) list(c(1L,H)) else
    list(c(1L,max(1L,floor(H*limit))),c(max(1L,floor(H*.89)),H))
  regions <- lapply(regions,function(r) c(r,1L,W))
  if(!is.null(boxes)) regions <- lapply(boxes,function(b) c(max(1L,floor(b[2L]*H/height)),
    min(H,ceiling(b[4L]*H/height)),max(1L,floor(b[1L]*W/width)),min(W,ceiling(b[3L]*W/width))))
  rows <- list();engine <- tesseract::tesseract(language,options=if(is.null(boxes)) NULL else list(tessedit_pageseg_mode=6))
  for(region in regions) {
    if(region[2L]-region[1L]<P00_OCR_MIN_CROP_PX || region[4L]-region[3L]<P00_OCR_MIN_CROP_PX) next
    cropped <- if(length(dim(im))==2L) im[region[1L]:region[2L],region[3L]:region[4L],drop=FALSE] else im[region[1L]:region[2L],region[3L]:region[4L],,drop=FALSE]
    # Light lettering on dark covers is easier to recognize after inversion.
    if(length(dim(cropped))==3L && dim(cropped)[3L]>=3L) {
      gray <- .2126*cropped[,,1L]+.7152*cropped[,,2L]+.0722*cropped[,,3L]
      if(median(gray)<.45) cropped <- 1-gray
    } else if(median(cropped)<.45) cropped <- 1-cropped
    png::writePNG(cropped,cropfile)
    dat <- tesseract::ocr_data(cropfile,engine=engine)
    if(!nrow(dat)) next
    boxes <- t(vapply(strsplit(dat$bbox,",",fixed=TRUE),as.numeric,numeric(4L)))
    keep <- is.finite(dat$confidence)&dat$confidence>=P00_OCR_MIN_WORD_CONF&nzchar(trimws(dat$word))
    if(!any(keep)) next
    boxes <- boxes[keep,,drop=FALSE]
    rows[[length(rows)+1L]] <- data.frame(text=dat$word[keep],x=(boxes[,1L]+region[3L]-1L)*width/W,
      y=(boxes[,2L]+region[1L]-1L)*height/H,width=(boxes[,3L]-boxes[,1L])*width/W,
      height=(boxes[,4L]-boxes[,2L])*height/H,font_size=(boxes[,4L]-boxes[,2L])*height/H,confidence=dat$confidence[keep])
  }
  if(!length(rows)) return(.p00_lines(data.frame()))
  result <- .p00_lines(do.call(rbind,rows))
  if(nrow(result)>P00_GRAPHIC_MIN_LINES && median(nchar(result$text))<P00_GRAPHIC_MAX_MEDIAN_CHARS && median(result$right-result$x)<width*P00_GRAPHIC_MAX_WIDTH_SHARE)
    result$complex_graphic <- TRUE
  result
}
# Local bibliographic records are source evidence, never filename overrides.
.p00_scalar <- function(x) if(is.null(x) || !length(x) || is.na(x[1L])) "" else trimws(as.character(x[1L]))
.p00_norm <- function(s) trimws(gsub("[^a-z0-9]+"," ",tolower(.p00_ascii(s))))
.p00_doi <- function(s) {
  s <- tolower(trimws(utils::URLdecode(s)))
  s <- sub("^(https?://(dx[.])?doi[.]org/|doi:[[:space:]]*)","",s)
  s <- sub("[.,;]+$","",s)
  while(endsWith(s,")") && lengths(regmatches(s,gregexpr(")",s,fixed=TRUE)))>
        lengths(regmatches(s,gregexpr("(",s,fixed=TRUE)))) s <- substr(s,1,nchar(s)-1L)
  if(grepl("^10[.][0-9]{4,9}/[^[:space:]]+$",s)) s else ""
}
.p00_isbn <- function(s) {
  s <- toupper(gsub("[-[:space:]]","",s))
  if(grepl("^[0-9]{9}[0-9X]$",s)) {
    d <- strsplit(s,"",fixed=TRUE)[[1L]];d <- ifelse(d=="X",10L,as.integer(replace(d,d=="X","10")))
    if(sum(d*(10:1))%%11L!=0L) return("")
    s <- paste0("978",substr(s,1,9));d <- as.integer(strsplit(s,"",fixed=TRUE)[[1L]])
    return(paste0(s,(10-sum(d*rep(c(1,3),6))%%10)%%10))
  }
  if(grepl("^97[89][0-9]{10}$",s)) {
    d <- as.integer(strsplit(s,"",fixed=TRUE)[[1L]])
    if(sum(d*rep(c(1,3),length.out=13))%%10==0) return(s)
  }
  ""
}
.p00_url <- function(s) sub("/$","",sub("#.*$","",trimws(s)))
.p00_edition <- function(s) {
  s <- tolower(trimws(s));if(!nzchar(s)) return("")
  words <- c("first","second","third","fourth","fifth","sixth","seventh","eighth","ninth","tenth")
  for(i in seq_along(words)) if(grepl(paste0("\\b",words[i],"\\b"),s)) return(as.character(i))
  m <- regmatches(s,regexpr("\\b[0-9]{1,2}(st|nd|rd|th)?\\b",s,perl=TRUE))
  if(length(m) && nzchar(m)) sub("(st|nd|rd|th)$","",m) else .p00_norm(s)
}
.p00_iso <- function(s) {
  s <- trimws(s);if(!nzchar(s)) return("")
  s <- sub("[/ -]+$","",s)
  if(grepl("^[0-9]{4}([/-][0-9]{1,2}){0,2}$",s)) {
    x <- as.integer(strsplit(s,"[-/]",perl=TRUE)[[1L]])
    if(x[1]<P00_MIN_YEAR || x[1]>.p00_max_year()) return("")
    if(length(x)>1L && (x[2]<1L || x[2]>12L)) return("")
    if(length(x)>2L && is.na(suppressWarnings(as.Date(sprintf("%04d-%02d-%02d",x[1],x[2],x[3]))))) return("")
    return(paste(c(as.character(x[1]),if(length(x)>1L) sprintf("%02d",x[-1L])),collapse="-"))
  }
  d <- .p00_date_one(s);if(is.null(d)) return("")
  .p00_date_string(d)
}
.p00_date_string <- function(d) {
  if(is.na(d$year)) return("")
  out <- as.character(d$year)
  if(!is.na(d$month) && identical(d$month,d$month_end)) {
    out <- paste0(out,sprintf("-%02d",d$month))
    if(!is.na(d$day)) out <- paste0(out,sprintf("-%02d",d$day))
  }
  out
}
.p00_from_iso <- function(s,source) {
  x <- as.integer(strsplit(s,"-",fixed=TRUE)[[1L]])
  list(year=x[1L],month=if(length(x)>1L) x[2L] else NA_integer_,
    month_end=if(length(x)>1L) x[2L] else NA_integer_,day=if(length(x)>2L) x[3L] else NA_integer_,
    precision=c("year","month","day")[length(x)],evidence=s,source=source,conflict=FALSE)
}
# A printed document code ending a line (e.g. R10-05) is also a report number.
.p00_document_code_pattern <- "(?<![A-Za-z0-9-])[A-Z][A-Z0-9]{1,5}-[0-9]{1,4}$"
.p00_document_codes <- function(text) {
  text <- trimws(text);regmatches(text,regexpr(.p00_document_code_pattern,text,perl=TRUE))
}
# OCR can replace the native lines and lose a printed code the native text had.
.p00_with_native_codes <- function(ids,native_text) {
  ids$report_number <- unique(c(ids$report_number,.p00_document_codes(native_text)));ids
}
.p00_identifiers <- function(lines) {
  text <- if(nrow(lines)) paste(lines$text,collapse=" ") else ""
  hits <- function(pattern) unique(regmatches(text,gregexpr(pattern,text,perl=TRUE,ignore.case=TRUE))[[1L]])
  doi <- unique(Filter(nzchar,vapply(hits("10[.][0-9]{4,9}/[^[:space:]<>\"]+"),.p00_doi,character(1L))))
  isbn <- hits("ISBN(?:-1[03])?[ :]+(?:97[89](?:[ -]*[0-9]){10}|[0-9](?:[ -]*[0-9]){8}[ -]*[0-9X])")
  isbn <- unique(Filter(nzchar,vapply(sub("^ISBN(?:-1[03])?[ :]+","",isbn,ignore.case=TRUE,perl=TRUE),.p00_isbn,character(1L))))
  url <- if(nrow(lines)) unique(lines$text[lines$zone=="source_url" & grepl("^https?://",lines$text)]) else character()
  url <- vapply(url,.p00_url,character(1L))
  report <- hits("(?:report|document|publication)[[:space:]]+(?:no[.]?|number|id)[ :#]+[A-Z0-9][A-Z0-9./-]+")
  report <- toupper(sub("^.*?(?:no[.]?|number|id)[ :#]+","",report,ignore.case=TRUE,perl=TRUE))
  if(nrow(lines)) report <- unique(c(report,.p00_document_codes(lines$text)))
  chapter <- if(nrow(lines)) lines$text[grepl("^chapter[ :]+[0-9]+\\b",lines$text,ignore.case=TRUE)] else character()
  edition <- hits("(?:[0-9]{1,2}(?:st|nd|rd|th)?|first|second|third|fourth|fifth|sixth|seventh|eighth|ninth|tenth)[[:space:]]+edition")
  title_text <- character()
  if(nrow(lines)) {
    front <- lines[lines$zone %in% c("front","document_title"),,drop=FALSE]
    if("header_only" %in% names(front)) front <- front[!front$header_only,,drop=FALSE]
    if(nrow(front)) for(page in if("page" %in% names(front)) unique(front$page) else 1L) {
      f <- if("page" %in% names(front)) front[front$page==page,,drop=FALSE] else front
      meaningful <- nchar(f$text)>3 & !grepl("https?://|^ISBN|^ISSN|^doi|^10[.][0-9]|^copyright|^\u00a9|[0-9]{4}",f$text,ignore.case=TRUE)
      if(any(meaningful)) {
        big <- max(f$size[meaningful]);words <- strsplit(f$text," ",fixed=TRUE)
        heading <- vapply(words,function(w) length(w)<=20 && mean(grepl("^[[:lower:]]",w))<.6,logical(1L))
        title_text <- c(title_text,f$text[meaningful & (f$size>=big*.65 & heading | f$zone=="document_title")])
      }
    }
  }
  list(doi=doi,isbn=isbn,url=url,report_number=report,title_text=paste(title_text,collapse=" "),
       chapter=if(length(chapter)) sub("^chapter[ :]+([0-9]+).*$","\\1",chapter[1L],ignore.case=TRUE) else "",
       edition=if(length(edition)) .p00_edition(edition[1L]) else "",
       text=text)
}
.p00_date_fields <- function(lines,selected) {
  fields <- list(publication_print="",publication_online="",publication_other="",
                 accepted_date="",received_date="",accessed_date="",downloaded_date="")
  for(s in if(nrow(lines)) lines$text else character()) {
    key <- if(grepl("^accepted",s,ignore.case=TRUE)) "accepted_date" else
      if(grepl("^received",s,ignore.case=TRUE)) "received_date" else
      if(grepl("^(accessed|retrieved)",s,ignore.case=TRUE)) "accessed_date" else
      if(grepl("^downloaded",s,ignore.case=TRUE)) "downloaded_date" else
      if(grepl("^(first )?published online|^online publication",s,ignore.case=TRUE)) "publication_online" else
      if(grepl("^print publication|^published in print",s,ignore.case=TRUE)) "publication_print" else ""
    if(nzchar(key)) {
      d <- .p00_date_one(s);if(!is.null(d) && !nzchar(fields[[key]])) fields[[key]] <- .p00_date_string(d)
    }
  }
  if(!is.na(selected$year) && !selected$source %in% c("copyright_proxy","source_url_date_proxy")) {
    k <- if(selected$source=="online_publication") "publication_online" else "publication_other"
    if(!nzchar(fields[[k]])) fields[[k]] <- .p00_date_string(selected)
  }
  fields
}
.p00_catalog_columns <- c("id","type","title","authors","editors","doi","isbn","url","report_number",
  "edition","parent_id","parent_title","chapter_number","publication_print","publication_online",
  "publication_other","accepted_date","received_date","accessed_date","downloaded_date","date_status","provenance")
.p00_empty_record <- function() as.list(setNames(rep("",length(.p00_catalog_columns)),.p00_catalog_columns))
.p00_names_field <- function(x) paste(x[nzchar(x)],collapse=" | ")
.p00_validate_record <- function(r) {
  for(n in .p00_catalog_columns) r[[n]] <- .p00_scalar(r[[n]])
  if(!nzchar(r$title)) stop("Bibliography record lacks a title: ",r$id)
  if(nzchar(r$doi)) {v<-.p00_doi(r$doi);if(!nzchar(v)) stop("Invalid DOI in record ",r$id);r$doi<-v}
  if(nzchar(r$isbn)) {v<-.p00_isbn(r$isbn);if(!nzchar(v)) stop("Invalid ISBN in record ",r$id);r$isbn<-v}
  r$url <- .p00_url(r$url);r$edition <- .p00_edition(r$edition);r$report_number<-toupper(r$report_number)
  for(k in c("publication_print","publication_online","publication_other","accepted_date","received_date","accessed_date","downloaded_date")) {
    if(nzchar(r[[k]])) {
      v <- .p00_iso(r[[k]]);if(!nzchar(v)) stop("Invalid date ",k," in record ",r$id,": ",r[[k]])
      r[[k]] <- v
    }
  }
  r$date_status <- tolower(r$date_status)
  if(!r$date_status %in% c("","undated")) stop("date_status must be blank or 'undated' in record ",r$id)
  if(r$date_status=="undated" && any(nzchar(unlist(r[c("publication_print","publication_online","publication_other")]))))
    stop("Record ",r$id," is 'undated' but has a publication date")
  r$type <- tolower(r$type)
  r$type <- switch(r$type,jour="article",journal="article",chap="chapter",incollection="chapter",inbook="chapter",rprt="report",r$type)
  r
}
.p00_read_ris <- function(path) {
  lines <- readLines(path,warn=FALSE,encoding="UTF-8");if(!length(lines)) return(list())
  lines[1L] <- sub("^\ufeff","",lines[1L])
  out <- list();r <- NULL;last <- ""
  finish <- function(x) {
    get <- function(...) {for(k in c(...)) if(length(x[[k]])) return(x[[k]][1L]);""}
    z <- .p00_empty_record();z$id <- get("ID");z$type <- get("TY");z$title <- get("TI","T1")
    z$authors <- .p00_names_field(if(length(x$AU)) x$AU else x$A1)
    z$editors <- .p00_names_field(x$A2);z$doi <- get("DO");z$url <- get("UR");z$edition <- get("ET")
    sns <- vapply(x$SN,.p00_isbn,character(1L));sns <- unique(sns[nzchar(sns)])
    if(length(sns)>1L) stop("Multiple distinct ISBN editions in RIS record")
    z$isbn <- if(length(sns)) sns[1L] else ""
    dates <- unlist(x[c("DA","Y1","PY")],use.names=FALSE)
    dates <- dates[nzchar(dates)]
    if(length(dates)) {
      iso <- vapply(dates,.p00_iso,character(1L))
      if(any(!nzchar(iso))) stop("Invalid publication date in RIS record: ",z$id)
      best <- iso[which.max(nchar(iso))]
      if(any(!vapply(iso,function(d) startsWith(best,d),logical(1L))))
        stop("Conflicting untyped publication dates in RIS record: ",z$id)
      z$publication_other <- best
    }
    z$accessed_date <- get("Y2")
    if(toupper(z$type)=="CHAP") z$parent_title <- get("T2","BT")
    if(toupper(z$type)=="RPRT") z$report_number <- get("M1")
    z
  }
  for(line in lines) {
    m <- regmatches(line,regexec("^([A-Z0-9]{2})  - ?(.*)$",line))[[1L]]
    if(length(m)) {
      tag <- m[2L];value <- m[3L]
      if(tag=="TY") {if(!is.null(r)) stop("Unterminated RIS record");r <- list()}
      if(is.null(r)) {if(tag=="ER") stop("RIS ER without TY");next}
      if(tag=="ER") {out[[length(out)+1L]] <- finish(r);r <- NULL;last <- "";next}
      r[[tag]] <- c(r[[tag]],value);last <- tag
    } else if(nzchar(trimws(line))) {
      if(is.null(r) || !nzchar(last)) stop("Malformed RIS line: ",line)
      n <- length(r[[last]]);r[[last]][n] <- paste(r[[last]][n],trimws(line))
    }
  }
  if(!is.null(r)) stop("RIS file is missing its final ER tag")
  out
}
# Balanced BibTeX reader: braces/quotes, @string macros, concatenation and crossref.
# Unsupported LaTeX commands in titles/names are retained and block automatic
# attribution rather than silently changing their meaning.
.p00_read_bib <- function(path) {
  s <- sub("^\ufeff","",paste(readLines(path,warn=FALSE,encoding="UTF-8"),collapse="\n"));i <- 1L;n <- nchar(s)
  ch <- function() if(i<=n) substr(s,i,i) else ""
  skip <- function() {while(i<=n) {if(ch()=="%") {while(i<=n && ch()!="\n") i<<-i+1L}
    else if(grepl("[[:space:],]",ch())) i<<-i+1L else break}}
  atom <- function(pattern) {start<-i;while(i<=n && grepl(pattern,ch())) i<<-i+1L;substr(s,start,i-1L)}
  balanced <- function(open,close) {
    i<<-i+1L;start<-i;depth<-1L;brace_depth<-0L
    while(i<=n) {
      c<-ch();if(c=="\\") {i<<-i+2L;next}
      if(c==open && open!=close) depth<-depth+1L
      if(open==close && c=="{") brace_depth<-brace_depth+1L
      if(open==close && c=="}") brace_depth<-brace_depth-1L
      if(c==close && (open!=close || brace_depth==0L)) depth<-depth-1L
      if(depth==0L) {v<-substr(s,start,i-1L);i<<-i+1L;return(v)}
      i<<-i+1L
    }
    stop("Unclosed BibTeX value")
  }
  macros <- as.list(setNames(month.name,tolower(month.abb)))
  value <- function() {
    parts<-character()
    repeat {
      skip();c<-ch()
      v <- if(c=="{") balanced("{","}") else if(c=='"') balanced('"','"') else {
        a<-atom("[A-Za-z0-9_:-]");if(!nzchar(a)) stop("Missing BibTeX field value")
        if(grepl("^[0-9]+$",a)) a else if(!is.null(macros[[tolower(a)]])) macros[[tolower(a)]] else stop("Undefined BibTeX macro: ",a)
      }
      parts<-c(parts,v);skip();if(ch()!="#") break;i<<-i+1L
    }
    paste0(parts,collapse="")
  }
  raw<-list()
  while(i<=n) {
    skip();if(i>n) break
    if(ch()!="@") stop("Expected BibTeX entry at character ",i)
    i<-i+1L;kind<-tolower(atom("[A-Za-z]"));skip();open<-ch()
    if(!open %in% c("{","(")) stop("Malformed BibTeX entry")
    close<-if(open=="{") "}" else ")"
    if(kind=="comment") {balanced(open,close);next}
    i<-i+1L
    if(kind=="preamble") {value();skip();if(ch()!=close) stop("Malformed preamble");i<-i+1L;next}
    key<-"";fields<-list()
    if(kind!="string") {skip();key<-atom("[^,[:space:]{}()]");skip()}
    repeat {
      skip();if(ch()==close) {i<-i+1L;break}
      field<-tolower(atom("[A-Za-z0-9_-]"));skip()
      if(!nzchar(field) || ch()!="=") stop("Malformed BibTeX field in ",key)
      i<-i+1L;v<-value()
      if(!is.null(fields[[field]])) stop("Duplicate BibTeX field: ",field)
      fields[[field]]<-v
    }
    if(kind=="string") {for(k in names(fields)) macros[[k]]<-fields[[k]];next}
    fields$id<-key;fields$type<-kind;raw[[length(raw)+1L]]<-fields
  }
  lapply(raw,function(x) {
    z<-.p00_empty_record();for(k in intersect(names(x),names(z))) z[[k]]<-x[[k]]
    z$authors<-.p00_names_field(.p00_bib_names(.p00_scalar(x$author)))
    z$editors<-.p00_names_field(.p00_bib_names(.p00_scalar(x$editor)))
    z$parent_id<-.p00_scalar(x$crossref);z$parent_title<-.p00_scalar(x$booktitle)
    z$chapter_number<-.p00_scalar(x$chapter);z$report_number<-.p00_scalar(x$number)
    z$publication_other<-if(nzchar(.p00_scalar(x$date))) x$date else paste(.p00_scalar(x$month),.p00_scalar(x$year))
    z$accessed_date<-.p00_scalar(x$urldate)
    # Remove protective braces from titles; keep braces around corporate authors.
    z$title<-gsub("[{}]","",z$title);z$parent_title<-gsub("[{}]","",z$parent_title)
    z
  })
}
.p00_bib_names <- function(s) {
  if(!nzchar(s)) return(character())
  # Split 'and' only at top level; {Research and Development Council} is one name.
  chars<-strsplit(s,"",fixed=TRUE)[[1L]];depth<-0L;start<-1L;out<-character();i<-1L
  while(i<=length(chars)) {
    if(chars[i]=="{") depth<-depth+1L
    if(chars[i]=="}") depth<-depth-1L
    if(depth==0L && substr(s,i,i+4L)==" and ") {out<-c(out,substr(s,start,i-1L));i<-i+5L;start<-i;next}
    i<-i+1L
  }
  trimws(c(out,substr(s,start,nchar(s))))
}
pipeline_00_read_bibliography <- function(files) {
  out<-list()
  for(path in files) {
    path<-normalizePath(path.expand(path),mustWork=TRUE,winslash="/")
    ext<-tolower(tools::file_ext(path))
    records<-switch(ext,ris=.p00_read_ris(path),bib=.p00_read_bib(path),bibtex=.p00_read_bib(path),csv={
      d<-utils::read.csv(path,colClasses="character",check.names=FALSE,na.strings="",fileEncoding="UTF-8")
      names(d)<-sub("^\ufeff","",names(d))
      if(!"title" %in% names(d)) stop("Bibliography CSV requires title and bibliographic fields, not corrected filenames")
      if(any(c("correct_filename","actual","final_name","source_md5") %in% names(d))) stop("Answer/filename tables are not bibliographic records")
      lapply(seq_len(nrow(d)),function(i) as.list(d[i,,drop=FALSE]))
    },stop("Use .ris, .bib or a bibliographic .csv"))
    for(i in seq_along(records)) {
      r<-records[[i]];if(!nzchar(.p00_scalar(r$id))) r$id<-paste0(basename(path),":",i)
      r$provenance<-paste(Filter(nzchar,c(.p00_scalar(r$provenance),path,unname(tools::md5sum(path)),r$id)),collapse=" | ")
      out[[length(out)+1L]]<-.p00_validate_record(r)
    }
  }
  if(length(out) && anyDuplicated(vapply(out,`[[`,character(1L),"id"))) stop("Bibliography record IDs must be unique")
  out
}
pipeline_00_save_sources <- function(records,file) {
  # Capture source citations at acquisition. Ordered authors/editors use ' | '.
  # This writes a local bibliography, never changes or renames a PDF.
  if(!is.data.frame(records)) stop("records must be a bibliographic data frame")
  if(any(c("actual","correct_filename","final_name","source_md5") %in% names(records))) stop("Filename overrides are not source citations")
  rows<-lapply(seq_len(nrow(records)),function(i) .p00_validate_record(as.list(records[i,,drop=FALSE])))
  if(!length(rows)) stop("No source records supplied")
  if(file.exists(file)) stop("Source bibliography already exists; choose a new output file")
  .p00_csv(do.call(rbind,lapply(rows,as.data.frame,stringsAsFactors=FALSE)),file)
  invisible(file)
}
.p00_title_agrees <- function(title,text) {
  t<-.p00_norm(title);x<-.p00_norm(text)
  nzchar(t) && nchar(t)>=4L &&
    grepl(paste0(" ",t," "),paste0(" ",x," "),fixed=TRUE)
}
.p00_catalog_author <- function(s) {
  if(!nzchar(s)) return(NULL)
  names<-trimws(strsplit(s," | ",fixed=TRUE)[[1L]])
  surname<-function(n) {
    if(grepl("^\\{.*\\}$",n)) return(.p00_slug(substr(n,2,nchar(n)-1L)))
    if(grepl("\\\\",n)) return("")
    org<-.p00_org(data.frame(text=n,confidence=100))
    if(!is.null(org)) return(org$author)
    if(!grepl(",",n,fixed=TRUE) && grepl("\\b(University|Institute|Council|Commission|Committee|Department|Ministry|Agency|Association)\\b",n)) return(.p00_slug(n))
    n<-gsub("[{}]","",n)
    if(grepl(",",n,fixed=TRUE)) return(trimws(strsplit(n,",",fixed=TRUE)[[1L]][1L]))
    p<-.p00_person(n);if(is.null(p)) "" else p$family
  }
  fam<-vapply(names,surname,character(1L))
  if(any(!nzchar(fam))) return(NULL)
  corporate<-grepl("^\\{.*\\}$",names[1L]) ||
    (!grepl(",",names[1L],fixed=TRUE) && is.null(.p00_person(names[1L])))
  list(author=fam[1L],count=length(fam),evidence=s,role=if(corporate) "organization" else "author",confidence="matched_local_bibliography")
}
.p00_enrich <- function(e,catalog,policy) {
  e$catalog_status<-if(length(catalog)) "not_matched" else "no_bibliography"
  e$catalog_id<-"";e$catalog_source<-"";e$catalog_note<-""
  e$parent_title<-"";e$parent_authors<-"";e$parent_editors<-"";e$parent_isbn<-""
  e$catalog_date_keys<-character()
  e$naming_date_type<-"unresolved"
  if(e$status=="error") return(e)
  e<-.p00_choose_date(e,policy)
  z<-e$identifiers;eligible<-list();scores<-numeric();rejected<-character()
  for(r in catalog) {
    idmatch <- (nzchar(r$doi) && r$doi %in% z$doi) || (nzchar(r$isbn) && r$isbn %in% z$isbn) ||
      (nzchar(r$url) && r$url %in% z$url) || (nzchar(r$report_number) && r$report_number %in% z$report_number)
    if(!idmatch) next
    # A document code is a unique printed key, so a title the layout detector missed does not veto it.
    code_match <- nzchar(r$report_number) && r$report_number %in% z$report_number &&
      grepl(.p00_document_code_pattern,r$report_number,perl=TRUE)
    if(!code_match && !.p00_title_agrees(r$title,z$title_text)) {rejected<-c(rejected,"identifier_title_conflict");next}
    if(nzchar(r$edition) && nzchar(z$edition) && r$edition!=z$edition) {rejected<-c(rejected,"edition_conflict");next}
    eligible[[length(eligible)+1L]]<-r
    scores<-c(scores,if(nzchar(r$doi) && r$doi %in% z$doi) 100 else
      if(nzchar(r$url) && r$url %in% z$url) 80 else
      if(nzchar(r$report_number) && r$report_number %in% z$report_number) 70 else
      if(nzchar(z$chapter) && r$type=="chapter") 65 else 60)
  }
  if(length(eligible)) eligible<-eligible[scores==max(scores)]
  if(length(eligible)>1L) {e$catalog_status<-"ambiguous_records";return(e)}
  if(!length(eligible)) {
    if(length(rejected)) e$catalog_status<-paste(unique(rejected),collapse=";")
    return(.p00_choose_date(e,policy))
  }
  r<-eligible[[1L]];is_chapter<-nzchar(z$chapter)
  parent_only<-is_chapter && r$type=="book"
  author<-if(parent_only) NULL else .p00_catalog_author(r$authors)
  # A matching document code outranks a printed byline (e.g. a translator's name).
  by_code<-nzchar(r$report_number) && r$report_number %in% z$report_number &&
    grepl(.p00_document_code_pattern,r$report_number,perl=TRUE)
  if(!is.null(author) && !by_code && nzchar(e$author$author) && e$author$role=="author" &&
     .p00_norm(e$author$author)!=.p00_norm(author$author)) {
    e$catalog_status<-"author_conflict";return(e)
  }
  e$catalog_status<-if(parent_only) "matched_parent" else "matched"
  e$catalog_id<-r$id;e$catalog_source<-r$provenance
  parent<-NULL
  if(parent_only) parent<-r else if(nzchar(r$parent_id)) {
    ps<-Filter(function(p) p$id==r$parent_id && p$type=="book",catalog)
    if(length(ps)==1L) {
      p<-ps[[1L]]
      linked<-nzchar(r$parent_title) && .p00_norm(r$parent_title)==.p00_norm(p$title)
      edition_ok<-nzchar(r$isbn) && r$isbn==p$isbn
      if(!edition_ok) edition_ok<-nzchar(p$isbn) && p$isbn %in% z$isbn
      if(!edition_ok) edition_ok<-nzchar(r$edition) && r$edition==p$edition
      # Positive evidence cannot cancel an explicit edition/ISBN contradiction.
      if(nzchar(r$isbn) && nzchar(p$isbn) && r$isbn!=p$isbn) edition_ok<-FALSE
      if(nzchar(r$edition) && nzchar(p$edition) && r$edition!=p$edition) edition_ok<-FALSE
      if(nzchar(z$edition) && nzchar(p$edition) && z$edition!=p$edition) edition_ok<-FALSE
      if(linked && edition_ok) parent<-p else e$catalog_note<-"Parent link lacks matching title and ISBN/edition; no inheritance"
    } else e$catalog_note<-"Parent record missing or ambiguous; no inheritance"
  }
  if(!is.null(parent)) {
    e$parent_title<-parent$title;e$parent_authors<-parent$authors;e$parent_editors<-parent$editors;e$parent_isbn<-parent$isbn
  } else e$parent_title<-r$parent_title
  if(!is.null(author)) e$author<-author
  if(!parent_only && !nzchar(r$authors) && nzchar(r$editors) && !nzchar(e$author$author) && r$type=="book") {
    editor<-.p00_catalog_author(r$editors)
    if(!is.null(editor)) {editor$count<-1L;editor$role<-"editor";editor$confidence<-"matched_first_editor";e$author<-editor}
  }
  for(k in names(e$date_fields)) {
    value<-r[[k]]
    if(!nzchar(value) && !is.null(parent) && k %in% c("publication_print","publication_online","publication_other")) value<-parent[[k]]
    if(nzchar(value)) {
      if(nzchar(e$date_fields[[k]]) && !startsWith(e$date_fields[[k]],value) && !startsWith(value,e$date_fields[[k]]))
        e$catalog_note<-paste(e$catalog_note,"PDF/catalog date disagreement:",k,e$date_fields[[k]],"vs",value)
      e$date_fields[[k]]<-value
      e$catalog_date_keys<-unique(c(e$catalog_date_keys,k))
    }
  }
  # An 'undated' record (ancient, BCE or century-only works) overrides any printed
  # date, such as a semester line, so the file gets the nd label.
  if(!parent_only && r$date_status=="undated" && !length(e$catalog_date_keys)) {
    e$date_fields[c("publication_print","publication_online","publication_other")]<-""
    e$date<-modifyList(.p00_dates(data.frame()),list(source="local_bibliography_undated",evidence="catalog: undated"))
  }
  .p00_choose_date(e,policy)
}
.p00_choose_date <- function(e,policy) {
  keys<-if(policy=="print_preferred") c("publication_print","publication_other","publication_online") else
    c("publication_online","publication_other","publication_print")
  found<-keys[vapply(e$date_fields[keys],nzchar,logical(1L))]
  if(length(found)) {
    key<-found[1L];v<-e$date_fields[[key]]
    # Preserve a native interval (e.g. Sep-Oct) when no different source/date wins.
    from_catalog<-key %in% e$catalog_date_keys
    if(from_catalog || (key!="publication_other" && v!=.p00_date_string(e$date)))
      e$date<-.p00_from_iso(v,paste0(if(from_catalog) "local_bibliography_" else "front_matter_",key))
    e$naming_date_type<-key
  } else e$naming_date_type<-if(e$date$source %in% c("copyright_proxy","source_url_date_proxy")) e$date$source else "unresolved"
  e
}

# File names are weak evidence and are used in two narrow ways only. They never
# replace what the front matter prints: (1) among name lines already printed on
# the front matter, a family name that also appears in the file name decides
# which one is the author (a series banner such as ORAL HISTORY TRANSCRIPT can
# otherwise look like a name); (2) when the front matter prints no publication
# year, a single year or ISO date in the file name is used and flagged for review.
.p00_filename_hints <- function(rel) {
  base <- sub("[.]pdf$","",basename(rel),ignore.case=TRUE)
  names <- unique(tolower(Filter(function(w) nchar(w)>=3L,strsplit(base,"[^[:alpha:]]+")[[1L]])))
  max_year <- .p00_max_year()
  iso <- regmatches(base,regexpr("(?<![0-9])(?:1[5-9][0-9]{2}|20[0-9]{2})-(?:0[1-9]|1[0-2])-(?:0[1-9]|[12][0-9]|3[01])(?![0-9])",base,perl=TRUE))
  date <- ""
  if(length(iso) && !is.na(suppressWarnings(as.Date(iso))) && as.integer(substr(iso,1L,4L))<=max_year) date <- iso
  if(!nzchar(date)) {
    years <- unique(regmatches(base,gregexpr("(?<![0-9])(?:1[5-9][0-9]{2}|20[0-9]{2})(?![0-9])",base,perl=TRUE))[[1L]])
    if(length(years)==1L && as.integer(years)<=max_year) date <- years
  }
  list(names=names,date=date)
}
.p00_filename_author <- function(a,hints) {
  if(!length(a$candidates) || !length(hints$names) || a$role!="author") return(a)
  fam <- function(x) tolower(vapply(x,.p00_slug,character(1L)))
  if(fam(a$author) %in% hints$names) return(a)
  for(cand in a$candidates) {
    k <- which(fam(cand$families) %in% hints$names)
    if(length(k)) return(list(author=cand$families[k[1L]],count=cand$count,evidence=cand$line,role=cand$role,
      confidence="front_matter_name_matching_filename",candidates=a$candidates))
  }
  a
}

# Project Gutenberg title-page block ("Author:", "Original publication:", "Release date:").
# The generic layout rules cut these lines as body text, so read them directly.
# Only the original print year is read. The eBook release date is the year the
# file was made, not when the work appeared, so it is never used as a year.
.p00_gutenberg <- function(lines) {
  txt <- lines$text
  if(!any(grepl("^The Project Gutenberg eBook of ",txt))) return(NULL)
  find <- function(label) grep(paste0("^",label,":[[:space:]]+"),txt,ignore.case=TRUE)[1L]
  rows <- list()
  add <- function(i,text) {
    r <- lines[i,c("text","x","y","right","bottom","size"),drop=FALSE]
    r$text <- text;r$confidence <- 100;r$complex_graphic <- FALSE;r$zone <- "front"
    rows[[length(rows)+1L]] <<- r
  }
  i <- find("Author")
  if(!is.na(i)) {
    name <- .p00_clean(gsub("\\([^)]*\\)|\\[[^]]*\\]","",sub("^Author:[[:space:]]+","",txt[i],ignore.case=TRUE)))
    # Gutenberg sometimes lists "Surname, Given names".
    if(grepl("^[^,;]+,[[:space:]]*[^,;]+$",name)) name <- sub("^([^,]+),[[:space:]]*(.+)$","\\2 \\1",name)
    add(i,paste("Author:",name))
  }
  if(!length(rows)) {
    i <- find("Editor")
    if(!is.na(i)) add(i,paste("Edited by",.p00_clean(gsub("\\([^)]*\\)|\\[[^]]*\\]","",sub("^Editor:[[:space:]]+","",txt[i],ignore.case=TRUE)))))
  }
  i <- find("Original publication")
  if(!is.na(i)) {
    years <- unique(regmatches(txt[i],gregexpr("(?<![0-9])(?:1[5-9][0-9]{2}|20[0-9]{2})(?![0-9])",txt[i],perl=TRUE))[[1L]])
    if(length(years)==1L) add(i,paste("Published",years))
  }
  if(length(rows)) do.call(rbind,rows)
}
.p00_extract <- function(path,max_pages,ocr,language) {
  info <- pdftools::pdf_info(path);n <- min(max_pages,info$pages)
  if(n<1L) stop("PDF has no pages")
  browser_stamps <- character();all <- NULL;native_text <- character();body_seen <- FALSE;methods <- character();scanned <- 0L;corroborated_author <- NULL
  author <- .p00_authors(data.frame());date <- .p00_dates(data.frame())
  for(page in seq_len(n)) {
    one <- tempfile(fileext=".pdf");on.exit(unlink(one),add=TRUE)
    pdftools::pdf_subset(path,pages=page,output=one)
    size <- pdftools::pdf_pagesize(one);W <- size$width[1L];H <- size$height[1L]
    words <- pdftools::pdf_data(one,font_info=TRUE)[[1L]]
    lines <- .p00_lines(words)
    native_text <- c(native_text,lines$text)
    stamp <- lines$text[lines$y<H*.05 & grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4},.*[AP]M",lines$text)]
    browser_stamps <- unique(c(browser_stamps,stamp))
    region <- .p00_regions(lines,H,W,header_only=body_seen)
    selected <- region$lines
    if(!body_seen) {
      gutenberg <- .p00_gutenberg(lines)
      if(!is.null(gutenberg)) selected <- rbind(selected[,names(gutenberg),drop=FALSE],gutenberg)
    }
    # Some ebook publishers place an imprint vertically in the page margin.
    # Reconstruct only tall, rotated margin words; do not scan body paragraphs.
    if(!body_seen && nrow(words)) {
      rotated <- words[words$height>pmax(words$font_size*1.6,words$width*1.3) &
        nchar(words$text)>2L & (words$x<W*.04 | words$x>W*.94),,drop=FALSE]
      if(nrow(rotated)) for(g in unique(round(rotated$x/3))) {
        r <- rotated[round(rotated$x/3)==g,,drop=FALSE];r <- r[order(r$y,decreasing=TRUE),,drop=FALSE]
        imprint <- .p00_clean(paste(r$text,collapse=" "))
        if(grepl("^[12][0-9]{3}.*(press|publisher|publishing)",imprint,ignore.case=TRUE))
          selected <- rbind(selected,data.frame(text=imprint,x=min(r$x),y=min(r$y),right=max(r$x+r$width),
            bottom=max(r$y+r$height),size=median(r$font_size),confidence=100,complex_graphic=FALSE,zone="front"))
      }
    }
    native_author <- .p00_authors(selected);native_date <- .p00_dates(selected)
    native_date_rows <- if(!is.na(native_date$year)) selected[selected$text==native_date$evidence,,drop=FALSE] else selected[FALSE,,drop=FALSE]
    chars <- paste(lines$text,collapse=" ")
    alpha <- nchar(gsub("[^[:alpha:]]","",chars))/max(1L,nchar(gsub("[[:space:]]","",chars)))
    # OCR is local and limited to the same front-matter regions. Image-only or
    # corrupted pages must pass through OCR; missing OCR is a technical failure.
    bad <- !nrow(lines) || nchar(chars)<P00_BAD_TEXT_MIN_CHARS || alpha<P00_BAD_TEXT_MIN_ALPHA_SHARE ||
      nchar(gsub("[^\u0001-\u0008\uFFFD]","",chars))/max(1L,nchar(chars))>P00_BAD_TEXT_MAX_CONTROL_SHARE
    want <- bad || (!nzchar(native_author$author) && !body_seen)
    method <- "native"
    if(want && ocr) {
      o <- .p00_ocr(one,region$cut,body_seen,W,H,language)
      if(!nrow(o) && bad) selected <- lines[FALSE,,drop=FALSE]
      if(nrow(o)) {
        or <- .p00_regions(o,H,W,header_only=body_seen)
        oa <- .p00_authors(or$lines);od <- .p00_dates(or$lines)
        if(bad || (nzchar(oa$author) && !nzchar(native_author$author))) selected <- or$lines
        else if(is.na(native_date$year) && !is.na(od$year)) selected <- rbind(selected,or$lines)
        # Sparse covers can have a valid native date even when the author needs
        # OCR. Retain that date, including its more precise month/day.
        if(nrow(native_date_rows)) selected <- rbind(native_date_rows,selected)
        region$body <- region$body || or$body
        method <- "native+front_matter_OCR"
      }
    } else if(bad) stop("Opening page needs OCR: install the tesseract and png packages (and set ocr=TRUE)")
    if(ocr && !body_seen && !nzchar(.p00_authors(selected)$author)) {
      ids <- .p00_byline_islands(lines,W,H)
      if(length(ids)) {
        b <- c(min(lines$x[ids])-4,min(lines$y[ids])-4,max(lines$right[ids])+4,max(lines$bottom[ids])+4)
        focused <- .p00_ocr(one,region$cut,FALSE,W,H,language,boxes=list(b))
        if(nrow(focused)) {
          focused$zone <- "front"
          fa <- .p00_authors(focused)
          if(!nzchar(fa$author) && grepl("^by ",focused$text[1L],ignore.case=TRUE)) {
            candidate <- .p00_authors(focused,min_confidence=P00_AUTHOR_RERUN_CONFIDENCE)
            first_native <- trimws(strsplit(lines$text[ids[1L]],",",fixed=TRUE)[[1L]][1L])
            native_family <- tail(strsplit(first_native," ",fixed=TRUE)[[1L]],1L)
            if(nzchar(candidate$author) && identical(tolower(.p00_slug(native_family)),tolower(.p00_slug(candidate$author)))) {
              fa <- candidate;fa$confidence <- "native_OCR_surname_agreement"
              corroborated_author <- fa
            }
          }
          if(nzchar(fa$author)) {
            # Replace only the damaged byline block, retaining other metadata.
            selected <- selected[!(selected$y>=b[2L] & selected$y<=b[4L] &
              selected$x>=b[1L] & selected$x<=b[3L]),,drop=FALSE]
            selected <- rbind(selected,focused);selected <- selected[order(selected$y,selected$x),,drop=FALSE]
            method <- paste0(method,"+byline_crop_OCR")
          }
        }
      }
    }
    selected$page <- rep(page,nrow(selected));selected$header_only <- rep(body_seen,nrow(selected))
    all <- rbind(all,selected);methods <- c(methods,method);scanned <- page
    if(!nzchar(author$author)) author <- .p00_authors(all)
    date <- .p00_dates(all)
    if(!nzchar(author$author) && !is.null(corroborated_author)) author <- corroborated_author
    body_seen <- body_seen || region$body
    # Need no later page once the requested bibliographic fields are available.
    identifiers <- .p00_identifiers(all)
    has_identifier <- length(identifiers$doi)+length(identifiers$isbn)+length(identifiers$url)+length(identifiers$report_number)>0L
    if(nzchar(author$author) && !is.na(date$year) && (body_seen || has_identifier)) break
  }
  # Title is an audit/tie-break clue, never substituted for a person.
  title <- ""
  if(nrow(all)) {
    title_lines <- all[nchar(all$text)>8L & !grepl("^(by |copyright|\u00a9|https?://)|[0-9]{4}",all$text,ignore.case=TRUE),,drop=FALSE]
    if(nrow(title_lines)) title <- title_lines$text[which.max(title_lines$size)]
    explicit_title <- all$text[all$zone=="document_title"]
    if(length(explicit_title)) title <- explicit_title[1L]
  }
  list(author=author,date=date,title=title,pages=scanned,method=paste(unique(methods),collapse=";"),
       identifiers=.p00_with_native_codes(.p00_identifiers(all),native_text),date_fields=.p00_date_fields(all,date),
       browser_print_timestamp=paste(browser_stamps,collapse=" | "),
       layout_note=if(any(all$complex_graphic) && !nzchar(author$author)) "Dense graphic: authorship not established" else "",
       stopped_at_body=body_seen,metadata_chars=sum(nchar(all$text)),status="extracted")
}
.p00_assign <- function(df) {
  # Complete the entire batch before assigning suffixes; traversal order cannot
  # determine publication order. Month intervals are topologically ordered.
  author <- ifelse(nzchar(df$first_author),vapply(df$first_author,.p00_slug,character(1L)),"missingauthor")
  year <- ifelse(is.na(df$publication_year),"nd",as.character(df$publication_year))
  base <- paste0(author,ifelse(df$author_count>1L,"_et_al_","_"),year)
  groups <- paste(tolower(author),year,sep="|")
  df$new_filename <- paste0(base,".pdf");df$chronology_note <- "single_item"
  for(g in unique(groups)) {
    ids <- which(groups==g & df$status!="error")
    if(!length(ids)) next
    # Identical bytes are one publication item, regardless of folder duplication.
    reps <- ids[!duplicated(df$source_md5[ids])]
    if(length(reps)<2L) next
    month <- df$publication_month[reps];ends <- df$publication_month_end[reps];day <- df$publication_day[reps]
    # Known months before unknown; dates within the same known month use days.
    stable <- paste(tolower(df$title[reps]),df$source_md5[reps],sep="|")
    remaining <- seq_along(reps);ordered <- integer()
    precedes <- function(a,b) {
      if(is.na(month[a]) || is.na(month[b])) return(FALSE)
      if(ends[a]<month[b]) return(TRUE)
      !is.na(day[a]) && !is.na(day[b]) && month[a]==ends[a] && month[b]==ends[b] && month[a]==month[b] && day[a]<day[b]
    }
    while(length(remaining)) {
      available <- remaining[vapply(remaining,function(b) !any(vapply(setdiff(remaining,b),function(a) precedes(a,b),logical(1L))),logical(1L))]
      choose <- available[order(is.na(month[available]),stable[available],method="radix")][1L]
      ordered <- c(ordered,choose);remaining <- setdiff(remaining,choose)
    }
    verified <- all(!is.na(month))
    if(verified && length(ordered)>1L) verified <- all(vapply(seq_len(length(ordered)-1L),function(k) precedes(ordered[k],ordered[k+1L]),logical(1L)))
    note <- if(verified) "publication_date_order" else "partial_or_unknown_date; stable_title_checksum_tiebreak"
    for(k in seq_along(ordered)) {
      rep <- reps[ordered[k]];members <- ids[df$source_md5[ids]==df$source_md5[rep]]
      df$new_filename[members] <- paste0(base[members],.p00_suffix(k),".pdf")
      df$chronology_note[members] <- note
    }
  }
  # Exact duplicates in the same destination folder still need distinct paths.
  keys <- tolower(file.path(dirname(df$source_relative),df$new_filename))
  for(k in unique(keys)) {
    ids <- which(keys==k & df$status!="error")
    if(length(ids)>1L) {
      ids <- ids[order(df$source_relative[ids],method="radix")]
      for(j in 2:length(ids)) df$new_filename[ids[j]] <- sub("\\.pdf$",paste0("_copy",j,".pdf"),df$new_filename[ids[j]])
    }
  }
  df$new_filename[df$status=="error"] <- ""
  df
}

#' Prepare the PDFs of a corpus: author and year file names
#'
#' Reads the first pages of each PDF (OCR when a page has no text layer),
#' finds the author and year, and renames the files `Author_Year.pdf`, or copies
#' them under those names. Optional local bibliography files (RIS, BibTeX or
#' CSV) supply or confirm the records. Every file is verified against its
#' checksum and an audit CSV is written. No network requests are made.
#'
#' `operation = "copy"` (the default) leaves the originals untouched and writes
#' the renamed copies to `output_dir`; `operation = "rename"` renames the files in
#' `input_dir` itself.
#'
#' @param input_dir Folder of PDFs (searched recursively).
#' @param operation `"rename"` the files in place, or `"copy"` them to `output_dir`.
#' @param dry_run When `TRUE`, scan and write the audit but change no file.
#' @param max_front_pages Number of pages read from the front of each PDF.
#' @param ocr Whether to OCR pages without a text layer, and to look for a missing author in the page image
#'   (needs the tesseract and png packages; [run_pipeline()] turns it off when they are not installed).
#' @param language Tesseract language code.
#' @param refresh Rebuild an existing intake instead of resuming it.
#' @param output_dir Folder for the copies; default `<input_dir>_named_v2`.
#' @param audit_dir Folder for the audit files; default `<input_dir>_intake_v2`. Must be outside `input_dir`.
#' @param bibliography Character vector of local `.csv`, `.ris` or `.bib` files.
#' @param date_policy `"print_preferred"` or `"online_preferred"`.
#' @return A data frame with one row per PDF (status, source, destination and review flags), invisibly.
#' @examples
#' \donttest{
#' # Needs real PDFs; the example corpus ships with the package.
#' src <- system.file("extdata", package = "CoRRpus")
#' work <- file.path(tempdir(), "intake_example")
#' dir.create(work)
#' file.copy(list.files(src, "[.]pdf$", full.names = TRUE)[1:2], work)
#' res <- run_intake(work, operation = "copy", ocr = FALSE, dry_run = TRUE,
#'                   audit_dir = file.path(tempdir(), "intake_audit"))
#' unlink(c(work, file.path(tempdir(), "intake_audit")), recursive = TRUE)
#' }
#' @export
run_intake <- function(input_dir, operation=c("copy","rename"), dry_run=FALSE,
                        max_front_pages=3L, ocr=TRUE, language="eng", refresh=FALSE,
                        output_dir=NULL, audit_dir=NULL, bibliography=NULL,
                        date_policy=c("print_preferred","online_preferred")) {
  operation <- match.arg(operation)
  date_policy <- match.arg(date_policy)
  catalog <- if(length(bibliography)) pipeline_00_read_bibliography(bibliography) else list()
  need <- c("pdftools",if(ocr) c("tesseract","png"))
  missing <- need[!vapply(need,requireNamespace,logical(1L),quietly=TRUE)]
  if(length(missing)) stop("Install R packages first: ",paste(missing,collapse=", "))
  if(length(max_front_pages)!=1L || is.na(max_front_pages) || max_front_pages<1L || max_front_pages!=floor(max_front_pages)) stop("max_front_pages must be a positive integer")
  input_dir <- normalizePath(path.expand(input_dir),winslash="/",mustWork=TRUE)
  if(!dir.exists(input_dir)) stop("input_dir must be an extracted PDF folder")
  if(is.null(audit_dir)) audit_dir <- paste0(input_dir,"_intake_v2")
  if(is.null(output_dir)) output_dir <- paste0(input_dir,"_named_v2")
  dir.create(path.expand(audit_dir),recursive=TRUE,showWarnings=FALSE)
  audit_dir <- normalizePath(path.expand(audit_dir),winslash="/",mustWork=TRUE)
  if(audit_dir==input_dir || startsWith(audit_dir,paste0(input_dir,"/"))) stop("audit_dir must be outside input_dir")
  lock <- file.path(audit_dir,".Pipeline_00_lock")
  if(!dir.create(lock,showWarnings=FALSE)) stop("Another run or stale lock: ",lock,". Remove only when no run is active.")
  on.exit(unlink(lock,recursive=TRUE),add=TRUE)
  files <- sort(list.files(input_dir,"\\.pdf$",recursive=TRUE,full.names=TRUE,ignore.case=TRUE))
  if(!length(files)) stop("No PDFs found")
  resolved <- normalizePath(files,winslash="/",mustWork=TRUE)
  if(any(!startsWith(resolved,paste0(input_dir,"/")))) stop("A source resolves outside input_dir")
  if(anyDuplicated(resolved)) stop("Duplicate/symlink source paths")
  cachefile <- file.path(audit_dir,"Pipeline_00_cache.rds")
  cache <- if(file.exists(cachefile) && !refresh) tryCatch(readRDS(cachefile),error=function(e) list()) else list()
  signature <- paste("4.1.0",max_front_pages,ocr,language,sep="|")
  if(!identical(cache$signature,signature)) cache <- list(signature=signature,records=list())
  rows <- vector("list",length(files))
  for(i in seq_along(files)) {
    rel <- substring(files[i],nchar(input_dir)+2L);md5 <- unname(tools::md5sum(files[i]))
    message(sprintf("[%d/%d] %s",i,length(files),rel))
    e <- cache$records[[md5]]
    if(is.null(e)) {
      e <- tryCatch(.p00_extract(files[i],max_front_pages,ocr,language),error=function(err) list(status="error",error=conditionMessage(err)))
      if(e$status!="error") cache$records[[md5]] <- e
      tmp <- tempfile(tmpdir=audit_dir);saveRDS(cache,tmp)
      if(!file.copy(tmp,cachefile,overwrite=TRUE)) stop("Cannot save extraction checkpoint")
      unlink(tmp)
    }
    if(e$status=="error") {
      e$identifiers <- .p00_identifiers(data.frame());e$date_fields <- .p00_date_fields(data.frame(),.p00_dates(data.frame()))
      e$browser_print_timestamp <- ""
    }
    e <- .p00_enrich(e,catalog,date_policy)
    hints <- .p00_filename_hints(rel)
    if(e$status!="error") {
      e$author <- .p00_filename_author(e$author,hints)
      if(is.na(e$date$year) && nzchar(hints$date)) {e$date <- .p00_from_iso(hints$date,"filename_date");e$naming_date_type <- "filename_date"}
    }
    if(e$status=="error") {
      a <- list(author="",count=0L,evidence="",role="",confidence="extraction_error")
      d <- .p00_dates(data.frame());title <- "";pages <- NA_integer_;method <- "";note <- e$error
    } else {
      a <- e$author;d <- e$date;title <- e$title;pages <- e$pages;method <- e$method;note <- e$layout_note
      if(is.null(note)) note <- ""
      if(d$conflict) note <- "Conflicting publication years in front matter; selected highest-priority first-listed date"
      if(d$source=="copyright_proxy") note <- paste(note,"Copyright year used as an explicitly logged proxy")
      if(a$role=="editor") note <- paste(note,"First listed editor used as naming attribution; not an author claim")
      if(a$role %in% c("host","speaker","signatory","source_organization","issuing_organization"))
        note <- paste(note,"Naming attribution role:",a$role)
      if(d$source=="source_url_date_proxy") note <- paste(note,"Year/month inferred from canonical source URL; not independently verified publication date")
      if(d$source=="filename_date") note <- paste(note,"Date taken from the file name; the front matter printed no publication date")
    }
    note <- trimws(paste(note,e$catalog_note))
    rows[[i]] <- data.frame(source_relative=rel,source_md5=md5,first_author=a$author,author_count=a$count,
      contributor_role=a$role,author_basis=a$confidence,publication_year=d$year,publication_month=d$month,
      publication_month_end=d$month_end,publication_day=d$day,date_precision=d$precision,date_source=d$source,
      title=title,author_evidence=a$evidence,date_evidence=d$evidence,pages_inspected=pages,
      extraction=method,status=e$status,note=trimws(note),
      doi=paste(e$identifiers$doi,collapse=" | "),isbn=paste(e$identifiers$isbn,collapse=" | "),
      source_url=paste(e$identifiers$url,collapse=" | "),report_number=paste(e$identifiers$report_number,collapse=" | "),
      edition=e$identifiers$edition,chapter_number=e$identifiers$chapter,
      parent_title=e$parent_title,parent_authors=e$parent_authors,parent_editors=e$parent_editors,parent_isbn=e$parent_isbn,
      publication_print=e$date_fields$publication_print,publication_online=e$date_fields$publication_online,
      publication_other=e$date_fields$publication_other,accepted_date=e$date_fields$accepted_date,
      received_date=e$date_fields$received_date,accessed_date=e$date_fields$accessed_date,downloaded_date=e$date_fields$downloaded_date,
      browser_print_timestamp=e$browser_print_timestamp,naming_date_type=e$naming_date_type,date_policy=date_policy,
      catalog_status=e$catalog_status,catalog_id=e$catalog_id,catalog_source=e$catalog_source,
      needs_review=e$status=="error" || !nzchar(a$author) || (is.na(d$year) && d$source!="local_bibliography_undated") ||
        a$role!="author" || d$source %in% c("copyright_proxy","source_url_date_proxy","filename_date") || isTRUE(d$conflict) ||
        nzchar(e$catalog_note) || grepl("conflict|ambiguous",e$catalog_status),
      stringsAsFactors=FALSE)
  }
  df <- .p00_assign(do.call(rbind,rows))
  df$needs_review <- df$needs_review | grepl("partial_or_unknown",df$chronology_note)
  df$source <- file.path(input_dir,df$source_relative)
  if(operation=="copy") {
    dir.create(path.expand(output_dir),recursive=TRUE,showWarnings=FALSE)
    targetroot <- normalizePath(path.expand(output_dir),winslash="/",mustWork=TRUE)
    if(targetroot==input_dir || startsWith(targetroot,paste0(input_dir,"/"))) stop("output_dir must be outside input_dir")
  } else targetroot <- input_dir
  relative_parent <- dirname(df$source_relative)
  destination_parent <- ifelse(relative_parent==".",targetroot,file.path(targetroot,relative_parent))
  df$destination <- ifelse(nzchar(df$new_filename),file.path(destination_parent,df$new_filename),"")
  df$result <- ifelse(df$status=="error","unchanged_extraction_error",if(dry_run) "dry_run" else "pending")
  audit <- file.path(audit_dir,"Pipeline_00_results.csv")
  .p00_csv(df,audit)
  manifest_fields <- c("source_relative","source_md5","doi","isbn","source_url","report_number","edition","chapter_number",
    "parent_title","parent_authors","parent_editors","parent_isbn","publication_print","publication_online","publication_other",
    "accepted_date","received_date","accessed_date","downloaded_date","browser_print_timestamp","catalog_status","catalog_source")
  .p00_csv(df[,manifest_fields,drop=FALSE],file.path(audit_dir,"Pipeline_00_intake.csv"))
  if(dry_run) {message("Dry run saved: ",audit);return(invisible(df))}
  good <- which(df$status!="error")
  if(anyDuplicated(tolower(df$destination[good]))) stop("Destination collision; see audit CSV")
  moving <- good[df$source[good]!=df$destination[good]]
  unchanged <- setdiff(good,moving);df$result[unchanged] <- "already_named"
  # Preflight every destination; permit in-batch rename cycles only because all
  # files are staged before ANY original path is removed.
  for(i in good) {
    if(!identical(unname(tools::md5sum(df$source[i])),df$source_md5[i])) stop("Source changed: ",df$source[i])
    dst <- df$destination[i]
    neighbors <- list.files(dirname(dst),all.files=TRUE,no..=TRUE,full.names=TRUE)
    collision <- neighbors[tolower(basename(neighbors))==tolower(basename(dst))]
    if(length(collision)) {
      allowed <- operation=="rename" && all(collision %in% df$source[good])
      if(!allowed) {
        same <- length(collision)==1L && collision==dst && identical(unname(tools::md5sum(dst)),df$source_md5[i])
        if(same && operation=="copy") {df$result[i] <- "already_present";moving <- setdiff(moving,i)}
        else stop("Existing destination would be overwritten: ",dst)
      }
    }
  }
  run_dir <- tempfile(paste0("run_",format(Sys.time(),"%Y%m%d_%H%M%S"),"_"),tmpdir=audit_dir)
  dir.create(run_dir)
  journal <- file.path(run_dir,"transaction.csv")
  df$backup <- "";df$stage <- ""
  .p00_csv(df,journal)
  removed <- integer();written <- integer();committed <- FALSE
  # On an ordinary R error, restore original paths before releasing the lock.
  # Power loss cannot run on.exit; the persistent journal and backups remain.
  on.exit({
    if(!committed && (length(removed) || length(written))) {
      for(j in rev(written)) {
        dst <- df$destination[j]
        if(file.exists(dst) && identical(unname(tools::md5sum(dst)),df$source_md5[j])) unlink(dst)
      }
      for(j in removed) {
        src <- df$source[j]
        if(!file.exists(src)) file.copy(df$backup[j],src,overwrite=FALSE,copy.date=TRUE)
        if(!file.exists(src) || !identical(unname(tools::md5sum(src)),df$source_md5[j]))
          warning("Automatic restore incomplete; verified backup: ",df$backup[j])
      }
      df$result[moving] <- "rolled_back_after_error"
      try(.p00_csv(df,journal),silent=TRUE)
      try(.p00_csv(df,audit),silent=TRUE)
    }
  },add=TRUE,after=FALSE)
  # Stage and verify the complete batch, preserving original paths for recovery.
  for(i in moving) {
    backup <- file.path(audit_dir,"backups",df$source_md5[i],df$source_relative[i])
    dir.create(dirname(backup),recursive=TRUE,showWarnings=FALSE)
    if(!file.exists(backup) && !file.copy(df$source[i],backup,overwrite=FALSE,copy.date=TRUE)) stop("Backup failed: ",backup)
    if(!identical(unname(tools::md5sum(backup)),df$source_md5[i])) stop("Backup checksum mismatch")
    stage <- file.path(run_dir,paste0(i,".pdf"))
    if(!file.copy(df$source[i],stage,overwrite=FALSE,copy.date=TRUE) || !identical(unname(tools::md5sum(stage)),df$source_md5[i])) stop("Staging failed")
    df$backup[i] <- backup;df$stage[i] <- stage;df$result[i] <- "staged"
    .p00_csv(df,journal)
  }
  if(operation=="rename") {
    for(i in moving) if(!identical(unname(tools::md5sum(df$source[i])),df$source_md5[i])) stop("Source changed before rename")
    for(i in moving) {
      if(unlink(df$source[i])!=0L) stop("Cannot remove original; use transaction journal: ",journal)
      removed <- c(removed,i)
      df$result[i] <- "source_removed";.p00_csv(df,journal)
    }
  }
  for(i in moving) {
    dst <- df$destination[i];dir.create(dirname(dst),recursive=TRUE,showWarnings=FALSE)
    if(file.exists(dst) || !file.copy(df$stage[i],dst,overwrite=FALSE,copy.date=TRUE)) stop("Destination write failed; verified backups and transaction journal: ",journal)
    written <- c(written,i)
    if(!identical(unname(tools::md5sum(dst)),df$source_md5[i])) stop("Destination checksum mismatch; see ",journal)
    df$result[i] <- if(operation=="rename") "renamed" else "copied"
    .p00_csv(df,journal)
  }
  .p00_csv(df,audit)
  committed <- TRUE
  unlink(df$stage[nzchar(df$stage)])
  message("Finished: ",sum(df$result %in% c("renamed","copied"))," changed; ",
          sum(df$result %in% c("already_named","already_present"))," already named/present; ",
          sum(df$status=="error")," extraction errors.\nAudit: ",audit)
  message("Missing-author labels: ",sum(!nzchar(df$first_author)&df$status!="error"),
          "; nd labels: ",sum(is.na(df$publication_year)&df$status!="error"),
          ". These mean not identified within the limited front-matter scan.")
  invisible(df)
}

# Evaluation is deliberately separate from extraction and never changes filenames.
# reference: source_md5 (or source_relative), correct_filename, optional set.
# set can be development or held_out; never label this development corpus held_out.
pipeline_00_evaluate <- function(results,reference) {
  if(is.character(results)) results <- utils::read.csv(results,stringsAsFactors=FALSE)
  if(is.character(reference)) reference <- utils::read.csv(reference,stringsAsFactors=FALSE)
  if(!is.data.frame(results) || !is.data.frame(reference) || !"correct_filename" %in% names(reference))
    stop("Supply result and reference data frames/CSV paths; reference needs correct_filename")
  key <- if("source_md5" %in% names(results) && "source_md5" %in% names(reference)) "source_md5" else "source_relative"
  if(!key %in% names(results) || !key %in% names(reference) || !"new_filename" %in% names(results))
    stop("Results and reference require a shared stable document identifier")
  if(anyNA(reference[[key]]) || any(!nzchar(reference[[key]])) || anyDuplicated(reference[[key]]) || anyDuplicated(results[[key]]))
    stop("Evaluation requires one row per distinct, nonmissing document identifier")
  if(anyNA(reference$correct_filename) || any(!nzchar(reference$correct_filename))) stop("Reference answers must be complete")
  if(!"set" %in% names(reference)) reference$set <- "development"
  if(anyNA(reference$set) || any(!reference$set %in% c("development","held_out"))) stop("set must be development or held_out")
  i <- match(reference[[key]],results[[key]])
  predicted <- results$new_filename[i]
  correct <- !is.na(i) & !is.na(predicted) & predicted==reference$correct_filename
  confident <- rep(FALSE,nrow(reference))
  if("needs_review" %in% names(results)) confident <- !is.na(i) & !is.na(results$needs_review[i]) & !results$needs_review[i]
  detail <- data.frame(item=reference[[key]],proposed=predicted,correct=reference$correct_filename,
    set=reference$set,present=!is.na(i),exact_match=correct,confident_wrong=confident & !correct)
  summary <- do.call(rbind,lapply(unique(detail$set),function(s) {
    d<-detail[detail$set==s,,drop=FALSE]
    data.frame(set=s,documents=nrow(d),processed=sum(d$present),exact=sum(d$exact_match),
      exact_percent=round(100*mean(d$exact_match),1),confident_wrong=sum(d$confident_wrong))
  }))
  list(summary=summary,comparison=detail)
}
