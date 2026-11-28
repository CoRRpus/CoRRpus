# Intake regression suite: invented documents and source records; no network, reviewed-answer table or user PDFs.
run_tests <- function() {
  root<-tempfile('pipeline00-tests-');dir.create(root)
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  assert_error<-function(expr) stopifnot(inherits(try(force(expr),silent=TRUE),'try-error'))
  record<-function(...) {
    r<-.p00_empty_record();v<-list(...);for(k in names(v)) r[[k]]<-v[[k]]
    .p00_validate_record(r)
  }
  lines<-function(text,size=12,y=seq_along(text)*22,zone='front')
    data.frame(text=text,x=30,y=y,right=550,bottom=y+12,size=size,confidence=100,
      complex_graphic=FALSE,zone=zone,page=1L,header_only=FALSE,stringsAsFactors=FALSE)
  evidence<-function(text,title='Unseen Methods for Decision Studies',author='',count=0L,dates=NULL) {
    l<-rbind(lines(title,24,20),lines(text,12,60+seq_along(text)*22))
    a<-.p00_authors(data.frame());a$author<-author;a$count<-count;if(nzchar(author)) a$role<-'author'
    d<-.p00_dates(l)
    list(status='extracted',author=a,date=d,title=title,identifiers=.p00_identifiers(l),
      date_fields=if(is.null(dates)) .p00_date_fields(l,d) else dates,
      layout_note='',pages=1L,method='synthetic',browser_print_timestamp='')
  }
  # Identifier normalization and ISBN check digits; no year from DOI suffixes.
  stopifnot(.p00_doi('https://doi.org/10.5555/ALPHA.')=='10.5555/alpha',
    .p00_isbn('0-306-40615-2')=='9780306406157',.p00_isbn('9780306406158')=='')
  ids<-.p00_identifiers(lines(c('DOI: 10.5555/alpha','ISBN: 0-306-40615-2','Report No. ABC-7','CHAPTER 4','Second Edition')))
  stopifnot(ids$doi=='10.5555/alpha',ids$isbn=='9780306406157',ids$report_number=='ABC-7',ids$chapter=='4',ids$edition=='2')
  # Project Gutenberg title block: author, original year preferred over release date.
  g<-lines(c('The Project Gutenberg eBook of Invented Tale','This eBook is for the use of anyone.',
    'Title: Invented Tale','Author: Vale, Ada (1850-1910)','Original publication: Nowhere: Press, 1891',
    'Release date: May 2, 2004 [eBook #1999]'))
  gr<-.p00_gutenberg(g);ga<-.p00_authors(gr);gd<-.p00_dates(gr)
  stopifnot(ga$author=='Vale',gd$year==1891L,gd$source=='publication')
  # The eBook release date is not a publication year.
  g2<-.p00_gutenberg(g[g$text!=g$text[5L],]);stopifnot(is.na(.p00_dates(g2)$year))
  # File names: a year or ISO date only as a last resort; a name only to choose among printed candidates.
  stopifnot(.p00_filename_hints('N004_Kranz_1999-01-08.pdf')$date=='1999-01-08',
    .p00_filename_hints('Dracula_1897.pdf')$date=='1897',.p00_filename_hints('Flatland.pdf')$date=='',
    .p00_filename_hints('A_1901_and_1902.pdf')$date=='')
  stopifnot('kranz'%in%.p00_filename_hints('N004_Kranz_1999-01-08.pdf')$names)
  banner<-list(author='Transcript',count=1L,role='author',evidence='ORAL HISTORY TRANSCRIPT',confidence='layout_name_block',
    candidates=list(list(families='Transcript',count=1L,line='ORAL HISTORY TRANSCRIPT',role='author'),
                    list(families='Kraft',count=1L,line='CHRISTOPHER C. KRAFT, JR.',role='author')))
  stopifnot(.p00_filename_author(banner,.p00_filename_hints('N003_Kraft_2008-05-23.pdf'))$author=='Kraft',
    .p00_filename_author(banner,.p00_filename_hints('N003_Smith_2008.pdf'))$author=='Transcript',
    .p00_filename_author(banner,.p00_filename_hints('Transcript_2008.pdf'))$author=='Transcript')
  # A section heading under the byline ("LECTURE III.") is not a second author.
  lec<-rbind(lines('Chemical History of a Candle, Lecture III',24,20),
             lines(c('Michael Faraday','LECTURE III.'),12,c(60,82)))
  fa<-.p00_authors(lec);stopifnot(fa$author=='Faraday',fa$count==1L)
  stopifnot(is.null(.p00_person('LECTURE VI.')),is.null(.p00_person('CANTO II')))
  stopifnot(is.null(.p00_gutenberg(lines('Title: Not Gutenberg'))))
  # RIS ordered author lists, continuation lines, date precision and ISSN rejection.
  ris<-file.path(root,'sources.ris')
  writeLines(c('TY  - JOUR','ID  - journal-alpha','TI  - Unseen Methods for',
    '      Decision Studies','AU  - Vale, Ada','AU  - Osei, Ben',
    'DO  - 10.5555/alpha','Y1  - 2018/03/15/','SN  - 1234-5678','ER  -'),ris)
  rr<-pipeline_00_read_bibliography(ris)[[1L]]
  stopifnot(rr$authors=='Vale, Ada | Osei, Ben',rr$publication_other=='2018-03-15',rr$isbn=='')
  writeLines(c('TY  - JOUR','TI  - Broken record'),file.path(root,'bad.ris'))
  assert_error(pipeline_00_read_bibliography(file.path(root,'bad.ris')))
  writeLines(c('TY  - JOUR','TI  - Date precision','DA  - 2018/03/15/','PY  - 2018','ER  -'),file.path(root,'dates.ris'))
  stopifnot(pipeline_00_read_bibliography(file.path(root,'dates.ris'))[[1L]]$publication_other=='2018-03-15')
  writeLines(c('TY  - JOUR','TI  - Date conflict','DA  - 2018/03/15/','PY  - 2019','ER  -'),file.path(root,'dates.ris'))
  assert_error(pipeline_00_read_bibliography(file.path(root,'dates.ris')))
  # BibTeX macros, nested braces, corporate names, multiple authors and parent links.
  bib<-file.path(root,'books.bib')
  writeLines(c('@string{stem = "Systems"}',
    '@book{parent, title = {Deep } # stem, editor = {Beck, Irene}, isbn = {0-306-40615-2}, edition = {2}, year = {2019}}',
    '@incollection{child, title = {Unseen {Chapter} Methods}, author = {Vega, Nora and {Research and Development Council}},',
    'doi = {10.5555/chapter}, crossref = {parent}, booktitle = {Deep Systems}, isbn = {9780306406157}, chapter = {4}}'),bib)
  br<-pipeline_00_read_bibliography(bib)
  stopifnot(length(br)==2L,br[[1L]]$title=='Deep Systems',br[[2L]]$title=='Unseen Chapter Methods',
    br[[2L]]$parent_id=='parent',.p00_catalog_author(br[[2L]]$authors)$count==2L)
  # Complete publication dates are separate from acceptance and access.
  r<-record(id='alpha',type='article',title='Unseen Methods for Decision Studies',authors='Vale, Ada | Osei, Ben',
    doi='10.5555/alpha',publication_print='2018-03-15',publication_online='2017-11-07',
    accepted_date='2005-03-12',downloaded_date='2026-01-04')
  e<-evidence(c('DOI: 10.5555/alpha','Accepted 12 March 2005'))
  a<-.p00_enrich(e,list(r),'print_preferred');b<-.p00_enrich(e,list(r),'online_preferred')
  stopifnot(a$author$author=='Vale',a$author$count==2L,a$date$year==2018L,a$date$month==3L,a$date$day==15L,
    b$date$year==2017L,b$date$month==11L,a$date_fields$accepted_date=='2005-03-12',
    a$date_fields$downloaded_date=='2026-01-04')
  # Accept/download dates cannot become publication dates even in a matched record.
  nodate<-r;nodate$publication_print<-'';nodate$publication_online<-''
  stopifnot(is.na(.p00_enrich(e,list(nodate),'print_preferred')$date$year))
  # Adversarial matches: title, author, edition and ambiguity checks.
  wrong<-r;wrong$title<-'Another Completely Different Work'
  stopifnot(.p00_enrich(e,list(wrong),'print_preferred')$catalog_status=='identifier_title_conflict')
  other<-r;other$id<-'other'
  stopifnot(.p00_enrich(e,list(r,other),'print_preferred')$catalog_status=='ambiguous_records')
  author_conflict<-e;author_conflict$author$author<-'Rivera';author_conflict$author$role<-'author'
  stopifnot(.p00_enrich(author_conflict,list(r),'print_preferred')$catalog_status=='author_conflict')
  edition_conflict<-e;edition_conflict$identifiers$edition<-'2';wrong<-r;wrong$edition<-'3'
  stopifnot(.p00_enrich(edition_conflict,list(wrong),'print_preferred')$catalog_status=='edition_conflict')
  # A cited work in the footer cannot supply a matching document title.
  footer<-rbind(lines('Another Completely Different Work',24),
    lines(c('Unseen Methods for Decision Studies','DOI: 10.5555/alpha'),10,c(710,730),'footer'))
  f<-e;f$identifiers<-.p00_identifiers(footer)
  stopifnot(.p00_enrich(f,list(r),'print_preferred')$catalog_status=='identifier_title_conflict')
  # Chapter matches outrank parent ISBN matches; authors and editors stay separate.
  child<-evidence(c('DOI: 10.5555/chapter','ISBN: 9780306406157','CHAPTER 4','Second Edition','Deep Systems'),
    title='Unseen Chapter Methods')
  c<-.p00_enrich(child,br,'print_preferred')
  stopifnot(c$catalog_status=='matched',c$author$author=='Vega',c$author$count==2L,
    c$date$year==2019L,c$parent_editors=='Beck, Irene',c$parent_title=='Deep Systems')
  cover_child<-child
  cover_child$identifiers<-.p00_identifiers(rbind(lines('Unseen Chapter Methods',24,20),
    lines('Deep Systems',18,50),lines(c('ISBN: 9780306406157','CHAPTER 4','Second Edition'),12,c(80,110,140))))
  parent_only<-.p00_enrich(cover_child,br[1L],'print_preferred')
  stopifnot(parent_only$catalog_status=='matched_parent',parent_only$author$author=='',parent_only$date$year==2019L)
  bad_parent<-br;bad_parent[[1L]]$isbn<-'9780140328721';bad_parent[[1L]]$edition<-'3'
  stopifnot(is.na(.p00_enrich(child,bad_parent,'print_preferred')$date$year))
  bad_parent<-br;bad_parent[[1L]]$edition<-'3'
  stopifnot(is.na(.p00_enrich(child,bad_parent,'print_preferred')$date$year))
  # Captured source records round-trip; answer tables are explicitly rejected.
  csv<-file.path(root,'capture.csv')
  pipeline_00_save_sources(as.data.frame(r,stringsAsFactors=FALSE),csv)
  stopifnot(pipeline_00_read_bibliography(csv)[[1L]]$doi==r$doi)
  assert_error(pipeline_00_save_sources(data.frame(title='X',actual='Vale_2018'),file.path(root,'answers.csv')))
  # Native PDF extraction and actual copy/rename transactions, using novel papers.
  if(!requireNamespace('pdftools',quietly=TRUE)) stop('Install pdftools to run PDF tests')
  input<-file.path(root,'pdfs');dir.create(input)
  make_pdf<-function(path) {
    grDevices::pdf(path,width=8.5,height=11);par(mar=rep(0,4),xaxs='i',yaxs='i');plot.new();plot.window(c(0,1),c(0,1))
    text(.5,.92,'Unseen Methods for Decision Studies',cex=1.8)
    text(.5,.82,'DOI: 10.5555/alpha');text(.5,.75,'Accepted 12 March 2005')
    text(.5,.60,'Abstract');text(.5,.53,'This paragraph belongs to the document body and is outside the intake metadata.',cex=.8)
    grDevices::dev.off()
  }
  make_pdf(file.path(input,'unrelated_1980.pdf'))
  hash<-unname(tools::md5sum(file.path(input,'unrelated_1980.pdf')))
  scan<-run_intake(input,ocr=FALSE,dry_run=TRUE,bibliography=csv,audit_dir=file.path(root,'audit'))
  stopifnot(scan$new_filename=='Vale_et_al_2018.pdf',scan$publication_year==2018L,scan$accepted_date=='2005-03-12',
    scan$catalog_status=='matched',file.exists(file.path(root,'audit','Pipeline_00_intake.csv')))
  # Reusing the extraction cache must still re-evaluate the current bibliography/policy.
  online<-run_intake(input,ocr=FALSE,dry_run=TRUE,bibliography=csv,date_policy='online_preferred',audit_dir=file.path(root,'audit'))
  stopifnot(online$new_filename=='Vale_et_al_2017.pdf')
  no_catalog<-run_intake(input,ocr=FALSE,dry_run=TRUE,audit_dir=file.path(root,'audit'))
  stopifnot(no_catalog$first_author=='',no_catalog$publication_year==1980L,
    no_catalog$date_source=='filename_date',no_catalog$needs_review)
  changed<-r;changed$publication_print<-'2020-05-06'
  csv2<-file.path(root,'changed.csv');pipeline_00_save_sources(as.data.frame(changed),csv2)
  updated<-run_intake(input,ocr=FALSE,dry_run=TRUE,bibliography=csv2,audit_dir=file.path(root,'audit'))
  stopifnot(updated$new_filename=='Vale_et_al_2020.pdf')
  renamed<-run_intake(input,operation='rename',ocr=FALSE,bibliography=csv,audit_dir=file.path(root,'audit'))
  stopifnot(renamed$result=='renamed',unname(tools::md5sum(renamed$destination))==hash)
  again<-run_intake(input,operation='rename',ocr=FALSE,bibliography=csv,audit_dir=file.path(root,'audit'))
  stopifnot(again$result=='already_named')
  # Benchmark reports confidently wrong outputs and separates declared test sets.
  results<-data.frame(source_md5=c('x','y'),new_filename=c('Vale_2018.pdf','Wrong_2000.pdf'),needs_review=c(FALSE,FALSE))
  ref<-data.frame(source_md5=c('x','y'),correct_filename=c('Vale_2018.pdf','Vega_2019.pdf'),set=c('development','held_out'))
  ev<-pipeline_00_evaluate(results,ref)
  stopifnot(ev$summary$exact[1L]==1L,ev$summary$confident_wrong[2L]==1L)
  cat('PASS: identifiers, RIS/BibTeX, source capture, independent date fields, parent/chapter matching, adversarial rejection, cache isolation, PDF rename/checksum/rerun, and evaluation metrics.\n')
}

test_that("the intake suite passes", {
  expect_no_error(utils::capture.output(run_tests()))
})
