# R/16 parses PubMed records in 250-record chunks, by parallel R processes
# for large sets; the records must equal one pass over all articles, with
# progress after each wave, and a failure to start processes falls back to
# the same chunks one after another.
ok<-function(cond,msg){if(!isTRUE(cond))stop("FAIL: ",msg);cat("PASS:",msg,"\n")}
src<-"R/16_download_pubmed_records.R"
for(e in parse(src,keep.source=FALSE))
  if(is.call(e)&&identical(e[[1]],as.name("<-"))&&is.call(e[[3]])&&identical(e[[3]][[1]],as.name("function"))) eval(e,globalenv())
L<-readLines(src,warn=FALSE)
block<-parse(text=paste(L[grep("^# Parsed in chunks of 250",L):grep('^cat\\("PubMed XML parsing mode',L)],collapse="\n"))
article<-function(i) sprintf(paste0('<PubmedArticle><MedlineCitation><PMID>%d</PMID><Article><Journal><Title>Synthetic Journal</Title>',
  '<JournalIssue><PubDate><Year>%d</Year></PubDate></JournalIssue></Journal><ArticleTitle>Synthetic record %d</ArticleTitle>',
  '<Abstract><AbstractText>Abstract %d.</AbstractText></Abstract><AuthorList><Author><LastName>Author%d</LastName><Initials>A</Initials></Author></AuthorList>',
  '<Language>eng</Language></Article></MedlineCitation></PubmedArticle>'),i,2000L+i%%20L,i,i,i)
doc<-xml2::read_xml(paste0("<PubmedArticleSet>",paste(vapply(1:600,article,""),collapse=""),"</PubmedArticleSet>"))
article_nodes<-xml2::xml_find_all(doc,"/PubmedArticleSet/PubmedArticle")
whole<-suppressMessages(capture.output(w<-parse_pubmed_articles_fast(article_nodes)))
run<-function(workers){prog<<-character();srma_report_progress<<-function(p,m){prog<<-c(prog,sprintf("%d|%s",as.integer(round(p)),m));invisible(TRUE)}
  Sys.setenv(SRMA_PUBMED_PARSE_WORKERS=workers);capture.output(eval(block,globalenv()));Sys.unsetenv("SRMA_PUBMED_PARSE_WORKERS");pubmed_records}
par<-run("2")
ok(identical(parse_mode,"parallel (2 processes)"),"600 records with 2 workers are parsed by parallel processes")
ok(identical(par,w),"parallel chunks give exactly the records of one pass")
ok(identical(prog[[1]],"62|Reading PubMed records: 0 of 600")&&identical(tail(prog,1),"95|Reading PubMed records: 600 of 600")&&length(prog)==3L,
  "progress is reported after each wave, ending at 95%")
seqr<-run("1")
ok(identical(parse_mode,"sequential")&&identical(seqr,w)&&length(prog)==4L,"one worker parses the same chunks one after another, with progress per chunk")
real_make<-parallel::makePSOCKcluster
assignInNamespace("makePSOCKcluster",function(...)stop("synthetic start failure"),"parallel")
fb<-run("2")
assignInNamespace("makePSOCKcluster",real_make,"parallel")
ok(identical(parse_mode,"sequential")&&identical(fb,w),"a failure to start processes falls back to the same records")
cat("pubmed_parse_parallel: PASS\n")
