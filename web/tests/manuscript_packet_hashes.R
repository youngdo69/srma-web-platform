# Saved manuscript packets: integrity hashes are reused only for the same
# verified packet file hash; anything else is hashed anew (2026-12-16).
source("web/load.R")
local({
  rm(list=ls(web_c2_hash_memo),envir=web_c2_hash_memo)
  x<-list(source=list(a=1,references=list("r1")),spec=list(s=1))
  y<-list(source=list(a=2,references=list("r2")),spec=list(s=2))
  want<-function(z)list(source=web_c2_hash(z$source),spec=web_c2_hash(z$spec),references=web_c2_hash(z$source$references))
  k<-strrep("a",64)
  stopifnot(identical(web_c2_packet_hashes(x,k),want(x)),length(ls(web_c2_hash_memo))==1L)
  # Same verified file hash: reused (the bytes, hence the packet, are the same).
  stopifnot(identical(web_c2_packet_hashes(y,k),want(x)))
  # Another file hash, or none / malformed: computed from the packet itself.
  stopifnot(identical(web_c2_packet_hashes(y,strrep("b",64)),want(y)),
    identical(web_c2_packet_hashes(y,NULL),want(y)),identical(web_c2_packet_hashes(y,"not-a-sha"),want(y)),
    length(ls(web_c2_hash_memo))==2L)
  # web_c2_context passes the manifest-verified packet hash.
  src<-paste(readLines(file.path(web_root,"web/R/manuscript.R"),warn=FALSE),collapse="\n")
  stopifnot(grepl('web_c2_packet_hashes(x,v$manifest[["config/generated/web_manuscript.json"]])',src,fixed=TRUE))
})
cat("manuscript_packet_hashes: PASS\n")
