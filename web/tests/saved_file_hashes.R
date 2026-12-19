# Saved snapshot files: a hash is reused only while size and modification time
# are unchanged; a change is re-hashed and still fails the manifest (2026-12-16).
source("web/load.R")
local({
  d<-tempfile("saved-");dir.create(d);on.exit({unlink(d,recursive=TRUE);Sys.unsetenv("SRMA_WEB_REHASH_SAVED")},add=TRUE)
  f<-file.path(d,"a.txt");writeLines("one",f)
  first<-web_saved_sha(f)
  stopifnot(identical(first,web_sha(f)),identical(web_saved_sha(f),first))
  # Same size, new content and a new time: re-hashed.
  writeLines("two",f);Sys.setFileTime(f,Sys.time()+5)
  stopifnot(identical(web_saved_sha(f),web_sha(f)),!identical(web_saved_sha(f),first))
  # Different size, time forced back to the cached one: still re-hashed (size differs).
  old<-file.info(f)$mtime;writeLines("three!",f);Sys.setFileTime(f,old)
  stopifnot(identical(web_saved_sha(f),web_sha(f)))
  # Strict mode always re-hashes, even when the stamp matches a stale entry.
  stamp<-paste(file.info(f)$size,format(as.numeric(file.info(f)$mtime),digits=17),sep="|")
  assign(f,list(stamp=stamp,sha="stale"),envir=web_saved_sha_memo)
  stopifnot(identical(web_saved_sha(f),"stale"))
  Sys.setenv(SRMA_WEB_REHASH_SAVED="1")
  stopifnot(identical(web_saved_sha(f),web_sha(f)))
  # The manifest check in web_version_root uses it.
  src<-paste(readLines(file.path(web_root,"web/R/wizard.R"),warn=FALSE),collapse="\n")
  stopifnot(grepl("identical(web_saved_sha(web_inside(file.path(root, p), root)), manifest[[p]])",src,fixed=TRUE))
})
cat("saved_file_hashes: PASS\n")
