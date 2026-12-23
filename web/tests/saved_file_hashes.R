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
  Sys.unsetenv("SRMA_WEB_REHASH_SAVED")
  # Vector form: one call for many files, cached and new mixed, order kept.
  g<-file.path(d,"b.txt");writeLines("bee",g)
  stopifnot(identical(web_saved_sha(c(g,f,g)),c(web_sha(g),"stale",web_sha(g))),identical(web_saved_sha(character()),character()))
  # Saved paths resolve inside the version root; missing or escaping paths are refused.
  dir.create(file.path(d,"sub"));writeLines("c",file.path(d,"sub","c.txt"))
  stopifnot(identical(web_saved_paths(d,c("a.txt","sub/c.txt")),normalizePath(file.path(d,c("a.txt","sub/c.txt")),winslash="/")))
  refused<-function(expr)inherits(tryCatch(expr,error=identity),"error")
  outside<-tempfile("outside-");writeLines("x",outside)
  stopifnot(refused(web_saved_paths(d,"missing.txt")),refused(web_saved_paths(d,file.path("..",basename(outside)))),
    refused(web_saved_paths(file.path(d,"sub"),"../a.txt")))
  # Kept in the data folder: after a restart (empty memo) the saved entry is used
  # without hashing; only this folder's files are written; strict mode ignores it.
  cache<-file.path(d,"cache","saved-file-hashes.rds")
  stamp_g<-paste(file.info(g)$size,format(as.numeric(file.info(g)$mtime),digits=17),sep="|")
  gn<-normalizePath(g,winslash="/");assign(gn,list(stamp=stamp_g,sha="from-cache"),envir=web_saved_sha_memo)
  writeLines("other",outside);assign(normalizePath(outside,winslash="/"),list(stamp="x",sha="y"),envir=web_saved_sha_memo)
  h<-file.path(d,"h.txt");writeLines("new",h)
  stopifnot(identical(web_saved_sha(h,cache),web_sha(h)),file.exists(cache))
  kept<-readRDS(cache);stopifnot(identical(kept[[gn]]$sha,"from-cache"),!normalizePath(outside,winslash="/") %in% names(kept))
  rm(list=ls(web_saved_sha_memo),envir=web_saved_sha_memo);web_saved_sha_state$loaded<-list()
  stopifnot(identical(web_saved_sha(gn,cache),"from-cache"))
  Sys.setenv(SRMA_WEB_REHASH_SAVED="1");stopifnot(identical(web_saved_sha(gn,cache),web_sha(g)));Sys.unsetenv("SRMA_WEB_REHASH_SAVED")
  # A damaged cache file is ignored.
  rm(list=ls(web_saved_sha_memo),envir=web_saved_sha_memo);web_saved_sha_state$loaded<-list()
  writeLines("not an rds",cache);stopifnot(identical(web_saved_sha(gn,cache),web_sha(g)))
  unlink(outside)
  # The manifest check in web_version_root uses both.
  src<-paste(readLines(file.path(web_root,"web/R/wizard.R"),warn=FALSE),collapse="\n")
  stopifnot(grepl("saved <- web_saved_sha(web_saved_paths(root, names(manifest)), web_saved_sha_cache_file(settings))",src,fixed=TRUE))
})
cat("saved_file_hashes: PASS\n")
