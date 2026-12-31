# Free full-text PDFs for reports that have none yet. Finds legally free copies
# through OpenAlex and Europe PMC (public article identifiers only: DOI, PMID),
# downloads each once, and attaches a PDF only when its own text carries the
# report's title plus its DOI or first author. Everything else goes to the
# researcher's upload list with a link. A site that refuses automated downloads
# is never worked around. No AI, no eligibility decision.
web_b2_free_pdf_max_bytes <- 20*1024^2
web_b2_free_pdf_text1 <- function(v) {
  v <- as.character(unlist(v, use.names = FALSE))
  if (!length(v) || is.na(v[[1L]])) "" else trimws(v[[1L]])
}
# Letters and digits only, so line breaks, hyphenation, ligatures and accents
# do not matter when a title is looked up in PDF text.
web_b2_free_pdf_norm <- function(s) {
  s <- stringi::stri_trans_nfkd(enc2utf8(paste(as.character(s), collapse = " ")))
  gsub("[^a-z0-9]", "", tolower(s))
}
web_b2_free_pdf_doi <- function(row) {
  d <- sub("^(https?://(dx[.])?doi[.]org/|doi:[[:space:]]*)", "", web_b2_free_pdf_text1(row$doi), ignore.case = TRUE)
  if (grepl("^10[.][0-9]{4,9}/[^[:space:]\"<>]+$", d)) d else ""
}
web_b2_free_pdf_pmid <- function(row) {
  p <- web_b2_free_pdf_text1(row$pmid)
  if (grepl("^[0-9]{1,9}$", p)) p else ""
}
web_b2_free_pdf_match <- function(text, row) {
  body <- web_b2_free_pdf_norm(text); title <- web_b2_free_pdf_norm(web_b2_free_pdf_text1(row$title))
  if (nchar(title) < 20L || !grepl(title, body, fixed = TRUE)) return("")
  doi <- web_b2_free_pdf_norm(web_b2_free_pdf_doi(row))
  if (nzchar(doi) && grepl(doi, body, fixed = TRUE)) return("title and DOI")
  first <- trimws(strsplit(web_b2_free_pdf_text1(row$authors), ";", fixed = TRUE)[[1L]])
  first <- if (length(first)) web_b2_free_pdf_norm(sub("[, ]+[^ ,]+$", "", first[[1L]])) else ""
  if (nchar(first) >= 3L && grepl(first, body, fixed = TRUE)) "title and first author" else ""
}
web_b2_free_pdf_read <- function(path, pages = 3L) {
  reader <- Sys.getenv("SRMA_PDFTOTEXT", unset = "")
  if (!nzchar(reader)) reader <- unname(Sys.which("pdftotext"))
  if (!nzchar(reader) || !file.exists(reader)) return("")
  out <- tempfile(fileext = ".txt"); on.exit(unlink(out))
  suppressWarnings(system2(reader, shQuote(c("-enc", "UTF-8", "-l", as.character(pages), path, out)),
    stdout = FALSE, stderr = FALSE, timeout = 60))
  if (!file.exists(out)) return("")
  paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}
# Only public https sites: a link found in outside metadata must never reach
# this computer or the local network.
web_b2_free_pdf_url_ok <- function(url, resolve = function(h) curl::nslookup(h, multiple = TRUE, error = FALSE)) {
  if (length(url) != 1L || is.na(url) || !grepl("^https://[^/?#@[:space:]]+([/?#][^[:space:]]*)?$", url)) return(FALSE)
  host <- sub("^https://([^/?#]+).*$", "\\1", url)
  if (grepl(":", host, fixed = TRUE) && !grepl(":443$", host)) return(FALSE)
  host <- tolower(sub(":443$", "", host))
  if (!grepl("^[a-z0-9.-]+[.][a-z][a-z0-9-]+$", host)) return(FALSE)
  ip <- tryCatch(resolve(host), error = function(e) NULL)
  length(ip) > 0L && !any(grepl(paste0("^(0|10|127)[.]|^169[.]254[.]|^192[.]168[.]|^172[.](1[6-9]|2[0-9]|3[01])[.]|",
    "^100[.](6[4-9]|[7-9][0-9]|1[01][0-9]|12[0-7])[.]|^(22[4-9]|2[3-5][0-9])[.]|^::|^f[cdef]"), tolower(ip)))
}
# One polite request; every redirect target is checked like the first address.
web_b2_free_pdf_get <- function(url, path, seconds = 40L) {
  h <- curl::new_handle()
  for (hop in seq_len(8L)) {
    if (!web_b2_free_pdf_url_ok(url)) return(list(status = 0L, url = url, error = "address not allowed"))
    curl::handle_setopt(h, followlocation = FALSE, timeout = seconds, connecttimeout = 15L, cookiefile = "",
      maxfilesize_large = web_b2_free_pdf_max_bytes, useragent = "SRMA-Toolkit/1.0")
    r <- tryCatch(curl::curl_fetch_disk(url, path, handle = h), error = identity)
    if (inherits(r, "error")) return(list(status = 0L, url = url, error = "no answer"))
    if (!r$status_code %in% c(301L, 302L, 303L, 307L, 308L)) return(list(status = r$status_code, url = url, error = ""))
    to <- curl::parse_headers_list(r$headers)$location
    if (is.null(to)) return(list(status = r$status_code, url = url, error = "redirect without address"))
    url <- sub("#.*$", "", sub("^http://", "https://", xml2::url_absolute(to, url)))
  }
  list(status = 0L, url = url, error = "too many redirects")
}
web_b2_free_pdf_is_pdf <- function(path) {
  n <- file.info(path)$size
  is.finite(n) && n > 1024 && n <= web_b2_free_pdf_max_bytes && identical(readBin(path, "raw", 5L), charToRaw("%PDF-"))
}
# Free copies known for one report. `complete` is FALSE when an index did not
# answer, so "no free copy" is never claimed after a failed lookup.
web_b2_free_pdf_lookup <- function(row, get) {
  doi <- web_b2_free_pdf_doi(row); pmid <- web_b2_free_pdf_pmid(row)
  links <- list(); answered <- 0L; asked <- 0L
  add <- function(url, version, license, kind) {
    url <- web_b2_free_pdf_text1(url)
    if (grepl("^https?://", url)) links[[length(links) + 1L]] <<- list(url = sub("^http://", "https://", url),
      version = web_b2_free_pdf_text1(version), license = web_b2_free_pdf_text1(license), kind = kind)
  }
  ask <- function(url) {
    f <- tempfile(); on.exit(unlink(f)); asked <<- asked + 1L
    r <- get(url, f)
    if (identical(as.integer(r$status), 404L)) { answered <<- answered + 1L; return(NULL) }
    z <- if (identical(as.integer(r$status), 200L)) tryCatch(jsonlite::read_json(f, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(z)) answered <<- answered + 1L
    z
  }
  if (nzchar(doi) || nzchar(pmid)) {
    q <- if (nzchar(pmid)) paste0("EXT_ID:", pmid, " AND SRC:MED") else paste0("DOI:\"", doi, "\"")
    e <- ask(paste0("https://www.ebi.ac.uk/europepmc/webservices/rest/search?format=json&resultType=core&pageSize=1&query=",
      utils::URLencode(q, reserved = TRUE)))
    hit <- e$resultList$result; hit <- if (length(hit)) hit[[1L]] else list()
    pmc <- web_b2_free_pdf_text1(hit$pmcid)
    if (grepl("^PMC[0-9]+$", pmc)) {
      # The NIH open-access store is meant for programs; Europe PMC is the reserve.
      page <- paste0("https://pmc.ncbi.nlm.nih.gov/articles/", pmc, "/")
      for (u in c(paste0("https://pmc-oa-opendata.s3.amazonaws.com/", pmc, ".1/", pmc, ".1.pdf"),
        paste0("https://europepmc.org/articles/", pmc, "?pdf=render"))) {
        add(u, "PubMed Central copy", hit$license, "pdf"); links[[length(links)]]$page <- page
      }
    }
    for (u in hit$fullTextUrlList$fullTextUrl) if (web_b2_free_pdf_text1(u$availabilityCode) %in% c("OA", "F") &&
      identical(web_b2_free_pdf_text1(u$documentStyle), "pdf")) add(u$url, "published version", hit$license, "pdf")
    o <- ask(paste0("https://api.openalex.org/works/", if (nzchar(doi)) paste0("doi:", utils::URLencode(doi, reserved = TRUE)) else paste0("pmid:", pmid)))
    for (l in o$locations) {
      # A submitted manuscript is a preprint, not the report that was screened.
      kind <- c(publishedVersion = "published version", acceptedVersion = "accepted manuscript")[web_b2_free_pdf_text1(l$version)]
      if (!isTRUE(l$is_oa) || is.na(kind)) next
      add(l$pdf_url, kind, l$license, "pdf"); add(l$landing_page_url, kind, l$license, "page")
    }
  }
  if (length(links)) {
    # Stable order: published PDFs, published pages, then accepted manuscripts.
    rank <- vapply(links, function(l) (l$kind == "page") + 2L * (l$version == "accepted manuscript"), 1)
    links <- links[order(rank)]
    links <- links[!duplicated(vapply(links, `[[`, "", "url"))]
  }
  list(links = links, complete = asked > 0L && answered == asked, searchable = asked > 0L)
}
web_b2_free_pdf_page_link <- function(path, base) {
  if (!isTRUE(file.info(path)$size <= 3e6)) return("")
  doc <- tryCatch(xml2::read_html(path), error = function(e) NULL)
  if (is.null(doc)) return("")
  u <- xml2::xml_attr(xml2::xml_find_first(doc, "//meta[translate(@name,'CITATONPDFURL','citatonpdfurl')='citation_pdf_url']"), "content")
  if (is.na(u) || !nzchar(u)) "" else sub("^http://", "https://", xml2::url_absolute(u, base))
}
# status: ADDED, BLOCKED (free, but the site gave no usable PDF), MISMATCH,
# NONE (no free copy known), UNKNOWN (an index did not answer / no identifier),
# NOT_REACHED (time limit).
web_b2_free_pdf_one <- function(row, dest, get, read) {
  found <- web_b2_free_pdf_lookup(row, get); doi <- web_b2_free_pdf_doi(row); pmid <- web_b2_free_pdf_pmid(row)
  article <- if (nzchar(doi)) paste0("https://doi.org/", doi) else if (nzchar(pmid)) paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid, "/") else ""
  if (!length(found$links)) return(list(status = if (found$complete) "NONE" else "UNKNOWN", url = article))
  mismatch <- FALSE; tried <- character()
  for (l in utils::head(found$links, 6L)) {
    url <- l$url
    for (step in 1:2) {
      if (url %in% tried) break
      tried <- c(tried, url); tmp <- tempfile(fileext = ".pdf")
      r <- get(url, tmp)
      if (identical(as.integer(r$status), 200L) && web_b2_free_pdf_is_pdf(tmp)) {
        by <- web_b2_free_pdf_match(read(tmp), row)
        if (nzchar(by)) {
          dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
          web_assert(file.copy(tmp, dest, overwrite = TRUE), "A found PDF could not be stored.", "SYSTEM_FAILED"); unlink(tmp)
          return(list(status = "ADDED", url = l$url, version = l$version, license = l$license, matched_by = by))
        }
        mismatch <- TRUE; unlink(tmp); break
      }
      url <- if (step == 1L && identical(as.integer(r$status), 200L)) web_b2_free_pdf_page_link(tmp, r$url) else ""
      unlink(tmp)
      if (!nzchar(url)) break
    }
  }
  first <- found$links[[1L]]
  list(status = if (mismatch) "MISMATCH" else "BLOCKED", url = if (is.null(first$page)) first$url else first$page)
}
web_b2_find_free_pdfs <- function(root, x, get = web_b2_free_pdf_get, read = web_b2_free_pdf_read, budget = 600) {
  ids <- web_b2_not_retrieved_candidates(x); rows <- x$tables$Author_Final_Review
  web_assert(length(ids) > 0L, "Every report already has a PDF or a Human decision.", "USER_ACTION_REQUIRED")
  sums <- unlist(lapply(rows, function(a) a$.pdf_sha256)); results <- list(); started <- Sys.time(); added <- 0L
  for (i in which(vapply(rows, function(a) as.character(a$.row_id) %in% ids, logical(1)))) {
    row <- rows[[i]]; sid <- as.character(row$screening_id)
    if (as.numeric(difftime(Sys.time(), started, units = "secs")) > budget) {
      results[[sid]] <- list(status = "NOT_REACHED", url = ""); next
    }
    dest <- web_inside(file.path(root, row$.pdf_relative), root, exists = FALSE)
    r <- web_b2_free_pdf_one(row, dest, get, read)
    if (identical(r$status, "ADDED")) {
      sha <- web_sha(dest)
      if (sha %in% sums) { unlink(dest); r <- list(status = "MISMATCH", url = r$url) } else {
        sums <- c(sums, sha); added <- added + 1L
        row$pdf_status <- "Available"; row$retrieval_status <- "Available"; row$pdf_path <- row$.pdf_relative
        row$.pdf_sha256 <- sha; row$.source <- "SYSTEM OUTPUT"
        row$.pdf_origin <- c(list(kind = "FREE_PDF_SEARCH", at = web_now()), r[c("url", "version", "license", "matched_by")])
        rows[[i]] <- row
      }
    }
    results[[sid]] <- r
  }
  x$tables$Author_Final_Review <- rows
  if (added) x$tables$AI_Eligibility <- NULL
  x$free_pdf_search <- list(at = web_now(), added = added, results = results)
  x
}
