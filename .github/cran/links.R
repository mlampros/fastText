# Checks all links in README.md, DESCRIPTION, NEWS.md, the help pages, CITATION and the vignettes
# of the built package, in the same way as CRAN. Fails only if a link is dead.
# Links that are right but always reported can be listed in the file .urlignore of the package.
# Input: CRAN_RELEASE_TARBALL_DIR. Output: check-results/links.json

tarball <- list.files(Sys.getenv("CRAN_RELEASE_TARBALL_DIR", "dist"), "\\.tar\\.gz$", full.names = TRUE)
stopifnot(length(tarball) == 1)
dir <- tempfile("links")
untar(tarball, exdir = dir)
src <- list.dirs(dir, recursive = FALSE)
if (file.exists(".urlignore")) file.copy(".urlignore", src)

kind <- function(db) {
  status <- as.character(db$Status)
  no_site <- grepl("resolve|not known|No such host", db$Message, ignore.case = TRUE)
  ifelse(status %in% c("404", "410") | no_site, "dead",
         ifelse(nzchar(db$New) | nzchar(db$CRAN), "moved", "check"))
}

tidy <- function(res) {
  if (is.null(res$URL) || !length(res$URL)) return(NULL)
  db <- data.frame(URL = as.character(res$URL), Status = as.character(res$Status), Message = as.character(res$Message),
                   New = as.character(res$New), CRAN = as.character(res$CRAN), stringsAsFactors = FALSE)
  db[is.na(db)] <- ""
  db$URL <- ifelse(nzchar(db$URL), db$URL, db$CRAN)
  db$From <- vapply(res$From, paste, "", collapse = ", ")
  db$kind <- kind(db)
  db
}

read <- function() tidy(urlchecker::url_check(src, progress = FALSE, fail = FALSE))
db <- read()
if (any(db$kind == "dead")) {   # a site can be away for a moment: a dead link must be dead twice
  Sys.sleep(as.numeric(Sys.getenv("LINKS_WAIT", "60")))
  again <- read()
  gone <- db$kind == "dead" & !db$URL %in% again$URL[again$kind == "dead"]
  db <- db[!gone, , drop = FALSE]
}

dir.create("check-results", showWarnings = FALSE)
rows <- if (is.null(db)) list() else lapply(seq_len(nrow(db)), function(i) as.list(db[i, c("kind", "URL", "From", "Status", "Message", "New")]))
jsonlite::write_json(rows, "check-results/links.json", auto_unbox = TRUE, pretty = TRUE)

for (r in rows) cat(sprintf("%-6s %s (in %s) %s %s%s\n", r$kind, r$URL, r$From, r$Status, r$Message, if (nzchar(r$New)) paste(" ->", r$New) else ""))
dead <- Filter(function(r) r$kind == "dead", rows)
if (!length(rows)) cat("All links are fine\n")
if (length(dead)) {
  cat("::error::", length(dead), " dead link(s): ", paste(vapply(dead, `[[`, "", "URL"), collapse = ", "), "\n", sep = "")
  quit(status = 1)
}
