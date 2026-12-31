# Puts the results of all jobs together: the summary page, the text for CRAN's comment field and
# the decision about the pre-release.
# Input:  NEEDS (the results of the jobs, JSON), results/ (the check-results of all jobs and the
#         revdep results), PACKAGE, VERSION, CRAN_VERSION, RELEASE, ALLOW_DEPENDENTS, dist/
# Output: release/cran-comments.txt, release/notes.md, and the step output 'create'

source(".github/cran/common.R")

package <- Sys.getenv("PACKAGE"); version <- Sys.getenv("VERSION"); cran_version <- Sys.getenv("CRAN_VERSION")
release <- identical(Sys.getenv("RELEASE"), "true")
allow <- identical(Sys.getenv("ALLOW_DEPENDENTS"), "true")
needs <- jsonlite::fromJSON(Sys.getenv("NEEDS"), simplifyVector = FALSE)
result <- function(job) if (is.null(needs[[job]])) "skipped" else needs[[job]]$result
read <- function(pattern) {
  files <- list.files("results", pattern, recursive = TRUE, full.names = TRUE)
  lapply(files, jsonlite::fromJSON, simplifyVector = FALSE)
}
checks <- read("^check-.*\\.json$")
links <- unlist(read("^links\\.json$"), recursive = FALSE)
memory <- unlist(read("^valgrind-.*\\.json$"), recursive = FALSE)
dependents <- Filter(function(x) !is.null(x$tested), read("\\.json$"))
one_line <- function(x) gsub("\\s+", " ", trimws(x))
plural <- function(n, word) paste0(n, " ", word, if (n != 1) "s")

# --- what stops the release ---------------------------------------------------------------------

names_of_jobs <- c(build = "Build", check = "R CMD check --as-cran", links = "Links",
                   sanitizers = "Sanitizers", valgrind = "Valgrind", revdep = "Dependent packages")
state <- vapply(names(names_of_jobs), result, "")
# A skipped job is fine only if there was nothing to do for it (no compiled code, no dependents)
if (identical(Sys.getenv("COMPILED"), "true")) for (j in c("sanitizers", "valgrind")) if (state[[j]] == "skipped") state[[j]] <- "not run"
if (nzchar(Sys.getenv("DEPENDENTS")) && state[["revdep"]] == "skipped") state[["revdep"]] <- "not run"
for (j in c("build", "check", "links")) if (state[[j]] == "skipped") state[[j]] <- "not run"

broken <- Filter(function(x) identical(x$status, "broken"), dependents)
unchecked <- Filter(function(x) identical(x$status, "not checked"), dependents)
expected <- strsplit(trimws(Sys.getenv("DEPENDENTS")), "\\s+")[[1]]
lost <- setdiff(expected[nzchar(expected)], vapply(dependents, `[[`, "", "package"))

stops <- names_of_jobs[!state %in% c("success", "skipped")]
if (length(broken) && !allow) stops <- c(stops, "New problems in dependent packages")
if (state[["check"]] == "success" && !length(checks)) stops <- c(stops, "Results of R CMD check are missing")
if (length(lost)) stops <- c(stops, "Dependent packages without a result")
create <- release && !length(stops)

# --- the summary page ---------------------------------------------------------------------------

mark <- function(s) switch(s, success = "\u2705 passed", skipped = "\u2796 not needed", paste("\u274c", s))
detail <- c(
  build = basename(c(list.files("dist", "\\.tar\\.gz$"), "")[1]),
  check = paste(vapply(checks, function(x) sprintf("%s: %s, %s, %s", x$label, plural(length(x$errors), "error"),
                                                   plural(length(x$warnings), "warning"), plural(length(x$notes), "note")), ""), collapse = "<br>"),
  links = if (length(links)) paste(names(table(vapply(links, `[[`, "", "kind"))), table(vapply(links, `[[`, "", "kind")), sep = ": ", collapse = ", ") else "all fine",
  sanitizers = "gcc-asan, clang-asan, clang-ubsan",
  valgrind = sprintf("%d of %d clean", sum(vapply(memory, function(x) x$state == "clean", NA)), length(memory)),
  revdep = sprintf("%s checked, %d with new problems, %d could not be checked", length(dependents) - length(unchecked), length(broken), length(unchecked))
)
detail[state %in% c("skipped", "not run")] <- ""

head <- if (create) sprintf("## \u2705 %s %s is ready for CRAN", package, version) else
  if (!release) sprintf("## Checks of %s %s (no release: CRAN has this version)", package, version) else
  sprintf("## \u274c %s %s is not ready: no release was made", package, version)
page <- c(head, "",
  if (length(stops)) c(paste("**To fix first:**", paste(stops, collapse = ", ")), ""),
  "| Check | Result | Details |", "|---|---|---|",
  sprintf("| %s | %s | %s |", names_of_jobs, vapply(state, mark, ""), detail[names(state)]))

fold <- function(title, text) c("", sprintf("<details><summary>%s</summary>", title), "", "```", text, "```", "", "</details>")
for (x in checks) for (kind in c("errors", "warnings", "notes")) for (p in x[[kind]]) {
  page <- c(page, fold(sprintf("%s: %s: %s", x$label, sub("s$", "", kind), one_line(sub("\\.\\.\\..*", "", sub("\n.*", "", p)))), p))
}
if (length(links)) {
  page <- c(page, "", "### Links", "", "| Link | Where | Result |", "|---|---|---|",
    vapply(links, function(l) sprintf("| %s | %s | %s |", l$URL, l$From, switch(l$kind,
      dead = paste("\u274c dead:", l$Status, one_line(l$Message)),
      moved = paste("moved to", if (nzchar(l$New)) l$New else "the canonical form https://CRAN.R-project.org/package=<name>"),
      paste("please open it once:", l$Status, one_line(l$Message)))), ""))
}
for (x in memory) {
  for (e in x$errors) page <- c(page, fold(sprintf("valgrind, %s: %s in %s", x$file, e$error, gsub("[<>]", "", e$where)), e$text))
  if (x$state == "not finished") page <- c(page, "", sprintf("Valgrind did not finish %s: it counts as not checked.", x$file))
  if (length(x$failed)) page <- c(page, "", sprintf("Under valgrind, tests failed in %s (valgrind is slow, so tests of the time can fail): %s", x$file, paste(unlist(x$failed), collapse = "; ")))
}
for (x in broken) {
  what <- vapply(x$problems, function(p) paste0(p$level, ": ", p$check), "")
  page <- c(page, fold(sprintf("%s %s has new problems: %s", x$package, x$version, paste(what, collapse = ", ")),
                       vapply(x$problems, `[[`, "", "text")))
}
if (length(broken) && !allow && release) page <- c(page, "",
  "CRAN expects that the maintainers of these packages are informed at least 2 weeks before the submission.",
  "When that is done, start this workflow with the button \"Run workflow\" and tick the box for it.")
for (x in unchecked) page <- c(page, "", sprintf("%s could not be checked: %s", x$package, one_line(x$reason)))

# --- the text for CRAN's comment field ----------------------------------------------------------

news <- news_section(package, version)
deadline <- tryCatch({
  Sys.setenv(R_CRAN_WEB = cran)
  db <- tools::CRAN_package_db()
  d <- db$Deadline[match(package, db$Package)]
  if (length(d) && !is.na(d) && nzchar(d)) as.character(d)
}, error = function(e) NULL)

wrap <- function(x) unlist(lapply(x, function(l) {
  indent <- attr(regexpr("^\\s*([*-]\\s+)?", l), "match.length")
  if (!nzchar(trimws(l))) "" else strwrap(trimws(l), 78, indent = nchar(sub("^(\\s*).*", "\\1", l)), exdent = indent)
}))
notes <- unique(unlist(lapply(checks, function(x) unlist(x$notes))))
comments <- c(
  if (nzchar(cran_version)) sprintf("This is an update of the %s R package (version %s, previously %s).", package, version, cran_version)
  else sprintf("This is a new submission of the %s R package (version %s).", package, version),
  if (!is.null(deadline)) c("", wrap(sprintf("It corrects the problems that CRAN asked me to correct before %s.", deadline))),
  "", "Changes in this version:", "", wrap(news),
  "", "R CMD check --as-cran:", "",
  vapply(checks, function(x) sprintf("* %s (%s): %s, %s, %s", x$label, sub(" \\(.*", "", sub("R Under development.*?\\((unstable)\\).*", "R-devel", x$r)),
         plural(length(x$errors), "error"), plural(length(x$warnings), "warning"), plural(length(x$notes), "note")), ""),
  if (length(notes)) c("", "Notes:", "", notes),
  if (state[["valgrind"]] == "success" && state[["sanitizers"]] == "success") c("", wrap("The tests and examples were also run with valgrind and with the gcc and clang sanitizers, without errors in the code of the package.")),
  if (length(expected[nzchar(expected)])) c("", wrap(sprintf("Reverse dependencies: %s checked with R CMD check, %s.%s", plural(length(dependents) - length(unchecked), "package"),
    if (length(broken)) paste("new problems in", paste(vapply(broken, `[[`, "", "package"), collapse = ", "), "(the maintainers were informed on <DATE>)") else "no new problems",
    if (length(unchecked)) paste(" Not checked:", paste0(paste(vapply(unchecked, `[[`, "", "package"), collapse = ", "), ".")) else "")))
)
comments <- unlist(lapply(comments, function(x) if (nzchar(x)) strsplit(x, "\n")[[1]] else ""))

dir.create("release", showWarnings = FALSE)
writeLines(comments, "release/cran-comments.txt", useBytes = TRUE)
writeLines(c(if (is.null(news)) paste(package, version) else news), "release/notes.md", useBytes = TRUE)

if (create) page <- c(page, "", "### What to do now", "",
  sprintf("1. Open the [pre-release v%s](%s/%s/releases/tag/v%s) and download `%s`.", version, Sys.getenv("GITHUB_SERVER_URL"), Sys.getenv("GITHUB_REPOSITORY"), version, detail[["build"]]),
  "2. Upload it at https://cran.r-project.org/submit.html and paste the text of `cran-comments.txt` as the comment. Read it first.",
  "3. Click the link in the email that CRAN sends you.",
  "",
  "Then there is nothing more to do: when the version is on CRAN, the workflow `cran-accepted` turns the pre-release into a release (twice a day, or at once with its button \"Run workflow\").",
  "If CRAN does not accept it, fix the problem, raise the version and push.",
  fold("cran-comments.txt", comments))

summary_page(page)
output(create = tolower(create))
