# Is this push a new version for CRAN, and what has to be checked?
# Input:  DESCRIPTION, NEWS.md, src/, tests/; CRAN_RELEASE_FORCE ("true": run all checks anyway)
# Output: package, version, cran_version, release (higher version than on CRAN), run (do the
#         checks), compiled (the package has compiled code), units (the valgrind jobs)

source(".github/cran/common.R")

desc <- read.dcf("DESCRIPTION")
package <- desc[1, "Package"]
version <- desc[1, "Version"]

db <- NULL
for (i in 1:5) {   # a download can fail for a moment
  db <- tryCatch(available.packages(repos = cran, type = "source", filters = "duplicates"),
                 error = function(e) NULL, warning = function(w) NULL)
  if (!is.null(db) && nrow(db)) break
  Sys.sleep(15)
}
if (is.null(db) || !nrow(db)) stop("The list of CRAN packages could not be read from ", cran)

cran_version <- if (package %in% rownames(db)) db[package, "Version"] else ""
release <- !nzchar(cran_version) || package_version(version) > package_version(cran_version)
run <- release || identical(Sys.getenv("CRAN_RELEASE_FORCE"), "true")

if (release && is.null(news_section(package, version))) {
  stop("NEWS.md has no entry for ", package, " ", version, ": add a heading \"## ", package, " ", version, "\"")
}

compiled <- length(list.files("src", pattern = "\\.(c|cc|cpp|cxx|m|mm|f|f90|f95)$", recursive = TRUE)) > 0

# One valgrind job per test file, and one for the examples of the help pages. With many test
# files, several share a job
tests <- list.files("tests/testthat", pattern = "^test.*\\.[rR]$", full.names = TRUE)
own <- list.files("tests", pattern = "\\.[rR]$", full.names = TRUE)
own <- Filter(function(f) !any(grepl("test_check|test_dir|test_package|run_test_dir", readLines(f, warn = FALSE))), own)
files <- c(tests, own)
max_jobs <- 24
groups <- if (length(files)) unname(split(files, sort(rep_len(seq_len(min(length(files), max_jobs)), length(files))))) else list()
units <- c(lapply(groups, function(g) {
  list(name = if (length(g) == 1) basename(g) else paste(basename(g[1]), "and", length(g) - 1, "more"),
       files = paste(g, collapse = " "))
}), list(list(name = "examples", files = "examples")))
units <- lapply(seq_along(units), function(i) c(list(id = i), units[[i]]))

output(package = package, version = version, cran_version = cran_version,
       release = tolower(release), run = tolower(run), compiled = tolower(compiled),
       units = jsonlite::toJSON(units, auto_unbox = TRUE))

summary_page(
  sprintf("## %s %s", package, version),
  if (release) sprintf("New version for CRAN (CRAN has %s): all checks run, and a draft release is made if they pass.",
                       if (nzchar(cran_version)) cran_version else "no version yet")
  else if (run) sprintf("CRAN has %s, so this is no new version. The checks were started by hand: no release is made.", cran_version)
  else sprintf("CRAN has %s: nothing to do. The checks start when the version in DESCRIPTION is higher.", cran_version)
)
