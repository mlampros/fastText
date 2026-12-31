# R CMD check --as-cran on the built package. Fails on an ERROR or WARNING.
# Input:  CRAN_RELEASE_TARBALL_DIR; CHECK_LABEL; CHECK_FULL ("true": also the PDF manual and the
#         checks CRAN does on incoming packages); CHECK_ALL_TESTS ("true": also the tests that
#         CRAN skips). Output: check-results/check-<label>.json

label <- Sys.getenv("CHECK_LABEL", "local")
full <- identical(Sys.getenv("CHECK_FULL"), "true")
tarball <- list.files(Sys.getenv("CRAN_RELEASE_TARBALL_DIR", "dist"), "\\.tar\\.gz$", full.names = TRUE)
stopifnot(length(tarball) == 1)

Sys.setenv(
  "_R_CHECK_CRAN_INCOMING_" = tolower(full),
  "_R_CHECK_CRAN_INCOMING_REMOTE_" = tolower(full),
  "_R_CHECK_FORCE_SUGGESTS_" = "false",
  "_R_CHECK_SYSTEM_CLOCK_" = "0",          # no question to a time server, which often fails
  "_R_CHECK_TESTS_NLINES_" = "0",
  # the same tests as on CRAN, or also those with skip_on_cran()
  NOT_CRAN = if (identical(Sys.getenv("CHECK_ALL_TESTS"), "true")) "true" else "false"
)
if (!nzchar(Sys.which(Sys.getenv("R_TIDYCMD", "tidy")))) Sys.setenv("_R_CHECK_RD_VALIDATE_RD2HTML_" = "false")
Sys.unsetenv(c("CI", "GITHUB_ACTIONS"))    # CRAN does not set them either

res <- rcmdcheck::rcmdcheck(tarball, args = c("--as-cran", if (!full) "--no-manual"),
                            error_on = "never", check_dir = "check")

# The last word has the line "Status: ..." of R CMD check: a check that stopped halfway has none,
# and is not a passed check even without an error to report
status <- regmatches(res$stdout, regexpr("(?<=\nStatus: )[^\n]*", res$stdout, perl = TRUE))
if (!length(status)) res$errors <- c(res$errors, "R CMD check did not finish ... ERROR")
if (length(status) && grepl("ERROR", status) && !length(res$errors)) res$errors <- paste("R CMD check ... ERROR\nStatus:", status)

dir.create("check-results", showWarnings = FALSE)
jsonlite::write_json(
  list(label = label, r = R.version.string, platform = R.version$platform, full = full,
       errors = I(res$errors), warnings = I(res$warnings), notes = I(res$notes)),
  file.path("check-results", paste0("check-", gsub("[^A-Za-z0-9.]+", "-", label), ".json")), auto_unbox = TRUE, pretty = TRUE)

if (length(res$errors) || length(res$warnings)) {
  cat("::error::", length(res$errors), " errors and ", length(res$warnings), " warnings in R CMD check (", label, ")\n", sep = "")
  quit(status = 1)
}
