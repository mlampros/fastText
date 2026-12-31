# Functions used by the scripts of .github/workflows/cran-release.yaml

cran <- Sys.getenv("CRAN_RELEASE_REPO", "https://cloud.r-project.org")

# The NEWS.md section of one version: the lines between its heading ("## fastText 1.1.0") and the
# next heading of the same level. NULL if there is none
news_section <- function(package, version, file = "NEWS.md") {
  if (!file.exists(file)) return(NULL)
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  exact <- gsub(".", "\\.", version, fixed = TRUE)
  at <- grep(paste0("^#+\\s+(", gsub(".", "\\.", package, fixed = TRUE), "\\s+)?[vV]?", exact, "(\\s.*)?$"), lines)
  if (!length(at)) return(NULL)
  level <- nchar(sub("^(#+).*", "\\1", lines[at[1]]))
  heads <- grep(sprintf("^#{1,%d}\\s", level), lines)
  end <- min(c(heads[heads > at[1]] - 1, length(lines)))
  text <- if (end > at[1]) lines[(at[1] + 1):end] else character()
  while (length(text) && !nzchar(trimws(text[1]))) text <- text[-1]
  while (length(text) && !nzchar(trimws(text[length(text)]))) text <- text[-length(text)]
  if (length(text)) text
}

# Adds name=value lines to the outputs of the workflow step
output <- function(...) {
  x <- list(...)
  lines <- sprintf("%s=%s", names(x), vapply(x, function(v) paste(v, collapse = " "), ""))
  cat(lines, sep = "\n")
  file <- Sys.getenv("GITHUB_OUTPUT")
  if (nzchar(file)) cat(lines, sep = "\n", file = file, append = TRUE)
}

# Adds lines to the summary page of the run
summary_page <- function(...) {
  text <- c(...)
  file <- Sys.getenv("GITHUB_STEP_SUMMARY")
  if (nzchar(file)) cat(text, "", sep = "\n", file = file, append = TRUE) else cat(text, sep = "\n")
}
