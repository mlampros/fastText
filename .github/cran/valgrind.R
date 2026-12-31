# Runs test files, or the examples of the help pages, of the built package under valgrind, as in
# CRAN's additional checks. Fails if valgrind reports an error in the code of the package, or if
# the run does not finish (then nothing is known, so it does not count as passed).
# Input:  VALGRIND_FILES ("examples" or test files), VALGRIND_ID, CRAN_RELEASE_TARBALL_DIR,
#         VALGRIND_TIMEOUT_MIN (all files of the job together)
# Output: check-results/valgrind-<id>.json, valgrind-logs/

files <- strsplit(trimws(Sys.getenv("VALGRIND_FILES")), "\\s+")[[1]]
id <- Sys.getenv("VALGRIND_ID", "1")
limit <- as.numeric(Sys.getenv("VALGRIND_TIMEOUT_MIN", "150")) * 60
tarball <- normalizePath(list.files(Sys.getenv("CRAN_RELEASE_TARBALL_DIR", "dist"), "\\.tar\\.gz$", full.names = TRUE))
stopifnot(length(tarball) == 1, length(files) > 0)
package <- sub("_.*", "", basename(tarball))
r <- file.path(R.home("bin"), "R")

logs <- file.path(getwd(), "valgrind-logs")
work <- tempfile("valgrind")
for (d in c("check-results", logs, work, file.path(work, "lib"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
untar(tarball, exdir = work)
src <- file.path(work, package)

# The tests that CRAN runs, on two cores at most. Valgrind runs all threads of a process on one core
Sys.setenv(NOT_CRAN = "false", OMP_THREAD_LIMIT = "2", "_R_CHECK_LIMIT_CORES_" = "true",
           R_LIBS = paste(c(file.path(work, "lib"), .libPaths()), collapse = ":"))
Sys.unsetenv(c("CI", "GITHUB_ACTIONS"))
# Compiled with -g, so that valgrind can name the file and the line
makevars <- file.path(work, "Makevars")
writeLines(paste(c("CFLAGS", "CXXFLAGS", "CXX11FLAGS", "CXX14FLAGS", "CXX17FLAGS", "CXX20FLAGS", "CXX23FLAGS", "FFLAGS", "FCFLAGS"), "+= -g"), makevars)
Sys.setenv(R_MAKEVARS_USER = makevars)
install_log <- file.path(logs, "install.log")
if (system2(r, c("CMD", "INSTALL", "--no-docs", "--no-test-load", paste0("--library=", file.path(work, "lib")), tarball),
            stdout = install_log, stderr = install_log) != 0) {
  cat(readLines(install_log, warn = FALSE), sep = "\n")
  stop(package, " could not be installed")
}

# valgrind's errors: a heading, then the calls ("at 0x...", "by 0x..."). An error counts when the
# compiled code of the package is among the calls
sources <- basename(list.files(file.path(src, c("src", "inst/include")), "\\.(c|cc|cpp|cxx|h|hh|hpp|m|mm|f|f90|f95)$", recursive = TRUE))
valgrind_errors <- function(log) {
  text <- sub("^==[0-9]+== ?", "", grep("^==[0-9]+==", log, value = TRUE))
  call <- grepl("^\\s+(at|by) 0x", text)
  first <- which(!call & c(call[-1], FALSE) & !grepl("^\\s+", text))   # indented: more about the error above
  ends <- c(first[-1] - 1, length(text))
  errors <- Map(function(a, b) {
    block <- text[a:b]
    stop_at <- which(!nzchar(trimws(block)))
    if (length(stop_at)) block <- block[seq_len(stop_at[1] - 1)]
    calls <- grep("^\\s+(at|by) 0x", block, value = TRUE)
    where <- sub(".*\\(([^()]*)\\)$", "\\1", calls)
    mine <- sub(":[0-9]+$", "", where) %in% sources | grepl(paste0("/", package, "\\.so"), calls)
    list(error = trimws(block[1]), own = any(mine),
         where = if (any(mine)) sub("^\\s+(at|by) 0x[0-9A-Fa-f]+: ", "", calls[mine][1]) else "",
         text = paste(utils::head(block, max(8, if (any(mine)) max(which(block %in% calls[mine])) + 1)), collapse = "\n"))
  }, first, ends)
  errors <- Filter(function(e) !grepl("definitely lost|indirectly lost|possibly lost|still reachable", e$error), errors)
  errors[!duplicated(vapply(errors, function(e) paste(e$error, e$where), ""))]
}

run <- function(file) {
  name <- sub("\\.[rR]$", "", basename(file))
  cat("\n", file, " ...\n", sep = "")
  t0 <- Sys.time()
  left <- max(60, limit - as.numeric(difftime(t0, started, units = "secs")))
  out <- file.path(logs, paste0(name, ".Rout"))
  vg <- file.path(logs, paste0(name, ".valgrind.log"))
  done <- file.path(work, paste0(name, ".done"))
  tests <- list(passed = 0, failed = character())
  if (file == "examples") {
    code <- file.path(work, "examples.R")
    ex <- tools::Rd_db(dir = src)
    writeLines(c(sprintf("library(%s)", package), unlist(lapply(names(ex), function(n) {
      f <- tempfile()
      tools::Rd2ex(ex[[n]], f, commentDontrun = TRUE, commentDonttest = TRUE)
      if (file.exists(f)) c(sprintf("cat('\\n--- %s\\n')", n), "local({", readLines(f), "})")
    }))), code)
    dir <- work
  } else {
    code <- file.path(work, paste0(name, "-run.R"))
    dir <- file.path(src, dirname(file))
    testthat <- basename(dirname(file)) == "testthat"
    writeLines(if (testthat) c(
      "library(testthat)", sprintf("library(%s)", package),
      sprintf("r <- as.data.frame(test_file(\"%s\", package = \"%s\", load_package = \"installed\", reporter = \"check\", stop_on_failure = FALSE))", basename(file), package),
      sprintf("saveRDS(list(passed = sum(r$passed), failed = r$test[r$failed > 0 | r$error]), \"%s.rds\")", done)
    ) else sprintf("source(\"%s\", echo = TRUE)", basename(file)), code)
  }
  cat(sprintf("file.create(\"%s\")\n", done), file = code, append = TRUE)
  here <- setwd(dir)
  on.exit(setwd(here))
  status <- suppressWarnings(system2(r, c("--no-save", "--no-restore", "--no-echo", "-d",
    shQuote(paste0("valgrind --num-callers=40 --log-file=", vg)), "-f", shQuote(code)),
    stdout = out, stderr = out, timeout = left))
  minutes <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
  if (file.exists(paste0(done, ".rds"))) tests <- readRDS(paste0(done, ".rds"))
  log <- if (file.exists(vg)) readLines(vg, warn = FALSE) else character()
  errors <- valgrind_errors(log)
  own <- Filter(function(e) e$own, errors)
  finished <- file.exists(done) && any(grepl("ERROR SUMMARY", log))
  state <- if (length(own)) "errors" else if (finished) "clean" else "not finished"
  cat("  ", state, ", ", minutes, " min, ", tests$passed, " checks passed", if (length(tests$failed)) paste(",", length(tests$failed), "failed"), "\n", sep = "")
  for (e in own) cat(e$text, "\n\n")
  if (state == "not finished") {
    cat("  exit status ", status, if (status == 124) " (time limit)", ", last lines:\n", sep = "")
    cat(utils::tail(readLines(out, warn = FALSE), 25), sep = "\n")
  }
  list(file = file, state = state, minutes = minutes, passed = tests$passed, failed = I(as.character(tests$failed)),
       errors = lapply(own, function(e) e[c("error", "where", "text")]), other = length(errors) - length(own))
}

started <- Sys.time()
results <- lapply(files, run)
jsonlite::write_json(results, file.path("check-results", paste0("valgrind-", id, ".json")), auto_unbox = TRUE, pretty = TRUE)

bad <- Filter(function(x) x$state != "clean", results)
if (length(bad)) {
  cat("::error::valgrind: ", paste(vapply(bad, function(x) paste0(x$file, " (", x$state, ")"), ""), collapse = ", "), "\n", sep = "")
  quit(status = 1)
}
