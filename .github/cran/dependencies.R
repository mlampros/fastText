# Installs what the tests and examples of the package need in the R-hub containers (sanitizers and
# valgrind): Depends, Imports, LinkingTo, testthat, and the suggested packages that the tests or
# the help pages use. pak also installs the system libraries.

options(repos = c(CRAN = "https://cloud.r-project.org"), Ncpus = max(1L, parallel::detectCores()))
again <- function(expr) {   # a download can fail for a moment
  code <- substitute(expr); env <- parent.frame()
  for (i in 1:4) {
    ok <- tryCatch({ eval(code, env); TRUE }, error = function(e) { message(conditionMessage(e)); FALSE })
    if (ok) return(invisible())
    Sys.sleep(30 * i)
  }
  stop("The dependencies could not be installed (see above)")
}

again({
  install.packages("pak", repos = sprintf("https://r-lib.github.io/p/pak/stable/%s/%s/%s",
                                          .Platform$pkgType, R.Version()$os, R.Version()$arch))
  loadNamespace("pak")
})

desc <- read.dcf("DESCRIPTION")
suggests <- if ("Suggests" %in% colnames(desc)) trimws(sub("\\(.*", "", strsplit(desc[1, "Suggests"], ",")[[1]])) else character()
code <- unlist(lapply(list.files(c("tests", "man"), "\\.([rR]|Rd)$", recursive = TRUE, full.names = TRUE), readLines, warn = FALSE))
used <- Filter(function(p) any(grepl(paste0("(library|require|requireNamespace)\\([\"']?", p, "\\b|\\b", p, "::"), code)), suggests)
cat("Suggested packages in the tests and examples:", if (length(used)) paste(used, collapse = ", ") else "none", "\n")

again(pak::local_install_deps(".", dependencies = c("Depends", "Imports", "LinkingTo"), upgrade = FALSE))
again(pak::pkg_install(unique(c("testthat", "jsonlite", used)), upgrade = FALSE))
