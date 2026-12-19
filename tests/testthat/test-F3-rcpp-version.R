# Training calls Rcpp::unwindProtect(), which Rcpp declares by default only from
# Rcpp 1.0.10 on (before, RCPP_USE_UNWIND_PROTECT had to be defined, and src/Makevars
# does not define it). So DESCRIPTION must require Rcpp >= 1.0.10 both in Imports
# (the R package at run time) and in LinkingTo (the headers at install time).

f3r_rcpp_minimum <- function(field) {
  value <- utils::packageDescription("fastText", fields = field)
  if (is.na(value)) return(NA_character_)
  entries <- trimws(strsplit(value, ",")[[1]])
  rcpp <- entries[grepl("^Rcpp(\\s|\\(|$)", entries)]
  if (length(rcpp) != 1L) return(NA_character_)
  version <- regmatches(rcpp, regexpr("(?<=>=)\\s*[0-9.\\-]+", rcpp, perl = TRUE))
  if (length(version) == 0L) return(NA_character_)
  trimws(version)
}

testthat::test_that("DESCRIPTION requires Rcpp 1.0.10 or later in Imports and LinkingTo", {
  for (field in c("Imports", "LinkingTo")) {
    minimum <- f3r_rcpp_minimum(field)
    testthat::expect_false(is.na(minimum), info = paste(field, "has no Rcpp (>= ...) version"))
    if (!is.na(minimum)) {
      testthat::expect_true(package_version(minimum) >= package_version("1.0.10"),
                            info = paste(field, "requires only Rcpp", minimum))
    }
  }
})

testthat::test_that("the Rcpp in use satisfies the declared minimum", {
  testthat::expect_true(utils::packageVersion("Rcpp") >= package_version("1.0.10"))
})
