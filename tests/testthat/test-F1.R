
# language_identification(): one row per input element, the same parsing for
# every k, no extra threads, clear errors for invalid inputs

lid_model <- system.file("language_identification/lid.176.ftz", package = "fastText")
txt_mixed <- c("hello world this is english", "1234 5678", "bonjour tout le monde")


testthat::test_that("k = 1 keeps one row per input when a text has no label above th", {
  r1 <- language_identification(txt_mixed, lid_model, k = 1, th = 0.5)
  r2 <- language_identification(txt_mixed, lid_model, k = 2, th = 0.5)
  testthat::expect_equal(nrow(r1), length(txt_mixed))
  testthat::expect_identical(r1$iso_lang_1, r2$iso_lang_1)
  testthat::expect_equal(r1$prob_1, as.numeric(r2$prob_1))
  testthat::expect_true(is.na(r1$iso_lang_1[2]) && is.na(r1$prob_1[2]))
  testthat::expect_identical(r1$iso_lang_1[c(1, 3)], c("en", "fr"))
})


testthat::test_that("th above every probability gives NA rows, not an error", {
  for (k in c(1, 2)) {
    r <- language_identification("12 34", lid_model, k = k, th = 1.5)
    testthat::expect_equal(nrow(r), 1L)
    testthat::expect_equal(ncol(r), 2L * k)
    testthat::expect_true(all(is.na(r)))
  }
  r <- language_identification(txt_mixed, lid_model, k = 1, th = 1.5)
  testthat::expect_equal(nrow(r), length(txt_mixed))
  testthat::expect_true(all(is.na(r$iso_lang_1)))
  testthat::expect_true(is.numeric(r$prob_1))
})


testthat::test_that("k = 1 equals the first label of k = 2 for th below, at and above the probabilities", {
  r0 <- language_identification(txt_mixed, lid_model, k = 1, th = 0)
  p <- r0$prob_1
  # th = 0, below every probability, at one probability (rounded down to 6 digits), between, at 1, above 1
  ths <- c(0, min(p) / 2, floor(p[1] * 1e6) / 1e6, 0.5, 0.99, 1, 1.5)
  for (th in ths) {
    r1 <- language_identification(txt_mixed, lid_model, k = 1, th = th)
    r2 <- language_identification(txt_mixed, lid_model, k = 2, th = th)
    testthat::expect_equal(nrow(r1), length(txt_mixed))
    testthat::expect_equal(nrow(r2), length(txt_mixed))
    testthat::expect_identical(r1$iso_lang_1, r2$iso_lang_1)
    testthat::expect_equal(r1$prob_1, as.numeric(r2$prob_1))
    # a label is NA exactly when its probability is NA
    testthat::expect_identical(is.na(r1$iso_lang_1), is.na(r1$prob_1))
    ok <- !is.na(r1$prob_1)
    testthat::expect_true(all(r1$prob_1[ok] >= th - 1e-6))
    testthat::expect_true(all(r1$prob_1[ok] > 0 & r1$prob_1[ok] <= 1 + 1e-4))
    # rows below th (relative to th = 0) are NA, the others keep the th = 0 result
    keep <- p >= th + 1e-6
    testthat::expect_identical(r1$iso_lang_1[keep], r0$iso_lang_1[keep])
    drop <- p < th - 1e-6
    testthat::expect_true(all(is.na(r1$iso_lang_1[drop])))
  }
})


testthat::test_that("a text with line breaks gives one row, equal to the text with spaces", {
  vec_txt <- c(
    "Incapaz de distinguir la luna y la cara de esta chica,\n Las estrellas se ponen nerviosas en el cielo",
    "Unable to tell apart the moon and this girl's face,\r\n Stars are flustered up in the sky.",
    "line one\n\n\nline two\rline three"
  )
  flat <- gsub("[\r\n]+", " ", vec_txt)
  for (k in c(1, 3)) {
    r <- language_identification(vec_txt, lid_model, k = k)
    testthat::expect_equal(nrow(r), length(vec_txt))
    testthat::expect_equal(r, language_identification(flat, lid_model, k = k))
  }
  r <- language_identification(vec_txt, lid_model, k = 1)
  testthat::expect_identical(r$iso_lang_1[1:2], c("es", "en"))
})


testthat::test_that("each row equals the prediction of its element alone", {
  r_all <- language_identification(txt_mixed, lid_model, k = 2, th = 0.1)
  for (i in seq_along(txt_mixed)) {
    r_i <- language_identification(txt_mixed[i], lid_model, k = 2, th = 0.1)
    testthat::expect_equal(as.list(r_all[i, ]), as.list(r_i[1, ]))
  }
})


testthat::test_that("k at its limits: 1, the number of labels (176) and above it", {
  r1 <- language_identification(txt_mixed, lid_model, k = 1)
  testthat::expect_equal(dim(r1), c(3L, 2L))
  r176 <- language_identification(txt_mixed, lid_model, k = 176)
  testthat::expect_equal(dim(r176), c(3L, 352L))
  # fastText leaves out labels with a very small probability, so rows can end in NA padding
  labs <- as.matrix(r176[, seq(1, 351, by = 2), with = FALSE])
  probs <- apply(as.matrix(r176[, seq(2, 352, by = 2), with = FALSE]), 2, as.numeric)
  testthat::expect_identical(unname(is.na(labs)), unname(is.na(probs)))
  for (i in seq_len(nrow(labs))) {
    n_ok <- sum(!is.na(labs[i, ]))
    testthat::expect_gt(n_ok, 1L)
    testthat::expect_true(all(!is.na(labs[i, seq_len(n_ok)])))
    testthat::expect_equal(length(unique(labs[i, seq_len(n_ok)])), n_ok)
    p <- probs[i, seq_len(n_ok)]
    testthat::expect_true(all(p > 0 & p <= 1 + 1e-4))
    testthat::expect_true(all(diff(p) <= 1e-12))
    testthat::expect_lt(sum(p), 1 + 1e-3)
  }
  testthat::expect_identical(r176$iso_lang_1, r1$iso_lang_1)
  r200 <- language_identification(txt_mixed, lid_model, k = 200)
  testthat::expect_equal(dim(r200), c(3L, 400L))
  testthat::expect_equal(as.data.frame(r200)[, 1:352], as.data.frame(r176))
  testthat::expect_true(all(is.na(as.matrix(r200[, 353:400, with = FALSE]))))
})


testthat::test_that("column types: prob_1 numeric for k = 1, all columns character for k > 1", {
  r1 <- language_identification(txt_mixed, lid_model, k = 1)
  testthat::expect_true(is.character(r1$iso_lang_1) && is.double(r1$prob_1))
  r3 <- language_identification(txt_mixed, lid_model, k = 3)
  testthat::expect_identical(colnames(r3), c("iso_lang_1", "prob_1", "iso_lang_2", "prob_2", "iso_lang_3", "prob_3"))
  testthat::expect_true(all(vapply(r3, is.character, logical(1))))
})


testthat::test_that("one thread and several threads give identical results", {
  for (k in c(1, 3)) {
    a <- language_identification(txt_mixed, lid_model, k = k, th = 0.1, threads = 1)
    b <- language_identification(txt_mixed, lid_model, k = k, th = 0.1, threads = 2)
    testthat::expect_identical(a, b)
  }
})


testthat::test_that("a file path inside a vector of several texts is a text, a single path is a file", {
  f <- tempfile(fileext = ".txt")
  on.exit(unlink(f))
  writeLines(txt_mixed, f)
  r <- language_identification(c(f, "some english text here"), lid_model, k = 1)
  testthat::expect_equal(nrow(r), 2L)
  r_file <- language_identification(f, lid_model, k = 1)
  testthat::expect_equal(r_file, language_identification(txt_mixed, lid_model, k = 1))
})


testthat::test_that("a zero-length input gives a clear error", {
  testthat::expect_error(
    language_identification(character(0), lid_model),
    "at least one"
  )
})


testthat::test_that("temporary files are removed when the call fails", {
  bad_model <- tempfile(fileext = ".ftz")
  writeLines("not a model", bad_model)
  on.exit(unlink(bad_model))
  before <- list.files(tempdir(), pattern = "\\.txt$")
  testthat::expect_error(language_identification(txt_mixed, bad_model, k = 1))
  after <- list.files(tempdir(), pattern = "\\.txt$")
  testthat::expect_identical(setdiff(after, before), character(0))
})


testthat::test_that("parsing the k > 1 output takes little time next to the prediction itself", {
  testthat::skip_on_cran()
  x <- readLines(test_path("declaration_human_rights_english.txt"))
  x <- rep(x[nzchar(x)], length.out = 5000)
  f <- tempfile(fileext = ".txt")
  o <- tempfile(fileext = ".txt")
  on.exit(unlink(c(f, o)))
  writeLines(x, f)
  best <- function(expr_fun) min(vapply(1:3, function(i) system.time(expr_fun())[["elapsed"]], numeric(1)))
  t_pred <- best(function() fasttext_interface(
    list(command = "predict-prob", model = lid_model, test_data = f, k = 3, th = 0),
    path_output = o, print_process_time = FALSE
  ))
  t_all <- best(function() language_identification(x, lid_model, k = 3))
  # measured on 2026-12-18 (best of 3, two runs): the old per-line parsing took 1.10 and
  # 1.12 times the prediction time here, the vectorised parsing 0.05 and 0.13 times
  testthat::expect_lt(t_all - t_pred, 0.5 * t_pred)
})
