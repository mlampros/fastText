# A truncated or corrupt model file must give an R error when it is loaded,
# instead of looping forever (the dictionary reader never stopped at the end of
# the file) or reading past the end of the data.

f5_error <- function(expr) {
  tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
}

f5_read_raw <- function(path) {
  con <- file(path, "rb"); on.exit(close(con))
  readBin(con, "raw", file.info(path)$size)
}

f5_write_raw <- function(raw, path) {
  con <- file(path, "wb"); on.exit(close(con))
  writeBin(raw, con)
  path
}

f5_train <- function(dir) {
  fasttext_interface(list(command = "supervised",
                          input = testthat::test_path("cooking_supervised.txt"),
                          output = file.path(dir, "m"), dim = 5, epoch = 1,
                          verbose = 0, thread = 1, bucket = 1000))
  file.path(dir, "m.bin")
}

f5_predict <- function(model, dir) {
  out <- file.path(dir, "p.txt")
  fasttext_interface(list(command = "predict", model = model,
                          test_data = testthat::test_path("cooking_valid.txt"), k = 1),
                     path_output = out)
  readLines(out)
}

f5_lid <- function(model) {
  language_identification(c("hello world, this is a sentence", "bonjour tout le monde"),
                          model, verbose = FALSE)
}

# On the code without the checks a model cut inside its last matrix loads without
# an error (the missing bytes are left as they were), while a model cut inside its
# dictionary hangs R. The cases that hang on that code only run when the probe
# gives an error.
f5_check_exists <- function() {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  bin <- f5_train(td)
  raw <- f5_read_raw(bin)
  cut <- f5_write_raw(raw[seq_len(length(raw) - 4)], file.path(td, "cut.bin"))
  !is.na(f5_error(f5_predict(cut, td)))
}

# Truncation lengths: every header field boundary, inside the dictionary and the
# matrices, and the last bytes (n - 4, n - 1).
f5_lengths <- function(n) {
  sort(unique(c(0, 1, 3, 4, 7, 8, 12, 60, 63, 64, 65, 68, 72, 80, 84, 85, 100,
                round(n * seq(0.05, 0.95, by = 0.05)), n - 4, n - 1)))
}


testthat::test_that("a supervised model cut at the end of its output matrix gives an error", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  bin <- f5_train(td)
  raw <- f5_read_raw(bin)
  # identity of the file format: the output matrix is the last block, an int64 row
  # count (nlabels), an int64 column count (dim) and rows x columns float values;
  # the intact file ends exactly there, so a file 4 bytes shorter lacks one of the
  # values its header declares (the old code used 0 in its place without an error)
  nlabels <- readBin(raw[72 + 1:4], "integer", size = 4, endian = "little")
  out_start <- length(raw) - (16 + nlabels * 5 * 4)
  testthat::expect_identical(readBin(raw[out_start + 1:4], "integer", size = 4, endian = "little"),
                             nlabels)
  testthat::expect_identical(readBin(raw[out_start + 8 + 1:4], "integer", size = 4, endian = "little"),
                             5L)
  cut <- f5_write_raw(raw[seq_len(length(raw) - 4)], file.path(td, "cut.bin"))
  msg <- f5_error(f5_predict(cut, td))
  testthat::expect_true(!is.na(msg))
  testthat::expect_match(msg, "truncated or corrupt", fixed = TRUE)
})


testthat::test_that("every proper prefix of a supervised .bin model gives an error, the full file loads", {
  testthat::skip_if_not(f5_check_exists(), "the old code hangs on a truncated model")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  bin <- f5_train(td)
  raw <- f5_read_raw(bin)
  n <- length(raw)
  ref <- f5_predict(bin, td)
  testthat::expect_length(ref, 15)
  for (len in f5_lengths(n)) {
    cut <- f5_write_raw(raw[seq_len(len)], file.path(td, "cut.bin"))
    msg <- f5_error(f5_predict(cut, td))
    testthat::expect_true(!is.na(msg), info = sprintf("length %d of %d", len, n))
    # the other commands that load a model give the same error
    msg_dump <- f5_error(fasttext_interface(list(command = "dump", model = cut, option = "args"),
                                            path_output = file.path(td, "d.txt")))
    testthat::expect_identical(msg_dump, msg, info = sprintf("length %d of %d", len, n))
  }
  # the full file and the full file followed by extra bytes load as before
  testthat::expect_identical(f5_predict(bin, td), ref)
  extra <- f5_write_raw(c(raw, as.raw(c(1, 2, 3))), file.path(td, "extra.bin"))
  testthat::expect_identical(f5_predict(extra, td), ref)
})


testthat::test_that("every proper prefix of the quantized language model gives an error, the full file loads", {
  testthat::skip_if_not(f5_check_exists(), "the old code hangs on a truncated model")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  ftz <- system.file("language_identification", "lid.176.ftz", package = "fastText")
  raw <- f5_read_raw(ftz)
  n <- length(raw)
  ref <- f5_lid(ftz)
  testthat::expect_identical(ref$iso_lang_1, c("en", "fr"))
  for (len in f5_lengths(n)) {
    cut <- f5_write_raw(raw[seq_len(len)], file.path(td, "cut.ftz"))
    msg <- f5_error(f5_lid(cut))
    testthat::expect_true(!is.na(msg), info = sprintf("length %d of %d", len, n))
  }
  testthat::expect_identical(f5_lid(ftz), ref)
})


testthat::test_that("negative sizes in the model file give an error", {
  testthat::skip_if_not(f5_check_exists(), "the old code hangs on a truncated model")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  bin <- f5_train(td)
  raw <- f5_read_raw(bin)
  # dictionary header after magic, version (8 bytes) and the arguments (56 bytes):
  # size, nwords, nlabels (int32) at bytes 64, 68 and 72
  for (pos in c(64, 68, 72)) {
    for (val in c(-1L, -1000L)) {
      bad <- raw
      bad[pos + 1:4] <- writeBin(val, raw(), size = 4, endian = "little")
      f <- f5_write_raw(bad, file.path(td, "bad.bin"))
      msg <- f5_error(f5_predict(f, td))
      testthat::expect_true(!is.na(msg), info = sprintf("byte %d = %d", pos, val))
    }
  }
  # rows of the output matrix: the int64 before its column count (int64) and its
  # nlabels x 5 float values at the end of the file
  nlabels <- readBin(raw[72 + 1:4], "integer", size = 4, endian = "little")
  out_start <- length(raw) - (16 + nlabels * 5 * 4)
  testthat::expect_identical(readBin(raw[out_start + 1:4], "integer", size = 4, endian = "little"),
                             nlabels)
  bad <- raw
  bad[out_start + 1:8] <- as.raw(255)                     # int64 -1
  msg <- f5_error(f5_predict(f5_write_raw(bad, file.path(td, "bad.bin")), td))
  testthat::expect_true(!is.na(msg))
  testthat::expect_match(msg, "truncated or corrupt", fixed = TRUE)
})
