# Supervised training on data without labels must give an R error instead of
# saving a model with 0 labels, and predicting with such a model (saved by an
# earlier version) must give an R error instead of a segfault.

f4_train <- function(input, dir, ...) {
  prm <- utils::modifyList(list(command = "supervised", input = input,
                                output = file.path(dir, "m"), dim = 5, epoch = 1,
                                verbose = 0, thread = 1, bucket = 1000), list(...))
  fasttext_interface(prm)
}

f4_error <- function(expr) {
  tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
}

f4_predict <- function(model, test_data, dir) {
  out <- file.path(dir, "p.txt")
  fasttext_interface(list(command = "predict", model = model, test_data = test_data, k = 1),
                     path_output = out)
  readLines(out)
}

# Reference rule written in R: the labels the dictionary keeps are the distinct
# tokens starting with the label prefix that occur at least minCountLabel times.
f4_expected_nlabels <- function(lines, label, minCountLabel) {
  tok <- unlist(strsplit(lines, "[[:space:]]+"))
  tok <- tok[nzchar(tok) & startsWith(tok, label)]
  cnt <- table(tok)
  sum(cnt >= max(minCountLabel, 1))
}

# On the code without the check, training on unlabeled data succeeds and the
# predict call aborts R. The predict calls on a 0-label model only run when the
# training check exists.
f4_check_exists <- function() {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  !is.na(f4_error(f4_train(testthat::test_path("example_text.txt"), td)))
}

# Rewrite a saved supervised model into one with 0 labels, the file an earlier
# version saved after training on unlabeled data: every label entry becomes a
# word, nlabels is 0 and the output matrix has 0 rows.
f4_zero_label_model <- function(bin, out_bin) {
  con <- file(bin, "rb"); raw <- readBin(con, "raw", file.info(bin)$size); close(con)
  int32_at <- function(pos) readBin(raw[pos + 1:4], "integer", size = 4, endian = "little")
  dim <- int32_at(8)                      # first argument after magic and version
  size <- int32_at(64)                    # args end at byte 64 (12 int32 + 1 double)
  nlabels <- int32_at(72)
  pos <- 64 + 4 * 3 + 8 + 8               # size, nwords, nlabels, ntokens, pruneidx_size
  for (i in seq_len(size)) {
    while (raw[pos + 1] != as.raw(0)) pos <- pos + 1
    pos <- pos + 1 + 8                    # the terminating 0 and the int64 count
    raw[pos + 1] <- as.raw(0)             # entry type: word
    pos <- pos + 1
  }
  nwords_new <- writeBin(size, raw(), size = 4, endian = "little")
  raw[68 + 1:4] <- nwords_new
  raw[72 + 1:4] <- writeBin(0L, raw(), size = 4, endian = "little")
  out_start <- length(raw) - (16 + nlabels * dim * 4)
  stopifnot(readBin(raw[out_start + 1:8], "integer", size = 8, endian = "little") == nlabels)
  raw <- raw[seq_len(out_start)]
  raw <- c(raw, writeBin(c(0L, 0L), raw(), size = 4, endian = "little"),      # m = 0 (int64)
           writeBin(c(dim, 0L), raw(), size = 4, endian = "little"))          # n = dim (int64)
  con <- file(out_bin, "wb"); writeBin(raw, con); close(con)
  out_bin
}


testthat::test_that("supervised training on a file without labels gives an error", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  msg <- f4_error(f4_train(testthat::test_path("example_text.txt"), td))
  testthat::expect_true(!is.na(msg))
  testthat::expect_match(msg, "__label__", fixed = TRUE)
  # main.cc creates an empty m.bin to check that it can be written; no model is saved into it
  bin <- file.path(td, "m.bin")
  testthat::expect_true(!file.exists(bin) || file.size(bin) == 0)
})


testthat::test_that("the error is the same for 1 and several threads and for every loss", {
  testthat::skip_if_not(f4_check_exists(), "the old code saves a model that aborts R")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  input <- testthat::test_path("example_text.txt")
  msgs <- c(vapply(c(1, 2, 4), function(th) f4_error(f4_train(input, td, thread = th)), ""),
            vapply(c("softmax", "ns", "hs", "ova"),
                   function(l) f4_error(f4_train(input, td, loss = l)), ""))
  testthat::expect_false(anyNA(msgs))
  testthat::expect_length(unique(msgs), 1)
})


testthat::test_that("training errors exactly when no label reaches minCountLabel (reference rule)", {
  testthat::skip_if_not(f4_check_exists(), "the old code saves a model that aborts R")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  set.seed(1)
  words <- c("apple", "pear", "plum", "fig", "kiwi")
  # label counts 0, 1, 2 and 3 (ties between the two labels at 1 and 2), with the
  # default and a custom label prefix; one label per line (a line that repeats a
  # label more often than there are labels trips a debug-build assertion in
  # Model::update() that is not part of this test)
  for (prefix in c("__label__", "#lab#")) {
    for (nlab in 0:3) {
      lines <- vapply(1:6, function(i) paste(sample(words, 4, replace = TRUE), collapse = " "), "")
      if (nlab > 0) {
        lab <- paste0(prefix, c("a", "b"))
        ia <- seq_len(nlab); ib <- 3 + seq_len(min(nlab, 2))
        lines[ia] <- paste(lab[1], lines[ia])
        lines[ib] <- paste(lab[2], lines[ib])
      }
      f <- file.path(td, "in.txt"); writeLines(lines, f)
      # minCountLabel below, at and above the label counts
      for (mcl in 0:4) {
        expected_n <- f4_expected_nlabels(lines, prefix, mcl)
        msg <- f4_error(f4_train(f, td, label = prefix, minCountLabel = mcl))
        info <- sprintf("prefix %s, label count %d, minCountLabel %d", prefix, nlab, mcl)
        if (expected_n == 0) {
          testthat::expect_true(!is.na(msg), info = info)
          testthat::expect_match(msg, prefix, fixed = TRUE, info = info)
        } else {
          testthat::expect_true(is.na(msg), info = paste(info, msg))
          # the saved model predicts one of the kept labels for every line
          pred <- f4_predict(file.path(td, "m.bin"), f, td)
          testthat::expect_length(pred, length(lines))
          testthat::expect_true(all(startsWith(pred, prefix)), info = info)
        }
      }
    }
  }
})


testthat::test_that("a labeled file trains and predicts as before", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  testthat::expect_error(f4_train(testthat::test_path("cooking_supervised.txt"), td), NA)
  pred <- f4_predict(file.path(td, "m.bin"), testthat::test_path("cooking_valid.txt"), td)
  testthat::expect_length(pred, 15)
  testthat::expect_true(all(startsWith(pred, "__label__")))
})


testthat::test_that("predicting with a saved model without labels gives an error", {
  testthat::skip_if_not(f4_check_exists(), "the old code aborts R on predict")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  f4_train(testthat::test_path("cooking_supervised.txt"), td)
  bin0 <- f4_zero_label_model(file.path(td, "m.bin"), file.path(td, "m0.bin"))
  msg <- f4_error(f4_predict(bin0, testthat::test_path("cooking_valid.txt"), td))
  testthat::expect_true(!is.na(msg))
  testthat::expect_match(msg, "no labels", fixed = TRUE)
  # the other model commands still read the file
  testthat::expect_error(
    fasttext_interface(list(command = "dump", model = bin0, option = "args"),
                       path_output = file.path(td, "d.txt")), NA)
})
