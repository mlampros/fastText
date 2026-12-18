# Training: invalid arguments (thread < 1, dim < 0, bucket < 1 with n-grams)
# must give an R error instead of hanging or aborting R, and training must
# stop when R is interrupted (user interrupt or a time limit).

f3_train_file <- testthat::test_path("cooking_supervised.txt")

# skipgram / cbow use loss = "hs" here: the default "ns" fills a table of 1e7
# negatives per thread, which takes seconds in a debug build; for the same reason
# the bucket is 1000 unless a test sets it (the default is 2e6 rows)
f3_train <- function(dir, ...) {
  prm <- utils::modifyList(list(command = "supervised", input = f3_train_file,
                                output = file.path(dir, "m"), dim = 5, epoch = 1,
                                verbose = 0, thread = 1, bucket = 1000), list(...))
  if (prm$command != "supervised" && is.null(prm$loss)) prm$loss <- "hs"
  fasttext_interface(prm, MilliSecs = 5)
}

f3_error <- function(expr) {
  tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
}

# On code without the argument checks, thread = 0 never returns and bucket = 0
# with n-grams aborts R (integer division by zero). dim = -5 is safe on both
# sides: the checked code names the argument, the old code gives a vector-size
# error. The calls that hang or abort the old code only run when the checks exist.
f3_checks_exist <- function() {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  grepl("'dim'", f3_error(f3_train(td, dim = -5)), fixed = TRUE)
}

# Reference rule written in R: which training arguments are invalid.
f3_expected_bad <- function(command, thread, dim, bucket, wordNgrams, maxn, minn) {
  # character n-gram lengths are compared as unsigned numbers in the C++ code: a
  # negative maxn means no upper limit, a negative minn means no n-gram at all
  uses_char <- maxn != 0 && minn >= 0 && (maxn < 0 || minn <= maxn)
  uses_ngrams <- wordNgrams > 1 || uses_char
  c(thread = thread < 1, dim = dim < 0, bucket = uses_ngrams && bucket < 1)
}


testthat::test_that("a negative dim gives an error naming the argument", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  for (d in c(-5, -1)) {
    testthat::expect_error(f3_train(td, dim = d), "'dim'")
  }
  # dim = 0 and dim = 1 keep working as before
  for (d in c(0, 1)) {
    testthat::expect_error(f3_train(td, dim = d), NA)
  }
})


testthat::test_that("thread below 1 gives an error instead of hanging", {
  testthat::skip_if_not(f3_checks_exist(), "the old code hangs on thread < 1")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  for (cmd in c("supervised", "skipgram", "cbow")) {
    for (th in c(-1, 0)) {
      testthat::expect_error(f3_train(td, command = cmd, thread = th), "'thread'")
    }
    testthat::expect_error(f3_train(td, command = cmd, thread = 1), NA)
  }
})


testthat::test_that("bucket below 1 with word or character n-grams gives an error instead of aborting R", {
  testthat::skip_if_not(f3_checks_exist(), "the old code aborts R on bucket = 0 with n-grams")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  testthat::expect_error(f3_train(td, bucket = 0, wordNgrams = 2), "'bucket'")
  testthat::expect_error(f3_train(td, bucket = -1, wordNgrams = 2), "'bucket'")
  testthat::expect_error(f3_train(td, command = "skipgram", bucket = 0), "'bucket'")
  testthat::expect_error(f3_train(td, bucket = 0, maxn = 3), "'bucket'")
  # without n-grams the bucket is not used (set to 0 internally), as before
  testthat::expect_error(f3_train(td, bucket = 0, wordNgrams = 1), NA)
  testthat::expect_error(f3_train(td, bucket = -1, wordNgrams = 1), NA)
  testthat::expect_error(f3_train(td, command = "skipgram", bucket = 0, maxn = 0), NA)
  # character n-grams with minn > maxn produce no n-gram: the bucket is not used
  testthat::expect_error(f3_train(td, command = "skipgram", bucket = 0, minn = 5, maxn = 4), NA)
  # a negative minn builds no n-gram; a negative maxn means no upper length limit
  testthat::expect_error(f3_train(td, command = "skipgram", bucket = 0, minn = -1, maxn = 3), NA)
  testthat::expect_error(f3_train(td, command = "skipgram", bucket = 0, minn = 3, maxn = -1), "'bucket'")
  # bucket = 1 with n-grams is valid
  testthat::expect_error(f3_train(td, bucket = 1, wordNgrams = 2), NA)
})


testthat::test_that("argument checks agree with a reference rule written in R over a grid", {
  testthat::skip_if_not(f3_checks_exist(), "the old code hangs or aborts R on part of the grid")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  grid <- expand.grid(command = c("supervised", "skipgram"), thread = c(-1, 0, 1, 2),
                      dim = c(-1, 0, 2), bucket = c(-1, 0, 1, 10), wordNgrams = c(1, 2),
                      maxn = c(-1, 0, 3), stringsAsFactors = FALSE)
  # keep the grid small: every bucket / n-gram combination, thread and dim on their own
  keep <- (grid$dim == 2 & grid$thread == 1) |
          (grid$bucket == 10 & grid$wordNgrams == 1 & grid$maxn == 0)
  grid <- grid[keep, ]
  for (i in seq_len(nrow(grid))) {
    g <- grid[i, ]
    minn <- if (g$command == "supervised") 0 else 3
    bad <- f3_expected_bad(g$command, g$thread, g$dim, g$bucket, g$wordNgrams, g$maxn, minn)
    msg <- f3_error(f3_train(td, command = g$command, thread = g$thread, dim = g$dim,
                             bucket = g$bucket, wordNgrams = g$wordNgrams, maxn = g$maxn,
                             minn = minn))
    label <- paste(names(g), unlist(g), sep = " = ", collapse = ", ")
    if (any(bad)) {
      first_bad <- names(bad)[bad][1]
      testthat::expect_true(grepl(paste0("'", first_bad, "'"), msg, fixed = TRUE),
                            label = paste(label, "->", msg))
    } else {
      testthat::expect_true(is.na(msg), label = paste(label, "->", msg))
    }
  }
})


testthat::test_that("NA and Inf thread values still give an error", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  testthat::expect_error(f3_train(td, thread = NA))
  testthat::expect_error(f3_train(td, thread = Inf))
})


testthat::test_that("the argument checks give the same result with 1 and several threads", {
  testthat::skip_if_not(f3_checks_exist(), "the old code aborts R on bucket = 0 with n-grams")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  e1 <- f3_error(f3_train(td, thread = 1, bucket = 0, wordNgrams = 2))
  e4 <- f3_error(f3_train(td, thread = 4, bucket = 0, wordNgrams = 2))
  testthat::expect_identical(e1, e4)
  testthat::expect_false(is.na(e1))
  e1 <- f3_error(f3_train(td, thread = 1, dim = -2))
  e4 <- f3_error(f3_train(td, thread = 4, dim = -2))
  testthat::expect_identical(e1, e4)
})


testthat::test_that("valid training is unchanged: 1 thread is reproducible, several threads give the same dictionary", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  vecs <- function(prefix) {
    v <- readLines(paste0(prefix, ".vec"))
    v[-1]
  }
  dump_dict <- function(model) {
    out <- tempfile(fileext = ".txt"); on.exit(unlink(out))
    fasttext_interface(list(command = "dump", model = model, option = "dict"), path_output = out)
    readLines(out)
  }
  f3_train(td, output = file.path(td, "a"), thread = 1, wordNgrams = 2, epoch = 3)
  f3_train(td, output = file.path(td, "b"), thread = 1, wordNgrams = 2, epoch = 3)
  f3_train(td, output = file.path(td, "c"), thread = 4, wordNgrams = 2, epoch = 3)
  testthat::expect_identical(vecs(file.path(td, "a")), vecs(file.path(td, "b")))
  # multi-threaded training updates shared weights without locks (by design), so
  # only the dictionary is compared across thread counts
  testthat::expect_identical(dump_dict(file.path(td, "a.bin")), dump_dict(file.path(td, "c.bin")))
  testthat::expect_identical(length(vecs(file.path(td, "c"))), length(vecs(file.path(td, "a"))))
})


testthat::test_that("training stops with an error when the R time limit is reached (1 and several threads)", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  big <- file.path(td, "big.txt")
  writeLines(rep(readLines(f3_train_file), length.out = 10000), big)
  for (th in c(1, 4)) {
    t0 <- Sys.time()
    msg <- local({
      on.exit(setTimeLimit(), add = TRUE)
      setTimeLimit(elapsed = 0.5, transient = TRUE)
      f3_error(f3_train(td, input = big, dim = 50, epoch = 5 * th, thread = th))
    })
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    testthat::expect_match(msg, "interrupted", label = paste("thread", th, "->", msg))
    testthat::expect_lt(elapsed, 30)
  }
})
