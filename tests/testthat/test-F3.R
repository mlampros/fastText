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

# Reference rule written in R from what training reads, not from the C++ check:
# - the input matrix has nwords + bucket rows, so a bucket below 0 is never valid
#   (parseArgs() sets it to 0 when wordNgrams <= 1 and maxn == 0);
# - an n-gram row is hash %% bucket, so bucket must be at least 1 when n-grams are hashed;
# - word n-grams are hashed only for supervised lines (the skipgram / cbow line
#   reader keeps word ids only);
# - character n-grams: every length n = 1, 2, ... of a word with n >= minn and
#   n <= maxn, both compared as unsigned numbers (a negative value is huge).
f3_expected_bad <- function(command, thread, dim, bucket, wordNgrams, maxn, minn) {
  if (wordNgrams <= 1 && maxn == 0) bucket <- 0
  unsigned <- function(x) if (x < 0) Inf else x
  lens <- 1:20   # n-gram lengths of a 18-letter word with its "<" and ">"
  char_ngrams <- any(lens >= unsigned(minn) & lens <= unsigned(maxn))
  word_ngrams <- command == "supervised" && wordNgrams > 1
  c(thread = thread < 1, dim = dim < 0,
    bucket = bucket < 0 || ((char_ngrams || word_ngrams) && bucket < 1))
}

# TRUE when negative buckets are refused (a negative bucket with no n-gram hashed
# aborts R on code without that check)
f3_negative_bucket_checked <- function() {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  f3_checks_exist() &&
    grepl("not be negative", f3_error(f3_train(td, bucket = -1, wordNgrams = 2)), fixed = TRUE)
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


testthat::test_that("skipgram and cbow ignore wordNgrams, so bucket = 0 without character n-grams trains as before", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  for (cmd in c("skipgram", "cbow")) {
    for (wng in c(2, 3)) {
      out <- file.path(td, paste0(cmd, wng))
      testthat::expect_error(f3_train(td, command = cmd, output = out, wordNgrams = wng,
                                      maxn = 0, bucket = 0), NA)
      # the model holds one vector per word and no n-gram row
      vec <- readLines(paste0(out, ".vec"))
      testthat::expect_identical(length(vec) - 1L, as.integer(strsplit(vec[1], " ")[[1]][1]))
    }
  }
  # bucket = 0 is still refused when the supervised model hashes word n-grams
  testthat::expect_error(f3_train(td, bucket = 0, wordNgrams = 2), "'bucket'")
})


testthat::test_that("a negative bucket gives an error naming the argument", {
  testthat::skip_if_not(f3_checks_exist(), "the old code aborts R on a negative bucket")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  testthat::expect_error(f3_train(td, bucket = -1, wordNgrams = 2), "'bucket' argument must not be negative")
  testthat::expect_error(f3_train(td, bucket = -1, maxn = 3), "'bucket' argument must not be negative")
})


testthat::test_that("a negative bucket with no n-gram hashed gives an error instead of aborting R", {
  testthat::skip_if_not(f3_negative_bucket_checked(), "the old code aborts R on these calls")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  # maxn != 0 keeps the bucket, but minn > maxn or minn < 0 builds no character n-gram
  for (cmd in c("supervised", "skipgram", "cbow")) {
    testthat::expect_error(f3_train(td, command = cmd, minn = 5, maxn = 4, bucket = -1), "'bucket'")
    testthat::expect_error(f3_train(td, command = cmd, minn = -1, maxn = 3, bucket = -1), "'bucket'")
  }
  # skipgram / cbow keep the bucket with wordNgrams > 1 but hash no word n-gram
  testthat::expect_error(f3_train(td, command = "skipgram", wordNgrams = 2, maxn = 0, bucket = -1), "'bucket'")
  testthat::expect_error(f3_train(td, command = "cbow", wordNgrams = 2, maxn = 0, bucket = -1), "'bucket'")
  # at the bound: bucket = 0 is valid in the same calls
  testthat::expect_error(f3_train(td, command = "skipgram", minn = 5, maxn = 4, bucket = 0), NA)
  testthat::expect_error(f3_train(td, command = "skipgram", wordNgrams = 2, maxn = 0, bucket = 0), NA)
  # without n-grams the bucket is ignored (set to 0), so -1 still trains
  testthat::expect_error(f3_train(td, command = "skipgram", wordNgrams = 1, maxn = 0, bucket = -1), NA)
})


testthat::test_that("argument checks agree with a reference rule written in R over a grid", {
  testthat::skip_if_not(f3_negative_bucket_checked(), "the old code hangs or aborts R on part of the grid")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  # skipgram and cbow share the argument rule (cbow has its own tests above)
  grid <- expand.grid(command = c("supervised", "skipgram"), thread = c(-1, 0, 1, 2),
                      dim = c(-1, 0, 2), bucket = c(-1, 0, 1, 10), wordNgrams = c(1, 2),
                      maxn = c(-1, 0, 3), minn = c(-1, 3, 5), stringsAsFactors = FALSE)
  # keep the grid small (each valid row trains a model): every bucket / n-gram
  # combination at the bounds -1, 0, 1, then bucket 10, thread and dim on their own
  keep <- (grid$dim == 2 & grid$thread == 1 & (grid$bucket != 10 | grid$minn == 3)) |
          (grid$bucket == 10 & grid$wordNgrams == 1 & grid$maxn == 0 & grid$minn == 3)
  grid <- grid[keep, ]
  for (i in seq_len(nrow(grid))) {
    g <- grid[i, ]
    bad <- f3_expected_bad(g$command, g$thread, g$dim, g$bucket, g$wordNgrams, g$maxn, g$minn)
    msg <- f3_error(f3_train(td, command = g$command, thread = g$thread, dim = g$dim,
                             bucket = g$bucket, wordNgrams = g$wordNgrams, maxn = g$maxn,
                             minn = g$minn))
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
