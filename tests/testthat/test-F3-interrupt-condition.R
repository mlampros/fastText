# Stopping a training from R must keep R's own condition: a user interrupt stays an
# interrupt (so try() and tryCatch(error = ) do not swallow it and a loop stops), and
# an R time limit gives R's usual catchable error without printing anything.
# The tests train with at most 2 threads (CRAN allows at most 2 cores).

f3i_train_file <- testthat::test_path("cooking_supervised.txt")

f3i_big_input <- function(dir) {
  big <- file.path(dir, "big.txt")
  writeLines(rep(readLines(f3i_train_file), length.out = 10000), big)
  big
}

f3i_train <- function(dir, input, thread, epoch) {
  fasttext_interface(list(command = "supervised", input = input,
                          output = file.path(dir, "m"), dim = 50, epoch = epoch,
                          verbose = 0, thread = thread, bucket = 1000), MilliSecs = 5)
}


testthat::test_that("an R time limit stops training with R's catchable error and prints nothing", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  big <- f3i_big_input(td)
  for (th in c(1, 2)) {
    t0 <- Sys.time()
    printed <- utils::capture.output(type = "message", {
      res <- local({
        on.exit(setTimeLimit(), add = TRUE)
        setTimeLimit(elapsed = 0.5, transient = TRUE)
        # many epochs: the training must not finish before the limit on a fast machine
        tryCatch({ f3i_train(td, big, thread = th, epoch = 500 * th); "finished" },
                 error = function(e) conditionMessage(e))
      })
    })
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    testthat::expect_match(res, "reached elapsed time limit", fixed = TRUE, label = paste("thread", th, "->", res))
    testthat::expect_identical(printed, character(0), label = paste("thread", th, "console output"))
    testthat::expect_lt(elapsed, 30)
  }
})


# TRUE when this R process ignores SIGINT: R keeps a SIG_IGN it inherits (for example
# when it is started as a background or batch job), and then no signal reaches it.
# Linux only (/proc); NA elsewhere.
f3i_sigint_ignored <- function() {
  status <- "/proc/self/status"
  if (!file.exists(status)) return(NA)
  line <- grep("^SigIgn:", readLines(status, warn = FALSE), value = TRUE)
  if (length(line) != 1L) return(NA)
  mask <- trimws(sub("^SigIgn:", "", line))
  # SIGINT is signal 2: bit value 2 of the last hexadecimal digit of the mask
  last <- strtoi(substring(mask, nchar(mask)), 16L)
  if (is.na(last)) return(NA)
  bitwAnd(last, 2L) != 0L
}


testthat::test_that("a user interrupt during training stays an R interrupt (1 and 2 threads)", {
  # the interrupt (SIGINT, as from Ctrl+C) is sent by a forked R process: not on CRAN,
  # and only where this R process can receive SIGINT
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")
  testthat::skip_if(isTRUE(f3i_sigint_ignored()), "SIGINT is ignored in this R process")
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  big <- f3i_big_input(td)
  pid <- Sys.getpid()
  for (th in c(1, 2)) {
    t0 <- Sys.time()
    res <- local({
      # safety net: code that cannot be interrupted stops at the time limit instead
      on.exit(setTimeLimit(), add = TRUE)
      setTimeLimit(elapsed = 20, transient = TRUE)
      job <- parallel::mcparallel({ Sys.sleep(0.5); tools::pskill(pid, tools::SIGINT) },
                                  silent = TRUE)
      on.exit(parallel::mccollect(job, wait = TRUE), add = TRUE)
      tryCatch({ f3i_train(td, big, thread = th, epoch = 500); "finished" },
               interrupt = function(i) "interrupt",
               error = function(e) paste("error:", conditionMessage(e)))
    })
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    testthat::expect_identical(res, "interrupt", label = paste("thread", th))
    testthat::expect_lt(elapsed, 15)
  }
})
