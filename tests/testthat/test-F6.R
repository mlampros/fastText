
# The progress-log file written during training ('path_output') must give the
# progress with one decimal, exactly as the console line of the same call does.
# Before, the file used one significant digit: 45.3% was written as "5e+01%"
# and 100% as "1e+02%".

f6_train <- function(dir, thread = 1, copies = 20) {
  log_file <- file.path(dir, paste0("log_", thread, ".txt"))
  # several copies of the fixture: with 1 copy an optimised build can end training
  # after only a few log lines
  input <- file.path(dir, paste0("input_", thread, ".txt"))
  writeLines(rep(readLines(testthat::test_path("cooking_supervised.txt")), copies), input)
  console <- utils::capture.output(
    fasttext_interface(list(command = "supervised",
                            input = input,
                            output = file.path(dir, paste0("m_", thread)), dim = 5,
                            verbose = 2, thread = thread, epoch = 20, bucket = 1000),
                       path_output = log_file, MilliSecs = 1))
  console <- unlist(strsplit(console, "\r", fixed = TRUE))
  list(file = readLines(log_file),
       console = grep("^Progress:", console, value = TRUE),
       log_file = log_file)
}

f6_progress_field <- function(lines) sub("%.*$", "%", lines)

f6_progress_value <- function(lines) {
  as.numeric(sub("^Progress: *([^%]*)%.*$", "\\1", lines))
}

f6_field <- function(lines, name) {
  as.numeric(sub(paste0("^.* ", name, ": *([^ ]+).*$"), "\\1", lines))
}

test_that("the log file gives the same progress as the console line", {
  dir <- tempfile(); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  res <- f6_train(dir)
  expect_gt(length(res$file), 2)
  expect_equal(length(res$file), length(res$console))
  # identity: each printInfo() call writes one file line and one console line
  expect_identical(f6_progress_field(res$file), f6_progress_field(res$console))
  # the last line is the final call with progress 1
  expect_identical(f6_progress_field(res$file[length(res$file)]), "Progress: 100.0%")
  expect_false(any(grepl("e\\+", f6_progress_field(res$file))))
})

test_that("every progress value has one decimal and lies in [0, 100.x]", {
  dir <- tempfile(); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  # a longer training: the 1 ms sleep can take 15 ms or more (e.g. on Windows), and
  # with a short one the first log line can already be past 10%
  res <- f6_train(dir, copies = 200)
  p <- f6_progress_value(res$file)
  expect_false(anyNA(p))
  # base-R reference: a 1-decimal number of width 5, as sprintf("%5.1f") writes it
  expect_identical(f6_progress_field(res$file), paste0("Progress: ", sprintf("%5.1f", p), "%"))
  expect_true(all(p >= 0))
  # a progress never passes 100%, even when the workers count past the end
  expect_true(all(p <= 100))
  # non-decreasing during training (the last, final line is always 100.0)
  p_run <- p[-length(p)]
  expect_identical(p_run, cummax(p_run))
  # bounds of the formatting: below 10, between 10 and 100, and exactly 100
  expect_true(any(p < 10))
  expect_true(any(p >= 10 & p < 100))
  expect_equal(p[length(p)], 100)
})

test_that("learning rate and loss in the log file are unchanged", {
  dir <- tempfile(); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  res <- f6_train(dir)
  for (name in c("lr", "loss")) {
    v_file <- f6_field(res$file, name)
    v_con <- f6_field(res$console, name)
    expect_false(anyNA(v_file))
    # same value: 6 significant digits in the file, 6 decimals on the console
    expect_true(all(abs(v_file - v_con) <= 1e-6 + 1e-5 * abs(v_con)))
    # the file keeps the default (6 significant digit) notation
    tok <- sub(paste0("^.* ", name, ": *([^ ]+).*$"), "\\1", res$file)
    expect_identical(tok, sprintf("%.6g", v_file))
  }
})

test_that("plot_progress_logs() reads the 1-decimal progress", {
  dir <- tempfile(); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  res <- f6_train(dir)
  df <- plot_progress_logs(res$log_file, plot = FALSE)
  expect_true(is.numeric(df$progress))
  expect_false(anyNA(df$progress))
  expect_true(all(df$progress %in% f6_progress_value(res$file)))
  expect_true(100 %in% df$progress)
  # values between whole-number steps are kept (before, all of 10..99 were 10, 20, ...)
  expect_true(any(df$progress >= 10 & df$progress %% 10 != 0))
})

# A short input: the workers count their last lines past the end while the main
# thread sleeps, so before the fix a line after the sleep could say e.g. 104.3%
# (with a negative learning rate) and then drop back to 100.0% on the last line.
f6_train_short <- function(dir, thread, run) {
  log_file <- file.path(dir, paste0("short_", thread, "_", run, ".txt"))
  console <- utils::capture.output(
    fasttext_interface(list(command = "supervised",
                            input = testthat::test_path("cooking_supervised.txt"),
                            output = file.path(dir, paste0("ms_", thread, "_", run)), dim = 5,
                            verbose = 2, thread = thread, epoch = 5, bucket = 1000),
                       path_output = log_file, MilliSecs = 1))
  console <- unlist(strsplit(console, "\r", fixed = TRUE))
  list(file = readLines(log_file), console = grep("^Progress:", console, value = TRUE))
}

# at most 2 threads (CRAN allows at most 2 cores during checks)
test_that("progress stops at 100% and the learning rate at 0 (1 and 2 threads)", {
  dir <- tempfile(); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  for (thread in c(1, 2)) {
    for (run in 1:3) {
      res <- f6_train_short(dir, thread, run)
      p <- f6_progress_value(res$file)
      lr <- f6_field(res$file, "lr")
      expect_false(anyNA(p))
      expect_true(all(p >= 0 & p <= 100))
      # non-decreasing up to the final line, which is exactly 100.0%
      expect_identical(p, cummax(p))
      expect_identical(f6_progress_field(res$file[length(res$file)]), "Progress: 100.0%")
      # lr = lr0 * (1 - progress) is never negative
      expect_true(all(lr >= 0))
      # the console shows the same progress
      expect_identical(f6_progress_field(res$file), f6_progress_field(res$console))
    }
  }
})

test_that("1 thread and 2 threads write the same log format", {
  dir <- tempfile(); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  for (thread in c(1, 2)) {
    res <- f6_train(dir, thread = thread)
    p <- f6_progress_value(res$file)
    expect_false(anyNA(p))
    expect_identical(f6_progress_field(res$file), paste0("Progress: ", sprintf("%5.1f", p), "%"))
    expect_identical(f6_progress_field(res$file), f6_progress_field(res$console))
    expect_equal(p[length(p)], 100)
  }
})
