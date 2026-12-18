
# Commands that read 'path_input' or write 'path_output' must give an R error when
# the input file cannot be opened or the output file cannot be created. Before,
# a missing input file gave an empty output file and an output file in a folder
# that does not exist was silently not written.

f7_dir <- function() {
  dir <- tempfile("f7_")
  dir.create(dir)
  dir
}

f7_train <- function(dir, thread = 1, name = "m") {
  fasttext_interface(list(command = "supervised",
                          input = testthat::test_path("cooking_supervised.txt"),
                          output = file.path(dir, name), dim = 5, epoch = 2,
                          verbose = 0, thread = thread, bucket = 1000))
  file.path(dir, paste0(name, ".bin"))
}

f7_run <- function(params, ...) {
  utils::capture.output(res <- fasttext_interface(params, ...))
  invisible(res)
}

test_that("a missing input file gives an error and leaves an existing output file", {
  dir <- f7_dir(); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  model <- f7_train(dir)
  missing_in <- file.path(dir, "NOFILE.txt")
  for (cmd in c("print-word-vectors", "print-sentence-vectors", "analogies")) {
    out <- file.path(dir, paste0(cmd, ".txt"))
    writeLines("previous output", out)
    params <- list(command = cmd, model = model)
    if (cmd == "analogies") params$k <- 1
    expect_error(f7_run(params, path_input = missing_in, path_output = out),
                 "Input file cannot be opened", info = cmd)
    # the input is checked before the output file is removed or rewritten
    expect_identical(readLines(out), "previous output", info = cmd)
  }
})

test_that("an output file in a folder that does not exist gives an error", {
  dir <- f7_dir(); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  model <- f7_train(dir)
  bad_out <- file.path(dir, "nodir", "out.txt")
  calls <- list(
    predict = list(list(command = "predict", model = model,
                        test_data = testthat::test_path("cooking_valid.txt")),
                   path_output = bad_out),
    `predict-prob` = list(list(command = "predict-prob", model = model,
                               test_data = testthat::test_path("cooking_valid.txt"), k = 2),
                          path_output = bad_out),
    `test-label` = list(list(command = "test-label", model = model,
                             test_data = testthat::test_path("cooking_valid.txt")),
                        path_output = bad_out),
    `print-word-vectors` = list(list(command = "print-word-vectors", model = model),
                                path_input = testthat::test_path("queries.txt"),
                                path_output = bad_out),
    `print-sentence-vectors` = list(list(command = "print-sentence-vectors", model = model),
                                    path_input = testthat::test_path("text_sentence.txt"),
                                    path_output = bad_out),
    `print-ngrams` = list(list(command = "print-ngrams", model = model, word = "sauce"),
                          path_output = bad_out),
    nn = list(list(command = "nn", model = model, k = 3, query_word = "sauce"),
              path_output = bad_out),
    analogies = list(list(command = "analogies", model = model, k = 1),
                     path_input = testthat::test_path("analogy_queries.txt"),
                     path_output = bad_out),
    dump = list(list(command = "dump", model = model, option = "dict"),
                path_output = bad_out))
  for (cmd in names(calls)) {
    expect_error(do.call(f7_run, calls[[cmd]]), "Output file cannot be opened", info = cmd)
    expect_false(file.exists(bad_out), info = cmd)
  }
  # a folder given as the output file cannot be opened for writing either
  expect_error(f7_run(list(command = "predict", model = model,
                           test_data = testthat::test_path("cooking_valid.txt")),
                      path_output = dir),
               "Output file cannot be opened")
})

test_that("commands without an output file still work", {
  dir <- f7_dir(); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  model <- f7_train(dir)
  # 'test' and 'test-label' print to the console when path_output is ""
  for (cmd in c("test", "test-label")) {
    out <- utils::capture.output(
      fasttext_interface(list(command = cmd, model = model,
                              test_data = testthat::test_path("cooking_valid.txt")),
                         path_output = ""))
    expect_true(any(grepl("^N\\s+[0-9]+$", out)), info = cmd)
  }
  # 'print-ngrams' prints to the console when path_output is ""
  out <- utils::capture.output(
    fasttext_interface(list(command = "print-ngrams", model = model, word = "sauce"),
                       path_output = ""))
  expect_true(any(grepl("^sauce ", out)))
})

test_that("valid files give the expected output (base-R reference)", {
  dir <- f7_dir(); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  model <- f7_train(dir)
  # print-word-vectors: one line per query word, the word followed by 'dim' numbers
  words_in <- scan(testthat::test_path("queries.txt"), what = "", quiet = TRUE)
  out <- file.path(dir, "wv.txt")
  f7_run(list(command = "print-word-vectors", model = model),
         path_input = testthat::test_path("queries.txt"), path_output = out)
  wv <- strsplit(trimws(readLines(out)), " ", fixed = TRUE)
  expect_identical(vapply(wv, `[`, "", 1), words_in)
  expect_true(all(lengths(wv) == 6))
  # predict: one line per input line
  out_p <- file.path(dir, "pred.txt")
  f7_run(list(command = "predict", model = model,
              test_data = testthat::test_path("cooking_valid.txt")), path_output = out_p)
  expect_length(readLines(out_p), length(readLines(testthat::test_path("cooking_valid.txt"))))
  # remove_previous_file = FALSE appends to an existing output file
  expect_warning(f7_run(list(command = "predict", model = model,
                             test_data = testthat::test_path("cooking_valid.txt")),
                        path_output = out_p, remove_previous_file = FALSE),
                 "already exists")
  expect_length(readLines(out_p), 2 * length(readLines(testthat::test_path("cooking_valid.txt"))))
})

# fastText's tokenizer: tokens are separated by ' ', '\t', '\v', '\f', '\r'
# (and '\0'); every '\n' adds the end-of-sentence token "</s>"
f7_reference_counts <- function(path) {
  lines <- readLines(path, warn = FALSE)
  tokens <- unlist(strsplit(lines, "[ \t\v\f\r]+"))
  tokens <- c(tokens[nzchar(tokens)], rep("</s>", length(lines)))
  tab <- table(tokens)
  stats::setNames(as.numeric(tab), names(tab))
}

f7_dump_counts <- function(model, out) {
  f7_run(list(command = "dump", model = model, option = "dict"), path_output = out)
  d <- readLines(out)
  rows <- strsplit(d[-1], " ", fixed = TRUE)
  counts <- stats::setNames(as.numeric(vapply(rows, `[`, "", 2)), vapply(rows, `[`, "", 1))
  list(n = as.integer(d[1]), counts = counts[order(names(counts))])
}

test_that("dump through a checked output file matches a base-R word count for 1 and 2 threads", {
  dir <- f7_dir(); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  ref <- f7_reference_counts(testthat::test_path("cooking_supervised.txt"))
  ref <- ref[order(names(ref))]
  # the input has repeated words and ties in their counts
  expect_true(any(ref > 1))
  expect_true(any(duplicated(ref)))
  d1 <- f7_dump_counts(f7_train(dir, thread = 1, name = "m1"), file.path(dir, "d1.txt"))
  d2 <- f7_dump_counts(f7_train(dir, thread = 2, name = "m2"), file.path(dir, "d2.txt"))
  expect_identical(d1$n, length(ref))
  expect_identical(d1$counts, ref)
  # the dictionary does not depend on the number of training threads
  expect_identical(d1, d2)
})
