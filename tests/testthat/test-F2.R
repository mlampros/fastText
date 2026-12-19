
# fasttext_interface(): command-line building (number format, predict/test
# argument order, missing parameters, log-file warning for training)

f2_train_file <- testthat::test_path("cooking_supervised.txt")
f2_valid_file <- testthat::test_path("cooking_valid.txt")

f2_train <- function(dir, ...) {
  prm <- utils::modifyList(list(command = "supervised", input = f2_train_file,
                                output = file.path(dir, "m"), dim = 5, epoch = 1,
                                verbose = 0, thread = 1), list(...))
  fasttext_interface(prm)
}

f2_dump_arg <- function(model, name) {
  out <- tempfile(fileext = ".txt")
  on.exit(unlink(out))
  fasttext_interface(list(command = "dump", model = model, option = "args"), path_output = out)
  ln <- grep(paste0("^", name, " "), readLines(out), value = TRUE)
  sub(paste0("^", name, " "), "", ln)
}


testthat::test_that("whole numbers of 1e5 and more reach the model unchanged (read back with dump)", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  for (b in c(99999, 1e5, 1e6, 2e6)) {
    args <- f2_train(td, bucket = b, wordNgrams = 2, minCount = 1)
    testthat::expect_identical(args[which(args == "-bucket") + 1L],
                               format(b, scientific = FALSE))
    testthat::expect_identical(f2_dump_arg(file.path(td, "m.bin"), "bucket"),
                               format(b, scientific = FALSE))
  }
})


testthat::test_that("number formatting below, at and above 1e5, integers, fractions and the threshold", {
  fmt <- function(x) {
    td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
    args <- f2_train(td, lrUpdateRate = x)
    args[which(args == "-lrUpdateRate") + 1L]
  }
  # below 1e5: unchanged from as.character()
  testthat::expect_identical(fmt(99999), "99999")
  testthat::expect_identical(fmt(1), "1")
  # at 1e5 (as.character() gives "1e+05") and above
  testthat::expect_identical(fmt(1e5), "100000")
  testthat::expect_identical(fmt(100001), "100001")
  testthat::expect_identical(fmt(2e5), "200000")
  testthat::expect_identical(fmt(1000000L), "1000000")
  # fractions keep as.character() (std::stod() reads the exponent form)
  for (x in c(0.05, 1e-5, 0.1, 1 / 3)) {
    td <- tempfile(); dir.create(td)
    args <- f2_train(td, lr = x)
    unlink(td, recursive = TRUE)
    testthat::expect_identical(args[which(args == "-lr") + 1L], as.character(x))
    testthat::expect_equal(as.numeric(args[which(args == "-lr") + 1L]), x)
  }
})


testthat::test_that("property: every whole number on a grid is written in fixed notation that parses back exactly", {
  grid <- c(0, 1, 9, 10, 99999, 1e5, 100001, 123456, 2e5, 1e6, 2e6, 2^31 - 1)
  for (x in grid) {
    td <- tempfile(); dir.create(td)
    args <- f2_train(td, ws = x)   # 'ws' is not used by supervised training
    unlink(td, recursive = TRUE)
    v <- args[which(args == "-ws") + 1L]
    testthat::expect_false(grepl("e", v, fixed = TRUE))
    testthat::expect_identical(as.numeric(v), x)
  }
})


testthat::test_that("predict and test map model, test_data, k and th by name, not by list order", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  f2_train(td, epoch = 5)
  mdl <- file.path(td, "m.bin")
  p_ref <- file.path(td, "p_ref.txt")
  p_swp <- file.path(td, "p_swp.txt")
  p_th <- file.path(td, "p_th.txt")

  a_ref <- fasttext_interface(list(command = "predict-prob", model = mdl, test_data = f2_valid_file,
                                   k = 1, th = 0.0), path_output = p_ref)
  a_swp <- fasttext_interface(list(command = "predict-prob", th = 0.0, test_data = f2_valid_file,
                                   k = 1, model = mdl), path_output = p_swp)
  testthat::expect_identical(a_swp, a_ref)
  testthat::expect_identical(readLines(p_swp), readLines(p_ref))

  # 'th' without 'k' uses k = 1 (the documented default), not k = th
  a_th <- fasttext_interface(list(command = "predict-prob", model = mdl, test_data = f2_valid_file,
                                  th = 0.0), path_output = p_th)
  testthat::expect_identical(a_th, a_ref)
  testthat::expect_identical(readLines(p_th), readLines(p_ref))

  # the documented order gives the same arguments as before
  testthat::expect_identical(a_ref, c("fasttext", "predict-prob", mdl, f2_valid_file, "1", "0"))

  # test: the same with test_data first
  t1 <- file.path(td, "t1.txt"); t2 <- file.path(td, "t2.txt")
  fasttext_interface(list(command = "test-label", model = mdl, test_data = f2_valid_file, k = 1),
                     path_output = t1)
  fasttext_interface(list(command = "test-label", test_data = f2_valid_file, model = mdl, k = 1),
                     path_output = t2)
  testthat::expect_identical(readLines(t2), readLines(t1))
})


testthat::test_that("missing required parameters give a clear R error", {
  for (cmd in c("cbow", "skipgram", "supervised")) {
    testthat::expect_error(fasttext_interface(list(command = cmd)), "'input' and 'output'")
  }
  testthat::expect_error(fasttext_interface(list(command = "quantize")), "'input' and 'output'")
  testthat::expect_error(
    fasttext_interface(list(command = "predict", test_data = f2_valid_file), path_output = tempfile()),
    "'model' and 'test_data'")
})


testthat::test_that("training with remove_previous_file = FALSE does not warn about appending", {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  lg <- file.path(td, "log.txt")
  writeLines("PREVIOUS", lg)
  testthat::expect_no_warning(
    fasttext_interface(list(command = "supervised", input = f2_train_file, output = file.path(td, "m"),
                            dim = 5, epoch = 5, verbose = 2, thread = 1),
                       path_output = lg, MilliSecs = 5, remove_previous_file = FALSE))
  # the training log is rewritten, as documented
  testthat::expect_false("PREVIOUS" %in% readLines(lg))

  # the other commands still append, and still warn
  p <- file.path(td, "p.txt")
  writeLines("PREVIOUS", p)
  testthat::expect_warning(
    fasttext_interface(list(command = "predict", model = file.path(td, "m.bin"), test_data = f2_valid_file),
                       path_output = p, remove_previous_file = FALSE),
    "appended")
  testthat::expect_identical(readLines(p)[1], "PREVIOUS")
})
