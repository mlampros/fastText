# Changelog

## fastText 1.1.0

- I fixed the CRAN *valgrind* issue “Conditional jump or move depends on
  uninitialised value(s)”: loading a model file that is shorter than its
  header (for example an empty file) compared values that had not been
  read. Such a file gives the same R error as before (“Model file is
  truncated or corrupt!”).
- The compiled code can be called only through the registered routines
  (`R_forceSymbols()`), as CRAN asks for in the check of the *native
  routine registration*.
- I updated the links in the README.md file.

## fastText 1.0.9

CRAN release: 2026-12-19

- [`language_identification()`](https://mlampros.github.io/fastText/reference/language_identification.md)
  now returns one row per input text (or per line of an input file).
  Before, with `k = 1` a text without any label above `th` was dropped
  (the rows no longer matched the inputs, and an error was raised when
  no text passed `th`), and a text containing line breaks gave several
  rows. Results can change for these inputs: such texts now give a row
  with `NA`, and line breaks inside a text are treated as spaces.
- [`language_identification()`](https://mlampros.github.io/fastText/reference/language_identification.md)
  converts the predictions in a vectorised way for every `k` and no
  longer starts extra threads or processes; the `threads` argument is
  kept but has no effect.
- [`language_identification()`](https://mlampros.github.io/fastText/reference/language_identification.md)
  treats a character vector of more than one element always as texts (an
  element that names a file no longer causes an error), gives a clear
  error for a zero-length input, and removes its temporary files also
  when it fails.
- [`fasttext_interface()`](https://mlampros.github.io/fastText/reference/fasttext_interface.md)
  passes whole numbers of 100000 and more unchanged to fastText. Before,
  a value such as `bucket = 1000000` was written as `1e+06` and the
  model was trained with `bucket = 1` (the same for any integer
  parameter, and for `k`). Results change for such values: the model now
  uses the value that was given.
- [`fasttext_interface()`](https://mlampros.github.io/fastText/reference/fasttext_interface.md)
  maps the `model`, `test_data`, `k` and `th` parameters of the
  `predict`, `predict-prob`, `test` and `test-label` commands by name,
  so their order in the list no longer matters, and `th` without `k`
  uses `k = 1`. Calls in the documented order give the same results as
  before.
- [`fasttext_interface()`](https://mlampros.github.io/fastText/reference/fasttext_interface.md)
  gives a clear error when `input` or `output` is missing for a training
  or `quantize` command, or `model` or `test_data` for a prediction or
  test command.
- [`fasttext_interface()`](https://mlampros.github.io/fastText/reference/fasttext_interface.md)
  no longer warns that data will be appended when a training command is
  called with `remove_previous_file = FALSE`: training always rewrites
  its progress-log file, which is now documented.
- Training (`supervised`, `skipgram`, `cbow`) gives an R error for
  `thread` below 1 (before, training never returned), for a negative
  `dim` (before, an unclear vector-size error) for a negative `bucket`
  (unless n-grams are off: `wordNgrams` 1 and `maxn` 0, where the bucket
  is not used) and for `bucket = 0` when word n-grams (`supervised` with
  `wordNgrams > 1`) or character n-grams are used (before, R was
  aborted). `skipgram` and `cbow` do not use word n-grams, so their
  `wordNgrams` value does not affect this check. `quantize` with
  `retrain` also requires `thread` of at least 1. Calls that worked
  before give the same results.
- Training can now be interrupted (Ctrl+C / Esc) and stops at an R time
  limit ([`setTimeLimit()`](https://rdrr.io/r/base/setTimeLimit.html)):
  the worker threads are stopped and R’s own condition is raised, so an
  interrupt stays an interrupt
  ([`try()`](https://rdrr.io/r/base/try.html) and `tryCatch(error = )`
  do not catch it, and a loop of trainings stops) and a time limit gives
  R’s usual “reached elapsed time limit” error; the model is not saved
  (the `.bin` output file stays empty). The package now requires R 3.5.0
  or later and `Rcpp` 1.0.10 or later (the first `Rcpp` version that
  provides its unwind protection by default).
- `supervised` training gives an R error when the input has no labels
  (no word starts with the `label` prefix at least `minCountLabel`
  times). Before, a model without labels was saved and predicting with
  it aborted R. Predicting with such a model, saved by an earlier
  version, now gives an R error as well. Inputs with labels give the
  same results as before.
- Loading a truncated or corrupt model file (`.bin` or `.ftz`, for
  example from an interrupted download or copy) now gives the R error
  “Model file is truncated or corrupt!” in every command that loads a
  model, including
  [`language_identification()`](https://mlampros.github.io/fastText/reference/language_identification.md).
  Before, a file cut inside its dictionary made R loop forever while
  using more and more memory, and a file cut inside its last matrix was
  accepted with the missing values set to 0. Complete model files give
  the same results as before.
- The training progress-log file (`path_output` of
  [`fasttext_interface()`](https://mlampros.github.io/fastText/reference/fasttext_interface.md))
  now gives the progress with one decimal, as the console does. Before,
  it was written with one significant digit (for example `5e+01%` for
  45.3% and `1e+02%` for 100%), so
  [`plot_progress_logs()`](https://mlampros.github.io/fastText/reference/plot_progress_logs.md)
  returned only the steps 10, 20, …, 100 above 10%. Results change: the
  `progress` column of
  [`plot_progress_logs()`](https://mlampros.github.io/fastText/reference/plot_progress_logs.md)
  now has the precise values; learning rate and loss are written as
  before. The progress shown during training (log file and console) also
  stops at 100%: before, a line could show a value above 100% with a
  negative learning rate, when the worker threads counted their last
  lines past the end.
- [`fasttext_interface()`](https://mlampros.github.io/fastText/reference/fasttext_interface.md)
  gives an R error when the `path_input` file of `print-word-vectors`,
  `print-sentence-vectors` or `analogies` cannot be opened (“Input file
  cannot be opened”), and when the `path_output` file of any command
  except training cannot be created, for example in a folder that does
  not exist (“Output file cannot be opened”). Before, a missing input
  file gave an empty output file and an output file that could not be
  created was silently not written. A missing input file no longer
  removes an existing output file. Calls with valid files give the same
  results as before.

## fastText 1.0.8

CRAN release: 2026-05-12

- I fixed a bug in the *‘language_identification()’* function where
  input text that could be interpreted as a directory path
  (e.g. `"../.."` or `"data"` when a `data/` folder exists) caused an
  error. The fix replaces
  [`file.exists()`](https://rdrr.io/r/base/files.html) with
  `utils::file_test(op = "-f", ...)` to correctly distinguish regular
  files from directories (see Github issues:
  <https://github.com/mlampros/fastText/issues/6> and
  <https://github.com/mlampros/fastText/issues/3>)

## fastText 1.0.7

CRAN release: 2026-02-20

- I fixed the CRAN
  `warning: explicit by-copy capture of this with by-copy capture default only available with -std=c++20 or -std=gnu++20 [-Wc++20-extensions]`
  in the `/src/fasttext.cc` file

## fastText 1.0.6

CRAN release: 2026-02-10

- I fixed the CRAN *warning: implicit capture of ‘this’ via ‘\[=\]’ is
  deprecated in C++20 \[-Wdeprecated\]*

## fastText 1.0.5

CRAN release: 2026-01-09

- I fixed a DESCRIPTION field omission related to a paper ‘doi’ weblink
  and removed the `SystemRequirements` section
- I removed the “CXX_STD = CXX11” from the “Makevars” files, and the
  “\[\[Rcpp::plugins(cpp11)\]\]” from the .cpp files due to the
  following Warning from CRAN, “SystemRequirements specified C++11:
  support has been removed” (see also:
  <https://www.tidyverse.org/blog/2023/03/cran-checks-compiled-code/#note-regarding-systemrequirements-c11>)

## fastText 1.0.4

CRAN release: 2024-02-17

- I added a figure to the README.md file showing the differences between
  *static* and *contextualised* word embeddings

## fastText 1.0.3

CRAN release: 2022-10-08

- I added a test case for the *‘language_identification()’* function
  (see Github issue: <https://github.com/mlampros/fastText/issues/3>)
- I added the ‘*verbose*’ parameter to the C++ functions of the
  ‘*src/main.cc*’ file that did not take any variables as input to avoid
  the CRAN WARNING *‘function declaration isn’t a prototype
  \[-Wstrict-prototypes\]’*

## fastText 1.0.2

CRAN release: 2022-04-07

- I added the *URL* and *BugReports* fields in the *DESCRIPTION* file
- I updated the documentation of the *print_parameters()* function
- I updated the details section of the *fasttext_interface()* function
  regarding the *output* parameter which exists in the named list that
  is passed to the *list_params* parameter of the *fasttext_interface()*
  function. Although this *output* parameter is a file path (and not a
  directory name) it will be saved in both *.vec* and *.bin* file name
  extensions.

## fastText 1.0.1

CRAN release: 2021-05-27

- I fixed the **LTO** (Link Optimization Error) - Additional Issues - by
  replacing the **qnorm** variable with **qnorm_param** in the Rcpp
  files
- I modified the **quantize** function in the Rcpp file to return the
  **.ftz** file by specifying the exact file path
- I adjusted the **Examples** section of the **fasttext_interface**
  function and the **testthat tests** to account for the changes in the
  **quantize** function
- I fixed a bug of the **fasttext_interface** function related to
  parameters that do not take a value

## fastText 1.0.0

CRAN release: 2021-05-14

- I’ve added the *CITATION* file in the ‘inst’ directory
- I’ve added the **language_identification()** function
- **20-04-2021** : I’ve added the pre-trained language identification
  model **lid.176.ftz** which can be downloaded from
  <https://fasttext.cc/docs/en/language-identification.html> In the same
  website exists also the **lid.176.bin** model which is bigger in size,
  faster and slightly more accurate.
- **14-07-2019** : I fixed typos in vignette and modified the
  *plot_progress_logs()* function because it threw an error of the form
  : *line 1 did not have 11 elements* ( I added the *fill = TRUE*
  parameter to the *utils::read.table()* function to account for NA’s as
  described in the following stackoverflow issue:
  `https://stackoverflow.com/questions/18161009/issue-when-importing-dataset-error-in-scan-line-1-did-not-have-145-eleme/18161099#18161099`
