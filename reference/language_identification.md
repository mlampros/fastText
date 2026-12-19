# Language Identification using fastText

Language Identification using fastText

## Usage

``` r
language_identification(
  input_obj,
  pre_trained_language_model_path,
  k = 1,
  th = 0,
  threads = 1,
  verbose = FALSE
)
```

## Arguments

- input_obj:

  either a valid character string to a valid path where each line
  represents a different text extract or a vector of text extracts. A
  character vector of length 1 that names an existing file is read as a
  file; otherwise each element is one text extract, and line breaks
  inside an element are replaced by spaces

- pre_trained_language_model_path:

  a valid character string to the pre-trained language identification
  model path, for more info see
  https://fasttext.cc/docs/en/language-identification.html

- k:

  predict top k labels (1 by default)

- th:

  probability threshold (0.0 by default)

- threads:

  an integer specifying the number of threads. It is kept for backward
  compatibility and has no effect, because the predictions are converted
  in a vectorised way

- verbose:

  if TRUE then information will be printed out in the console

## Value

an object of class data.table with one row per text extract (per element
of a character vector, or per line of the input file) which includes two
or more columns with the names 'iso_lang_N' and 'prob_N' where 'N'
corresponds to 1 to 'k' input parameter. Labels with a probability below
'th' (or beyond the number of labels of the model) are NA. For k = 1 the
'prob_1' column is numeric, for k \> 1 all columns are of type character

## References

https://fasttext.cc/docs/en/language-identification.html
https://becominghuman.ai/a-handy-pre-trained-model-for-language-identification-cadd89db9db8

## Examples

``` r

library(fastText)

vec_txt <- c(
  "Incapaz de distinguir la luna y la cara de esta chica,
             Las estrellas se ponen nerviosas en el cielo",
  "Unable to tell apart the moon and this girl's face,
             Stars are flustered up in the sky."
)

file_pretrained <- system.file("language_identification/lid.176.ftz", package = "fastText")

dtbl_out <- language_identification(
  input_obj = vec_txt,
  pre_trained_language_model_path = file_pretrained,
  k = 3,
  th = 0.0,
  verbose = TRUE
)
#> The 'fasttext' algorithm starts ...
#> Conversion of the predicted labels and probabilities for k = 3 ... 
#> The predicted labels will be loaded from the temporary file ...
#> Elapsed time: 0 hours and 0 minutes and 0 seconds. 
dtbl_out
#>    iso_lang_1   prob_1 iso_lang_2    prob_2 iso_lang_3     prob_3
#>        <char>   <char>     <char>    <char>     <char>     <char>
#> 1:         es  0.90167         ca 0.0189368         fr  0.0156241
#> 2:         en 0.931291         de 0.0114042         es 0.00499925
```
