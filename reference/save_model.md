# Save spectral prediction model and model performance statistics

Given a set of pretreatment methods, saves the best spectral prediction
model and model statistics to `model.save.folder` as `model.name.Rds`
and `model.name_stats.csv` respectively. If only one pretreatment method
is supplied, results from that method are stored.

## Usage

``` r
save_model(
  df = NULL,
  write.model = TRUE,
  pretreatment = 1,
  model.save.folder = NULL,
  model.name = "PredictionModel",
  best.model.metric = "RMSE",
  k.folds = 5,
  proportion.train = 0.7,
  tune.length = 50,
  model.method = "pls",
  num.iterations = 10,
  stratified.sampling = TRUE,
  cv.scheme = NULL,
  trial1 = NULL,
  trial2 = NULL,
  trial3 = NULL,
  seed = 1,
  verbose = TRUE,
  save.model = lifecycle::deprecated(),
  wavelengths = lifecycle::deprecated(),
  autoselect.preprocessing = lifecycle::deprecated(),
  preprocessing.method = lifecycle::deprecated()
)
```

## Arguments

- df:

  `data.frame` object. First column contains unique identifiers, second
  contains reference values, followed by spectral columns. Include no
  other columns to right of spectra! Column names of spectra must start
  with "X" and reference column must be named "reference". Not needed if
  `cv.scheme` is provided, in which case the trial arguments are used
  instead.

- write.model:

  If `TRUE`, the trained model will be saved in .Rds format to the
  location specified by `model.save.folder`. If `FALSE`, the best model
  will be output by the function but will not save to a file. Default is
  `TRUE`.

- pretreatment:

  Number or list of numbers 1:13 corresponding to desired pretreatment
  method(s):

  1.  Raw data (default)

  2.  Standard normal variate (SNV)

  3.  SNV and first derivative

  4.  SNV and second derivative

  5.  First derivative

  6.  Second derivative

  7.  Savitzky–Golay filter (SG)

  8.  SNV and SG

  9.  Gap-segment derivative (window size = 11)

  10. SG and first derivative (window size = 5)

  11. SG and first derivative (window size = 11)

  12. SG and second derivative (window size = 5)

  13. SG and second derivative (window size = 11)

- model.save.folder:

  Path to folder where model will be saved. If not provided, will save
  to working directory.

- model.name:

  Name that model will be saved as in `model.save.folder`. Default is
  "PredictionModel".

- best.model.metric:

  Metric used to decide which model is best. Must be either "RMSE" or
  "Rsquared"

- k.folds:

  Number indicating the number of folds for k-fold cross-validation
  during model training. Default is 5.

- proportion.train:

  Fraction of samples to include in the training set. Default is 0.7.

- tune.length:

  Number delineating search space for tuning of the PLSR hyperparameter
  `ncomp`. Must be set to 5 when using the random forest algorithm
  (`model.method == rf`). Default is 50.

- model.method:

  Model type to use for training. Valid options include:

  - "pls": Partial least squares regression (Default)

  - "rf": Random forest

  - "svmLinear": Support vector machine with linear kernel

  - "svmRadial": Support vector machine with radial kernel

- num.iterations:

  Number of training iterations to perform

- stratified.sampling:

  If `TRUE`, training and test sets will be selected using stratified
  random sampling. This term is only used if `test.data == NULL`.
  Default is `TRUE`.

- cv.scheme:

  A cross validation (CV) scheme from Jarquín et al., 2017. Options for
  `cv.scheme` include:

  - "CV1": untested lines in tested environments

  - "CV2": tested lines in tested environments

  - "CV0": tested lines in untested environments

  - "CV00": untested lines in untested environments

- trial1:

  `data.frame` object that is for use only when `cv.scheme` is provided.
  This is the trial you want to predict: a portion of its genotypes is
  held out to form the test set for every scheme, so it is required even
  for "CV0" and "CV00". The first column contains unique identifiers,
  second contains genotypes, third contains reference values, followed
  by spectral columns. Include no other columns to right of spectra!
  Column names of spectra must start with "X", reference column must be
  named "reference", and genotype column must be named "genotype".

- trial2:

  `data.frame` object that is for use only when `cv.scheme` is provided.
  This data.frame contains a trial that has overlapping genotypes with
  `trial1` but that were grown in a different site/year (different
  environment). It supplies training data and is required. Formatting
  must be consistent with `trial1`.

- trial3:

  `data.frame` object that is for use only when `cv.scheme` is provided.
  This data.frame contains a trial that may or may not contain genotypes
  that overlap with `trial1`. It is optional, and when supplied it adds
  training data for the "CV0" and "CV00" schemes. It is ignored with a
  warning for "CV1" and "CV2". Formatting must be consistent with
  `trial1`.

- seed:

  Integer to be used internally as input for
  [`set.seed()`](https://rdrr.io/r/base/Random.html). If
  `stratified.sampling = FALSE` or `cv.scheme` is provided, the seed is
  increased by 1 for each iteration after the first. Default is 1.

- verbose:

  If `TRUE`, the number of rows removed through filtering will be
  printed to the console. Default is `TRUE`.

- save.model:

  DEPRECATED `save.model = FALSE` is no longer supported; this function
  will always return a saved model.

- wavelengths:

  DEPRECATED `wavelengths` is no longer supported; this information is
  now inferred from `df` column names

- autoselect.preprocessing:

  DEPRECATED `autoselect.preprocessing = FALSE` is no longer supported.
  If multiple pretreatment methods are supplied, the best will be
  automatically selected as the model to be saved.

- preprocessing.method:

  DEPRECATED `preprocessing.method` has been renamed "pretreatment"

## Value

List of model stats (in `data.frame`) and trained model object. If the
parameter `write.model` is TRUE, both objects are saved to
`model.save.folder`. To use the optimally trained model for predictions,
use tuned parameters from `$bestTune`.

## Details

Wrapper that uses
[`pretreat_spectra`](https://GoreLab.github.io/waves/reference/pretreat_spectra.md),
[`format_cv`](https://GoreLab.github.io/waves/reference/format_cv.md),
and
[`train_spectra`](https://GoreLab.github.io/waves/reference/train_spectra.md)
functions.

## Author

Jenna Hershberger <jmh579@cornell.edu>

## Examples

``` r
# \donttest{
library(magrittr)
# num.iterations is set low to keep this example fast
test.model <- ikeogu.2017 %>%
  dplyr::filter(study.name == "C16Mcal") %>%
  dplyr::rename(reference = DMC.oven,
                unique.id = sample.id) %>%
  dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
  na.omit() %>%
  save_model(
    df = .,
    write.model = FALSE,
    pretreatment = 1:2,
    model.name = "my_prediction_model",
    tune.length = 3,
    num.iterations = 1
  )
#> Pretreatment initiated.
#> Training models...
#> Working on Raw_data 
#> Loading required package: lattice
#> 
#> Attaching package: ‘pls’
#> The following object is masked from ‘package:caret’:
#> 
#>     R2
#> The following object is masked from ‘package:stats’:
#> 
#>     loadings
#> Returning model...
#> Working on SNV 
#> Returning model...
#> 
#> Training Summary:
#> # A tibble: 2 × 40
#>   Pretreatment RMSEp_mean R2p_mean RPD_mean RPIQ_mean CCC_mean Bias_mean
#>   <chr>             <dbl>    <dbl>    <dbl>     <dbl>    <dbl>     <dbl>
#> 1 Raw_data           1.99    0.776     2.13      2.72    0.869    -0.119
#> 2 SNV                1.52    0.879     2.79      3.56    0.927    -0.406
#> # ℹ 33 more variables: SEP_mean <dbl>, RMSEcv_mean <dbl>, R2cv_mean <dbl>,
#> #   R2sp_mean <dbl>, best.ncomp_mean <dbl>, best.ntree_mean <dbl>,
#> #   best.mtry_mean <dbl>, RMSEp_sd <dbl>, R2p_sd <dbl>, RPD_sd <dbl>,
#> #   RPIQ_sd <dbl>, CCC_sd <dbl>, Bias_sd <dbl>, SEP_sd <dbl>, RMSEcv_sd <dbl>,
#> #   R2cv_sd <dbl>, R2sp_sd <dbl>, best.ncomp_sd <dbl>, best.ntree_sd <dbl>,
#> #   best.mtry_sd <dbl>, RMSEp_mode <dbl>, R2p_mode <dbl>, RPD_mode <dbl>,
#> #   RPIQ_mode <dbl>, CCC_mode <dbl>, Bias_mode <dbl>, SEP_mode <dbl>, …
#> 
#> Best pretreatment technique: SNV
summary(test.model$best.model)
#> Data:    X dimension: 120 2151 
#>  Y dimension: 120 1
#> Fit method: kernelpls
#> Number of components considered: 3
#> TRAINING: % variance explained
#>            1 comps  2 comps  3 comps
#> X            63.78    87.34    91.01
#> reference    34.29    65.23    86.71
test.model$best.model.stats
#> # A tibble: 1 × 40
#>   Pretreatment RMSEp_mean R2p_mean RPD_mean RPIQ_mean CCC_mean Bias_mean
#>   <chr>             <dbl>    <dbl>    <dbl>     <dbl>    <dbl>     <dbl>
#> 1 SNV                1.52    0.879     2.79      3.56    0.927    -0.406
#> # ℹ 33 more variables: SEP_mean <dbl>, RMSEcv_mean <dbl>, R2cv_mean <dbl>,
#> #   R2sp_mean <dbl>, best.ncomp_mean <dbl>, best.ntree_mean <dbl>,
#> #   best.mtry_mean <dbl>, RMSEp_sd <dbl>, R2p_sd <dbl>, RPD_sd <dbl>,
#> #   RPIQ_sd <dbl>, CCC_sd <dbl>, Bias_sd <dbl>, SEP_sd <dbl>, RMSEcv_sd <dbl>,
#> #   R2cv_sd <dbl>, R2sp_sd <dbl>, best.ncomp_sd <dbl>, best.ntree_sd <dbl>,
#> #   best.mtry_sd <dbl>, RMSEp_mode <dbl>, R2p_mode <dbl>, RPD_mode <dbl>,
#> #   RPIQ_mode <dbl>, CCC_mode <dbl>, Bias_mode <dbl>, SEP_mode <dbl>, …
# }
```
