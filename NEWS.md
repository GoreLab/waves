# waves

# waves 0.3.0 (development version)

* New feature: `train_spectra()`, `test_spectra()`, `save_model()`, and `predict_spectra()` now support classification in addition to regression. The task is detected automatically from the `reference` column: a `numeric` reference triggers regression (unchanged) and a `factor` reference triggers classification. All four model methods (`pls`, `rf`, `svmLinear`, `svmRadial`) are supported.
  - For classification, performance is reported as `Accuracy`, `Kappa`, `Sensitivity`, `Specificity`, `PPV`, `NPV`, `F1`, `BalancedAccuracy`, `FDR`, and `FNR` (test set), plus `AccuracyCV` and `KappaCV` (cross-validation), in place of the regression statistics. The class-specific statistics separate the two error types, which matters when classes are imbalanced or when a false positive and a false negative carry different costs. `FDR` and `FNR` are reported directly as the conventional framing in screening and sorting applications.
  - The positive class is the first level of the `reference` factor, following the `caret` and base R convention. It is reported at the start of training when `verbose = TRUE`. With more than two classes, per-class statistics are macro-averaged so the output columns do not change with class count.
  - `best.model.metric` now accepts `"Accuracy"` and `"Kappa"` for classification. The regression default `"RMSE"` is automatically switched to `"Accuracy"` when the reference is a factor.
  - In `save_model()`, `best.model.metric` additionally accepts `"F1"`, `"BalancedAccuracy"`, `"FDR"`, and `"FNR"` for choosing among pretreatments. Error rates (`"RMSE"`, `"FDR"`, `"FNR"`) are minimized and all other metrics maximized. Because `caret` can only tune within a model on Accuracy or Kappa, requesting a broader metric ranks pretreatments on that metric while tuning on Kappa, reported when `verbose = TRUE`.
  - `predict_spectra()` returns predicted class labels for classification models and numeric predictions for regression models.
  - Variable importance for classification is available for `rf` and `pls` (multi-class PLS importances are averaged into a single value per wavelength). It is not currently available for `svmLinear` classification, where this output is `NULL`.
  - New vignette: `vignette("classification")` walks through the classification workflow end to end.
* The `best.ntree` column has been removed from the `model.performance` and `summary.model.performance` output of `train_spectra()` and `test_spectra()`. The number of trees in a random forest is fixed at the `randomForest` default of 500 and was never tuned, so the column was constant (always 500 for `rf`, `NA` otherwise) and carried no information.
* Bug fix: `save_model()` now correctly forwards `seed` to `test_spectra()`. Previously the argument was accepted but silently ignored, so every call ran with the default `seed = 1` regardless of the value supplied. This is the same class of bug fixed for `test_spectra()` in 0.2.7, one level up. Users who set a non-default `seed` in `save_model()` will see different (correctly seeded) results after this change.
* `save_model()` now returns and writes model statistics in a consistent shape regardless of how many pretreatments are supplied. Previously a single pretreatment produced three rows (`mean`/`sd`/`mode`) with plain metric names, while multiple pretreatments produced one row with `_mean`/`_sd`/`_mode` suffixes. Both now produce the one-row suffixed form. Code that read `$best.model.stats$RMSEp` from a single-pretreatment call should now read `$best.model.stats$RMSEp_mean`.
* Deprecated arguments in `train_spectra()`, `test_spectra()`, and `save_model()` now throw errors instead of warnings. In `save_model()` these are `save.model`, `wavelengths`, `autoselect.preprocessing`, and `preprocessing.method`.
* `kernlab` is now listed under `Suggests`; it is required at runtime by the `svmLinear` and `svmRadial` model methods.
* `train_spectra()` and `test_spectra()` now return variable importance for `svmLinear` regression models. Importance is computed from the primal weight vector (absolute values of `w = X_sv^T * alpha`).

# waves 0.2.8

* Bug fix: `RMSEcv` and `R2cv` are now calculated from cross-validation for `pls` models. Previously they were calculated on the training data, which made models look better than they were. **Please recalculate any reported `RMSEcv` or `R2cv` values from PLS models.**
* Bug fix: `test_spectra()` and `train_spectra()` now return an error if `test.data` and `cv.scheme` are used together. In versions 0.2.6 and 0.2.7, performance statistics ignored `cv.scheme` in this case. **Please rerun any affected analyses without `test.data`.**
* Bug fix: Functions renamed in version 0.2.0 (e.g., `TrainSpectralModel()`, `FilterSpectra()`) now use the arguments supplied. Previously most were ignored and defaults were used. **Please rerun any analyses that used the old function names with non-default settings.**
* Bug fix: When `trial1` was not sorted by genotype, stratified sampling with `cv.scheme` selected the wrong genotypes, so training and test sets were not balanced across the range of reference values. This is now fixed.
* Bug fix: `seed` is now used when `cv.scheme` is provided or `stratified.sampling = FALSE`, and is passed from `save_model()` to `test_spectra()`. Results with the default `seed = 1` do not change.
* Bug fix: "CV0" and "CV00" no longer add a duplicate row to the training set when `trial3` is not provided.
* Bug fix: `predict_spectra()` now matches wavelengths by name for `pls` models. Previously predictions were incorrect if columns were in a different order than in the training data. Missing wavelengths or spectral values now return an error.
* Bug fix: `format_cv()` now recognizes overlapping genotypes when trials are `tibble`s.
* Bug fix: `filter_spectra()` now keeps the original column name when there is only one metadata column.
* Bug fix: `plot_spectra()` no longer returns an error when `detect.outliers = FALSE` and `alternate.title = NULL`.
* Bug fix: `train_spectra()` and `test_spectra()` no longer give deprecation warnings for arguments that were not supplied.
* `train.data` and `df` are now optional, and ignored, when `cv.scheme` is used.
* `trial3` is now ignored with a warning for "CV1" and "CV2". "CV2" now requires `trial1` and `trial2` to share genotypes, even if `trial3` is provided.
* `train_spectra()` and `test_spectra()` now return variable importance for `svmLinear` models.
* `kernlab` is now listed under `Suggests`. It is required for `svmLinear` and `svmRadial`.
* Documentation updates:
  - Clarified how `trial1`, `trial2`, and `trial3` are used in each cross-validation scheme.
  - Corrected the description of `R2cv`, which is calculated differently for `rf` and should not be compared with other model methods.
  - Noted that the outlier cutoff in `filter_spectra()` and `plot_spectra()` is very conservative and will rarely flag outliers. This will be addressed in a future version.

# waves 0.2.7

* Bug fix: Fixed namespace resolution error with `lifecycle::deprecated()` function calls that was causing "could not find function deprecated" errors for users. All function parameters now properly use `lifecycle::deprecated()` instead of `deprecated()`.
* Bug fix: `train_spectra()` now correctly populates `RMSEcv` and `R2cv` for `rf`, `svmLinear`, and `svmRadial` model methods. Previously these were always `NA` for non-PLS models.
* Bug fix: Replaced deprecated tidyr and dplyr functions across `plot_spectra()`, `aggregate_spectra()`, `train_spectra()`, and the `ikeogu.2017` example to resolve deprecation warnings.
* Internal: Fixed `trainControl()` configuration in `train_spectra()`. Changed `method` from `"repeatedcv"` (with no repeats set) to `"cv"` and removed a malformed `seeds` argument that was being silently ignored. Reproducibility is maintained via the existing `set.seed()` call.
* Bug fix: The final RF model returned by `train_spectra()` is now trained with 500 trees (the randomForest default) instead of `tune.length` (≤5). The tuned `mtry` from training iterations is now correctly applied to the final model.
* Bug fix: The final SVM model returned by `train_spectra()` no longer incorrectly uses the `unique.id` column as a predictor. Training data is now subset to reference and spectral columns only, consistent with iterative model training.
* Bug fix: The final PLS model returned by `train_spectra()` is now fit using the modal best `ncomp` from training iterations rather than `tune.length`. `predict_spectra()` now reads `ncomp` directly from the model object instead of the stats file.
* Bug fix: `train_spectra()` now correctly subsets partitioned data using column names rather than pre-computed indices, preventing an `undefined columns selected` crash when `cv.scheme` is used (the genotype column is removed by `format_cv()` before subsetting).
* Bug fix: `train_spectra()` now correctly determines the training data for the final model when `cv.scheme` is used. It calls `format_cv()` one final time to obtain the training set defined by the chosen scheme: CV0/CV00 train on trial2 + trial3; CV1 trains on t1.b + t2.b; CV2 trains on t1.b + trial2. In all schemes the test set is t1.a (held-out genotypes from trial1).
* Bug fix: `test_spectra()` now correctly forwards `best.model.metric` and `seed` to `train_spectra()`. Previously these arguments were accepted but silently ignored.
* Bug fix: `train_spectra()` now calls `set.seed()` before `createDataPartition()`, ensuring that stratified train/test splits are fully reproducible. Previously, `set.seed()` was called after `createDataPartition()`, so the partition depended on whatever the random state happened to be at call time. **Note on reproducibility:** users who called `test_spectra()` with a non-default `seed` were previously receiving results generated with `seed = 1` regardless of the value they set. To reproduce old results, set `seed = 1` explicitly. This will restore previous iterative performance statistics (RMSEp, R2p, etc.), but the returned `$model` object will still differ due to the RF, SVM, and PLS final model fixes also introduced in this version.
* Bug fix: Removed invalid `ntree` and `mtry` arguments from `predict.randomForest()` calls in `train_individual_model()` and `predict_spectra()`. These arguments are not accepted by `predict.randomForest()` and were silently ignored.
* Bug fix: Fixed corrupted `importance` output when running `test_spectra()` with multiple pretreatments and an SVM model. Previously, `cbind()` on a `NULL` importance element produced a garbage 1×1 matrix instead of `NULL`.

# waves 0.2.6

* Bug fix: `plot_spectra()` no longer returns an error when `detect.outliers` is set to `FALSE` and no alternative title is provided via the `alternate.title` parameter (#29).
* Bug fix: Fixed compatibility issue with updated `spectacles` package (v0.5.5) that was causing data frame construction errors in model performance calculations.
* Fixed: Temporary CRAN archive issue with the dependency `spectacles` resolved (#31). 
  - The dependency `spectacles` is now restored on CRAN.
  - `waves` is fully compatible with the restored version.
* Performance improvements: 
  - Optimized cross-validation loops in `train_spectra()` using vectorized indexing and preallocated result structures.
  - Optimized matrix operations in `train_spectra()` for faster column selection and reduced memory overhead.
  - Added shared utility functions to eliminate code duplication between `train_spectra()` and `test_spectra()`.
* When `return.distances = TRUE`, the h.distance column is now located between metadata and spectra in the returned `data.frame` (#28).
* Internal code improvements:
  - Significantly refactored `train_spectra()` and `test_spectra()` to reduce cyclomatic complexity (#26).
    - `train_spectra()` complexity reduced from 32+ to 25
    - `test_spectra()` complexity reduced to 11
  - Extracted shared utility functions: `handle_deprecations()`, `validate_inputs()`, `partition_data()`, `train_individual_model()`, `calculate_performance()`, and `create_cv_control()`.
  - Improved code maintainability and reduced duplication through function decomposition.
  - Added robust error handling for spectacles package compatibility.

# waves 0.2.5

* Bug fix: `predict_spectra()` no longer returns error when running example code (#25).


# waves 0.2.4

* Bug fix: Different CV schemes no longer return the same results (#20).
* When `cv.scheme` is set to "CV2" and "CV0" and there are no overlapping genotypes between "trial1" and "trial2", `format_cv()` now returns `NULL`. Previously, results would be returned even if no overlap was present, resulting in incorrect CV scheme specification.
* `format_cv()` parameter `cv.method` is now the boolean parameter `stratified.sampling` for consistency with other waves functions. 
* `plot_spectra()` no longer requires a column named "unique.id".


# waves 0.2.3

* Bug fix: `save_model()` output now works correctly with `predict_spectra()`.
* Bug fix: `train_spectra()` no longer returns an error when `stratified.sampling = F`.
* In `train_spectra()`, stratified random sampling of training and test sets now allows the user to provide a seed value for `set.seed()`. For random (non-stratified) sampling of training and test sets, seed is set to the current iteration number.
* Minor documentation updates added.


# waves 0.2.2

* Bug fix: `model.method = "svmLinear` and `model.method = "svmRadial` no longer return an error when used in `train_spectra()` or `test_spectra()`.


# waves 0.2.1

* Bug fix: `test_spectra()` now returns trained model correctly when only one pretreatment is specified.
* Change the gap-segment derivative pretreatment to retain compatibility with prospectr. In the upcoming version of prospectr, the gapDer function only accepts odd values for the segment argument in order to properly compute the convolution filter.
* Default plot title for `plot_spectra()` is now `NULL` (no title) if `detect.outliers` is set to `FALSE`.
* Column names in output list item `$summary.model.performance` from `test_spectra()` now include underscores rather than periods for easier parsing.
* Update website
* New vignette: `vignette("waves")`


# waves 0.2.0

* Update all files to conform to the tidyverse style guide (#6).
* All functions renamed to match tidystyle. Old functions names work will be dropped after this version: 
    - `AggregateSpectra` -> `aggregate_spectra()`
    - `DoPreprocessing` -> `pretreat_spectra()`
    - `FilterSpectra` -> `filter_spectra()`
    - `FormatCV`-> `format_cv()`
    - `PlotSpectra()`-> `plot_spectra()`
    - `SaveModel()`-> `save_model()`
    - `TestModelPerformance()`-> `test_spectra()`
    - `TrainSpectralModel()`-> `train_spectra()`
* "Preprocessing" has been renamed "Pretreatment" to minimize confusion with physical preprocessing of samples prior to scanning. Arguments have been renamed to reflect these changes (`preprocessing` is now `pretreatment`).
* Added more informative error message and documentation for random forest tune length (`tune.length` must be set to 5 when `model.algorithm == "rf"`).
* Additional flexibility for `plot_spectra()` including color and title customization and the option to forgo filtering (#5).
* Named list output for all functions to enable easier access to individual elements.
* Always return model and variable importance results with `train_spectra()` and `test_spectra()`.
* Add variable importance for PLSR (#9).
* Enable selection of k for k-fold cross-validation within the training set. Previously, k was fixed at 5 (#10).
* `save_model()` now automatically selects the best model if provided with multiple pretreatments.
* Code simplified and streamlined to facilitate future updates.
* Export predicted values as well as performance statistics for each training iteration (#11).
* `wavelengths` is no longer a required argument for any of the *waves* functions.
* The proportion of samples to include in the training set can now be selected with the argument `proportion.train`. Previously, this proportion was fixed at 0.7 (#13).
* Bug fix: `aggregate_spectra()` now allows for aggregation by a single grouping column (#14).
* The parameter `save.model` in the function `save_model()` has been renamed to `write.model` for clarity.


# waves 0.1.1

* Bug fix: SVM Linear and SVM Radial algorithms no longer return errors in `TrainSpectralModel()`.
* Bug fix: Random Forest variable importance no longer returns error in `TrainSpectralModel()` or when `preprocessing = TRUE` in `TestModelPerformance()` (#7). 
* Output for random forest variable importance now includes "Pretreatment" and "Iteration" columns.
* `PlotSpectra()` now allows for missing data in non-spectral columns of the input data frame.
* *waves* now has an [associated paper in the Plant Phenome Journal](https://doi.org/10.1002/ppj2.20012)! The citation for this paper should be used if *waves* is used in a paper - see citation("waves") for details.

# waves 0.1.0

Initial package release
