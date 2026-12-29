#' @title Test the performance of spectral models
#' @name test_spectra
#' @description Wrapper that trains models based spectral data to predict
#'   reference values and reports model performance statistics
#'
#' @details Calls \code{\link{pretreat_spectra}}, \code{\link{format_cv}},
#' and \code{\link{train_spectra}} functions.
#'
#' @author Jenna Hershberger \email{jmh579@@cornell.edu}
#'
#' @inheritParams train_spectra
#' @inheritParams format_cv
#' @inheritParams pretreat_spectra
#' @param train.data \code{data.frame} object of spectral data for input into a
#'   spectral prediction model. First column contains unique identifiers, second
#'   contains reference values, followed by spectral columns. Include no other
#'   columns to right of spectra! Column names of spectra must start with "X"
#'   and reference column must be named "reference". A \code{numeric} reference
#'   triggers regression; a \code{factor} reference triggers classification. Not
#'   needed if \code{cv.scheme} is provided, in which case \code{train.data} is
#'   ignored and the trial arguments are used instead.
#' @param preprocessing DEPRECATED please use
#'   \code{pretreatment} to specify the specific pretreatment(s) to test.
#'   For behavior identical to that of \code{preprocessing = TRUE}, set
#'   \code{pretreatment = 1:13}`.
#'
#' @importFrom magrittr %>%
#' @importFrom dplyr select
#' @importFrom tidyr pivot_longer pivot_wider
#' @importFrom rlang abort
#' @importFrom lifecycle deprecated
#'
#' @return \code{list} of 5 objects:
#'   \enumerate{
#'   \item `model.list` is a \code{list} of trained model objects, one for each
#'   pretreatment method specified by the \code{pretreatment} argument.
#'   Each model is trained with all rows of \code{df}.
#'   \item `summary.model.performance` is a \code{data.frame} containing summary
#'   statistics across all model training iterations and pretreatments.
#'   See below for a description of the summary statistics provided.
#'   \item `model.performance` is a \code{data.frame} containing performance
#'   statistics for each iteration of model training separately (see below).
#'   \item `predictions` is a \code{data.frame} containing both reference and
#'   predicted values for each test set entry in each iteration of
#'   model training.
#'   \item `importance` is a \code{data.frame} containing variable importance
#'   results for each wavelength at each iteration of model training.
#'   Variable importance is not available for \code{model.method = "svmRadial"}
#'   (regression or classification) nor for \code{model.method = "svmLinear"}
#'   under classification, and this list item will be \code{NULL} in those
#'   cases. The importance measure differs by model type:
#'   \itemize{
#'     \item \strong{PLS}: weighted sums of absolute regression coefficients,
#'     weighted by the reduction in sums of squares across components
#'     (via \code{caret::varImp}); for multi-class classification, per-class
#'     importances are averaged into a single value per wavelength
#'     \item \strong{RF}: mean decrease in accuracy/MSE from permuting each
#'     variable across trees, normalized by standard error
#'     (via \code{caret::varImp})
#'     \item \strong{svmLinear} (regression only): absolute values of the primal
#'     weight vector (\eqn{|w| = |X_{sv}^T \alpha|}), where \eqn{X_{sv}} are the
#'     support vectors and \eqn{\alpha} are the dual coefficients
#'   }
#'   }
#'
#' For \strong{classification} (factor reference), the performance
#' \code{data.frame}s instead report \strong{Accuracy}, \strong{Kappa},
#' \strong{Sensitivity}, \strong{Specificity}, \strong{PPV}, \strong{NPV},
#' \strong{F1}, \strong{BalancedAccuracy}, \strong{FDR}, and \strong{FNR}
#' (test-set), plus \strong{AccuracyCV} and \strong{KappaCV}
#' (cross-validation), alongside the tuned parameters. The class-specific
#' statistics matter when classes are imbalanced, where accuracy alone can look
#' strong for a model that only predicts the majority class. The positive class
#' is the first level of the \code{reference} factor. See
#' \code{\link{train_spectra}} for full definitions and
#' \code{vignette("classification")} for a worked example.
#'
#' For \strong{regression}, `summary.model.performance` and `model.performance`
#' \code{data.frames} summary statistics include:
#' \itemize{
#'   \item Tuned parameters depending on the model algorithm:
#'   \itemize{
#'     \item \strong{Best.n.comp}, the best number of components
#'     \item \strong{Best.mtry}, the best number of variables to include at
#'     every decision point in an RF model
#'     }
#'   \item \strong{RMSECV}, the root mean squared error of cross-validation
#'   (k-fold resamples for "pls", "svmLinear", and "svmRadial"; out-of-bag for
#'   "rf")
#'   \item \strong{R2cv}, the cross-validated coefficient of determination. Its
#'   definition depends on the model method and so is not comparable across
#'   them: a squared Pearson’s correlation for "pls", "svmLinear", and
#'   "svmRadial", and \eqn{1 - MSE/Var(y)} from out-of-bag predictions for
#'   "rf". See \code{\link{train_spectra}} for details.
#'   \item \strong{RMSEP}, the root mean squared error of prediction
#'   \item \strong{R2p}, the squared Pearson’s correlation between predicted and
#'   observed test set values
#'   \item \strong{RPD}, the ratio of standard deviation of observed test set
#'   values to RMSEP
#'   \item \strong{RPIQ}, the ratio of performance to interquartile difference
#'   \item \strong{CCC}, the concordance correlation coefficient
#'   \item \strong{Bias}, the average difference between the predicted and
#'   observed values
#'   \item \strong{SEP}, the standard error of prediction
#'   \item \strong{R2sp}, the squared Spearman’s rank correlation between
#'   predicted and observed test set values
#' }
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(magrittr)
#' ikeogu.2017 %>%
#'   dplyr::rename(reference = DMC.oven,
#'                 unique.id = sample.id) %>%
#'   dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
#'   na.omit() %>%
#'   test_spectra(
#'     train.data = .,
#'     tune.length = 3,
#'     num.iterations = 2,
#'     pretreatment = 1
#'   )
#' }
test_spectra <- function(train.data = NULL,
                         num.iterations,
                         test.data = NULL,
                         pretreatment = 1,
                         k.folds = 5,
                         proportion.train = 0.7,
                         tune.length = 50,
                         model.method = "pls",
                         best.model.metric = "RMSE",
                         stratified.sampling = TRUE,
                         cv.scheme = NULL,
                         trial1 = NULL,
                         trial2 = NULL,
                         trial3 = NULL,
                         split.test = FALSE,
                         seed = 1,
                         verbose = TRUE,
                         wavelengths = lifecycle::deprecated(),
                         preprocessing = lifecycle::deprecated(),
                         output.summary = lifecycle::deprecated(),
                         rf.variable.importance = lifecycle::deprecated()) {

  # Deprecate warnings ---------------------------
  handle_deprecations(
    function_name = "test_spectra",
    wavelengths = wavelengths,
    preprocessing = preprocessing,
    output.summary = output.summary,
    rf.variable.importance = rf.variable.importance
  )

  # Error handling ---------------------------
  # CV schemes use the trials in place of train.data
  if (!is.null(cv.scheme)) {
    validate_cv_scheme(cv.scheme, trial1, trial2, trial3, test.data)
    trial3 <- drop_unused_trial3(cv.scheme, trial3)
    train.data <- rbind(trial1, trial2, trial3)
  }

  if (is.null(train.data)) {
    rlang::abort("train.data must be provided unless using cv.scheme.")
  }

  validate_inputs(
    train.data = train.data,
    test.data = test.data,
    cv.scheme = cv.scheme,
    trial1 = trial1,
    trial2 = trial2,
    trial3 = trial3,
    model.method = model.method,
    tune.length = tune.length
  )

  # End error handling ---------------------------

  # Perform pretreatments on everything ---------------------------
  # Returns a list of data frames,
  # one for each transformation specified by pretreatment argument
  n.train <- nrow(train.data)
  n.test <- ifelse(is.null(test.data), 0, nrow(test.data))

  if (verbose) {
    cat("Pretreatment initiated.\n")
  }

  # Pretreat spectra ---------------------------
  methods.list <- c(
    "Raw_data", "SNV", "SNV1D", "SNV2D", "D1", "D2", "SG",
    "SNVSG", "SGD1", "SG.D1W5", "SG.D1W11", "SG.D2W5", "SG.D2W11"
  )

  df.list <- pretreat_spectra(
    df = train.data,
    test.data = test.data,
    pretreatment = pretreatment
  )

  # If only one pretreatment, pretreat_spectra() outputs a data.frame,
  # not a list.
  # To simplify downstream use of pretreated spectra,
  # make this data.frame into a list with one item.
  if (length(pretreatment) == 1) {
    df.list <- list(df.list)
    names(df.list) <- methods.list[pretreatment]
  }

  # Training loop ---------------------------
  if (verbose) {
    cat("Training models...\n")
  }

  counter <- 0
  aggregated.results <- NULL
  
  for (i in pretreatment) {
    # This implementation allows for any combination of pretreatments
    # ex// pretreatment = c(1,4,8)
    counter <- counter + 1

    if (verbose) {
      cat(paste("Working on", methods.list[i], "\n", sep = " "))
    }

    # Extract preprocessed data using helper function --------
    processed.data <- process_pretreatment_data(
      df.list = df.list,
      methods.list = methods.list,
      i = i,
      n.train = n.train,
      n.test = n.test,
      cv.scheme = cv.scheme,
      trial1 = trial1,
      trial2 = trial2,
      trial3 = trial3
    )

    # Fit models for each pretreatment and output results ----------------------
    training.results.i <- train_spectra(
      df = processed.data$train.data,
      num.iterations = num.iterations,
      test.data = processed.data$test.data,
      k.folds = k.folds,
      proportion.train = proportion.train,
      tune.length = tune.length,
      model.method = model.method,
      cv.scheme = cv.scheme,
      stratified.sampling = stratified.sampling,
      trial1 = processed.data$trial1,
      trial2 = processed.data$trial2,
      trial3 = processed.data$trial3,
      split.test = split.test,
      best.model.metric = best.model.metric,
      seed = seed,
      verbose = verbose
    )

    # Aggregate results using helper function
    aggregated.results <- aggregate_pretreatment_results(
      training.results.i = training.results.i,
      methods.list = methods.list,
      i = i,
      pretreatment = pretreatment,
      counter = counter,
      existing.results = aggregated.results
    )
  }
  
  # Extract final results from aggregated results
  model.list <- aggregated.results$model.list
  summary.df <- aggregated.results$summary.df
  results.df <- aggregated.results$results.df
  predictions.df <- aggregated.results$predictions.df
  importance.df <- aggregated.results$importance.df
  
  # End of pretreatment loop ---------------------------
  rownames(summary.df) <- NULL
  rownames(results.df) <- NULL
  if (length(pretreatment) != 1) {
    names(model.list) <- methods.list[pretreatment]
  }

  if (model.method %in% c("pls", "rf", "svmLinear") && !is.null(importance.df)) {
    # Reformat importance.df
    # Some pretreatments trim the wavelengths,
    # so they do not return the full set of importance values.
    # If pivot_wider is used with each pretreatment separately,
    # the number of columns will not match.
    # importance.df is NULL for svmLinear classification (see train_spectra),
    # so the NULL guard above skips the reshape in that case.
    importance.df <- tidyr::pivot_wider(importance.df,
                                        names_from = "wavelength",
                                        values_from = "Overall")
  }

  results.list <- list(
    model = model.list,
    summary.model.performance = summary.df,
    model.performance = results.df,
    predictions = predictions.df,
    importance = importance.df
  )

  return(results.list)
}
