#' @title Train a model based predict reference values with spectral data
#' @name train_spectra
#' @description Trains spectral prediction models using one of several
#' algorithms and sampling procedures.
#' @author Jenna Hershberger \email{jmh579@@cornell.edu}
#'
#' @inheritParams format_cv
#' @param df \code{data.frame} object. First column contains unique identifiers,
#'   second contains reference values, followed by spectral columns. Include no
#'   other columns to right of spectra! Column names of spectra must start with
#'   "X" and reference column must be named "reference". The task is detected
#'   from the \code{reference} column: a \code{numeric} reference triggers
#'   regression (the default behavior), while a \code{factor} reference triggers
#'   classification. Not needed if \code{cv.scheme} is provided, in which case
#'   the trial arguments are used instead.
#' @param num.iterations Number of training iterations to perform
#' @param test.data \code{data.frame} with same specifications as \code{df}. Use
#'   if specific test set is desired for hyperparameter tuning. If \code{NULL},
#'   function will automatically train with a stratified sample of 70\%. Cannot be
#'   used with \code{cv.scheme}. Default is \code{NULL}.
#' @param k.folds Number indicating the number of folds for k-fold
#' cross-validation during model training. Default is 5.
#' @param tune.length Number delineating search space for tuning of the PLSR
#'   hyperparameter \code{ncomp}. Must be set to 5 when using the random forest
#'   algorithm (\code{model.method == rf}). Default is 50.
#' @param model.method Model type to use for training. Valid options include:
#'   \itemize{ \item "pls": Partial least squares (Default) \item
#'   "rf": Random forest \item "svmLinear": Support vector machine with linear
#'   kernel \item "svmRadial": Support vector machine with radial kernel }
#'   All four methods support both regression (numeric \code{reference}) and
#'   classification (factor \code{reference}).
#' @param best.model.metric Metric used to decide which model is best. For
#'   regression, must be either "RMSE" or "Rsquared". For classification, must
#'   be either "Accuracy" or "Kappa". The regression default of "RMSE" is
#'   automatically switched to "Accuracy" when \code{reference} is a factor.
#' @param stratified.sampling If \code{TRUE}, training and test sets will be
#'   selected using stratified random sampling. This term is only used if
#'   \code{test.data == NULL}. Default is \code{TRUE}.
#' @param split.test boolean that allows for a fixed training set and a split
#'   test set. Example// train model on data from two breeding programs and a
#'   stratified subset (70\%) of a third and test on the remaining samples
#'   (30\%)  of the third. If \code{FALSE}, the entire provided test set
#'   \code{test.data} will remain as a testing set or if none is provided, 30\%
#'   of the provided \code{train.data} will be used for testing. Default is
#'   \code{FALSE}.
#' @param seed Integer to be used internally as input for \code{set.seed()}.
#'   If \code{stratified.sampling = FALSE} or \code{cv.scheme} is provided, the
#'   seed is increased by 1 for each iteration after the first. Default is 1.
#' @param verbose If \code{TRUE}, the number of rows removed through filtering
#'   will be printed to the console. Default is \code{TRUE}.
#' @param save.model DEPRECATED \code{save.model = FALSE} is no
#'   longer supported; this function will always return a saved model.
#' @param rf.variable.importance DEPRECATED
#'   \code{rf.variable.importance = FALSE} is no longer supported; variable
#'   importance results are always returned if the \code{model.method} is
#'   set to `pls`, `rf`, or `svmLinear`.
#' @param output.summary DEPRECATED \code{output.summary = FALSE}
#'   is no longer supported; a summary of output is always returned alongside
#'   the full performance statistics.
#' @param return.model DEPRECATED \code{return.model = FALSE}
#'   is no longer supported; a trained model object is always returned
#'   alongside the full performance statistics and summary.
#'
#' @return list of the following:
#' \enumerate{
#'   \item \code{model} is a model object trained with all rows of \code{df}.
#'   \item \code{summary.model.performance} is a \code{data.frame} with model
#'   performance statistics in summary format (2 rows, one with mean and one
#'   with standard deviation of all training iterations).
#'   \item \code{full.model.performance} is a \code{data.frame} with model
#'   performance statistics in long format
#'   (number of rows = \code{num.iterations})
#'   \item \code{predictions} is a \code{data.frame} containing predicted values
#'   for each test set entry at each iteration of model training.
#'   \item \code{importance} is a \code{data.frame} that contains variable
#'   importance for each wavelength. For regression, available for
#'   \code{model.method} options "rf", "pls", and "svmLinear" (\code{NULL} for
#'   "svmRadial"). For classification, available for "rf" and "pls" only
#'   (\code{NULL} for "svmLinear" and "svmRadial"). The importance measure
#'   differs by model type:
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
#' For \strong{classification} (factor \code{reference}), the performance
#' \code{data.frame}s report the following in place of the regression
#' statistics. All test-set values are derived from
#' \code{caret::confusionMatrix}.
#' \itemize{
#'   \item \strong{Accuracy}, the proportion of test-set samples classified
#'   correctly
#'   \item \strong{Kappa}, accuracy corrected for agreement expected by chance
#'   \item \strong{Sensitivity}, the proportion of true positives correctly
#'   identified (recall)
#'   \item \strong{Specificity}, the proportion of true negatives correctly
#'   identified
#'   \item \strong{PPV}, positive predictive value (precision)
#'   \item \strong{NPV}, negative predictive value
#'   \item \strong{F1}, the harmonic mean of Sensitivity and PPV
#'   \item \strong{BalancedAccuracy}, the mean of Sensitivity and Specificity
#'   \item \strong{FDR}, false discovery rate, the proportion of positive
#'   predictions that were wrong (\eqn{1 - PPV})
#'   \item \strong{FNR}, false negative rate, the proportion of true positives
#'   that were missed (\eqn{1 - Sensitivity})
#'   \item \strong{AccuracyCV} and \strong{KappaCV}, the cross-validation
#'   equivalents of Accuracy and Kappa
#' }
#' Accuracy is a poor summary on its own when classes are imbalanced, since a
#' model that always predicts the majority class scores well while learning
#' nothing. The class-specific statistics above separate the two error types,
#' which matters when they carry different costs.
#'
#' The \strong{positive class} is the first level of the \code{reference}
#' factor, matching the \code{caret} and base R convention. Reorder the levels
#' to change it. When \code{verbose = TRUE} the positive class is reported at
#' the start of training. For more than two classes, per-class statistics are
#' macro-averaged so the output columns are the same regardless of class count.
#' \code{PPV} and \code{FDR} are \code{NA} when a model makes no positive
#' predictions, since they are undefined rather than zero in that case.
#'
#' Included \strong{regression} summary statistics:
#' \itemize{
#'   \item Tuned parameters depending on the model algorithm:
#'   \itemize{
#'     \item \strong{Best.n.comp}, the best number of components
#'     \item \strong{Best.mtry}, the best number of variables to include at
#'     every decision point in an RF model
#'     }
#'   \item \strong{RMSECV}, the root mean squared error of cross-validation.
#'   For "pls", "svmLinear", and "svmRadial" this is the mean across k-fold
#'   cross-validation resamples; for "rf" it is the square root of the
#'   out-of-bag mean squared error.
#'   \item \strong{R2cv}, the cross-validated coefficient of determination.
#'   \strong{Its definition depends on the model method, so R2cv is not
#'   comparable across methods:}
#'   \itemize{
#'     \item \strong{pls, svmLinear, svmRadial}: the squared Pearson’s
#'     correlation between predicted and observed values, calculated
#'     within each cross-validation fold and averaged. This is the same type of
#'     statistic as \strong{R2p}. Because it is a squared correlation it is unaffected by
#'     bias or scaling error, so a consistently over- or under-predicting model
#'     can still score well. Read it alongside \strong{Bias} and \strong{CCC},
#'     which do capture calibration.
#'     \item \strong{rf}: \eqn{1 - MSE/Var(y)} computed from out-of-bag
#'     predictions, a true coefficient of determination that is reduced by bias
#'     and scaling error and can be negative.
#'   }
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
#' @importFrom caret createDataPartition trainControl train createResample varImp
#' @importFrom dplyr select mutate summarise across bind_rows
#' @importFrom tidyselect starts_with everything all_of
#' @importFrom magrittr %>% %<>%
#' @importFrom tibble rownames_to_column
#' @importFrom stats cor predict sd
#' @importFrom spectacles postResampleSpectro
#' @importFrom randomForest importance
#' @importFrom rlang .data abort has_name
#' @importFrom pls plsr
#' @importFrom lifecycle deprecated
#'
#' @export train_spectra
#'
#' @examples
#' \donttest{
#' library(magrittr)
#' ikeogu.2017 %>%
#'   dplyr::filter(study.name == "C16Mcal") %>%
#'   dplyr::rename(reference = DMC.oven,
#'                 unique.id = sample.id) %>%
#'   dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
#'   na.omit() %>%
#'   train_spectra(
#'     df = .,
#'     tune.length = 3,
#'     num.iterations = 2,
#'     best.model.metric = "RMSE",
#'     stratified.sampling = TRUE
#'   ) %>%
#'   summary()
#' }
train_spectra <- function(df = NULL,
                          num.iterations,
                          test.data = NULL,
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
                          save.model = lifecycle::deprecated(),
                          rf.variable.importance = lifecycle::deprecated(),
                          output.summary = lifecycle::deprecated(),
                          return.model = lifecycle::deprecated()) {

  # Deprecate warnings ---------------------------
  handle_deprecations(
    function_name = "train_spectra",
    rf.variable.importance = rf.variable.importance,
    output.summary = output.summary,
    return.model = return.model
  )

  # Error handling ---------------------------
  if (!is.null(cv.scheme)) {
    validate_cv_scheme(cv.scheme, trial1, trial2, trial3, test.data)
    trial3 <- drop_unused_trial3(cv.scheme, trial3)
    # CV schemes use the trials in place of df
    df <- na.omit(rbind(trial1, trial2, trial3))
  }

  if (is.null(df)) {
    rlang::abort("df must be provided unless using cv.scheme.")
  }

  # Detect task (regression vs classification) from the reference column ------
  # A factor reference triggers classification; numeric triggers regression.
  task <- detect_task(df$reference)
  # For classification, default the regression metric to "Accuracy" so a factor
  # reference "just works" without also requiring best.model.metric to change.
  # Users wanting Kappa can still pass best.model.metric = "Kappa".
  if (task == "classification" && best.model.metric %in% c("RMSE", "Rsquared")) {
    best.model.metric <- "Accuracy"
  }
  # Class-specific metrics (Sensitivity, PPV, FDR, FNR, ...) are reported with
  # respect to the first level of the reference factor. Report which class that
  # is so an unintended level order is caught immediately.
  if (task == "classification" && verbose) {
    cat(paste0(
      "Classification task detected. Positive class: '",
      levels(df$reference)[1],
      "' (first level of reference). Reorder levels to change it.\n"
    ))
  }

  validate_inputs(
    train.data = df,
    test.data = test.data,
    cv.scheme = cv.scheme,
    trial1 = trial1,
    trial2 = trial2,
    trial3 = trial3,
    model.method = model.method,
    tune.length = tune.length,
    best.model.metric = best.model.metric,
    proportion.train = proportion.train,
    task = task
  )

  # Handle cv.scheme iteration adjustment
  if (!is.null(cv.scheme) && (cv.scheme == "CV0" || cv.scheme == "CV00")) {
    num.iterations <- 1
  }

  # Setup for training ---------------------------
  if (!is.null(test.data) && !split.test) {
    # If fixed training and test sets provided but split.test = FALSE
    # One iteration is the only option because there is only one
    # possible combination when the sets are fixed
    num.iterations <- 1
  }

  # Set seed before any random operations for full reproducibility
  set.seed(seed)

  # Determine partition input for stratified sampling
  partition.input.df <- if (is.null(test.data)) df else test.data

  # Pre-calculate stratified training indices if needed
  train.index <- NULL
  if (stratified.sampling && is.null(cv.scheme)) {
    train.index <- caret::createDataPartition(
      y = partition.input.df$reference,
      p = proportion.train,
      times = num.iterations
    )
  }

  # Pre-calculate column indices and other optimizations
  spectra.cols <- which(startsWith(names(df), "X"))
  ref.col <- which(names(df) == "reference")
  ref.spectra.cols <- c(ref.col, spectra.cols)  # Pre-combine for repeated use

  # Set up results storage
  predictions.list <- vector("list", length = num.iterations)
  results.list <- vector("list", length = num.iterations)
  importance.list <- vector("list", length = num.iterations)

  # Main training loop ---------------------------
  
  for (i in 1:num.iterations) {
    # Partition data for this iteration
    partitioned.data <- partition_data(
      df = df,
      test.data = test.data,
      iteration = i,
      num.iterations = num.iterations,
      stratified.sampling = stratified.sampling,
      proportion.train = proportion.train,
      split.test = split.test,
      cv.scheme = cv.scheme,
      trial1 = trial1,
      trial2 = trial2,
      trial3 = trial3,
      train.index = train.index,
      seed = seed
    )
    
    data.train <- partitioned.data$train
    data.test <- partitioned.data$test

    # Prepare training data - recompute indices from partitioned data to handle
    # cv.scheme, where format_cv() removes the genotype column
    train.spectra.idx <- which(startsWith(names(data.train), "X"))
    train.ref.idx <- which(names(data.train) == "reference")
    train.ref.spectra <- data.train[, c(train.ref.idx, train.spectra.idx), drop = FALSE]
    names(train.ref.spectra)[1] <- "reference"

    # Prepare test data
    test.spectra.idx <- which(startsWith(names(data.test), "X"))
    test.spectra <- as.matrix(data.test[, test.spectra.idx, drop = FALSE])

    # Train model and get predictions
    model.results <- train_individual_model(
      train.ref.spectra = train.ref.spectra,
      test.spectra = test.spectra,
      model.method = model.method,
      tune.length = tune.length,
      k.folds = k.folds,
      best.model.metric = best.model.metric,
      task = task
    )

    # Calculate performance statistics
    performance.results <- calculate_performance(
      predicted.values = model.results$predictions,
      reference.values = data.test$reference,
      iteration = i,
      model.method = model.method,
      R2cv = model.results$R2cv,
      RMSEcv = model.results$RMSEcv,
      best.ncomp = model.results$best.ncomp,
      best.mtry = model.results$best.mtry,
      importance.df = model.results$importance,
      unique.ids = data.test$unique.id,
      task = task,
      AccuracyCV = model.results$AccuracyCV,
      KappaCV = model.results$KappaCV
    )

    # Store results
    predictions.list[[i]] <- performance.results$predictions
    results.list[[i]] <- performance.results$results
    importance.list[[i]] <- performance.results$importance
  }

  # Combine results from all iterations ---------------------------
  # Metric columns differ by task; tuning columns are shared.
  metric.cols <- if (task == "classification") {
    c("Accuracy", "Kappa", "Sensitivity", "Specificity", "PPV", "NPV",
      "F1", "BalancedAccuracy", "FDR", "FNR", "AccuracyCV", "KappaCV")
  } else {
    c("RMSEp", "R2p", "RPD", "RPIQ", "CCC", "Bias", "SEP",
      "RMSEcv", "R2cv", "R2sp")
  }
  tuning.cols <- c("best.ncomp", "best.mtry")
  df.colnames <- c("Iteration", "ModelType", metric.cols, tuning.cols)

  predictions.df <- dplyr::bind_rows(predictions.list)
  results.df <- dplyr::bind_rows(results.list)
  
  # Remove NULL values before binding (for model types that don't support importance)
  importance.list <- Filter(Negate(is.null), importance.list)
  if (length(importance.list) > 0) {
    importance.df <- dplyr::bind_rows(importance.list)
  } else {
    importance.df <- NULL
  }


  # Create summary data.frame ---------------------------
  summary.df <- rbind(
    dplyr::summarise(results.df, dplyr::across(dplyr::everything(), mean)),
    dplyr::summarise(results.df, dplyr::across(dplyr::everything(), \(x) sd(x, na.rm = TRUE))),
    dplyr::summarise(results.df, dplyr::across(dplyr::everything(), get_mode))
  ) %>%
    mutate(
      ModelType = model.method,
      SummaryType = c("mean", "sd", "mode")
    ) %>%
    # Get rid of iteration column and reorder remaining
    dplyr::select(
      "SummaryType", "ModelType", all_of(metric.cols), all_of(tuning.cols)
    )

  # Stitch on ModelType column later so doesn't interfere with
  # mean calculations for summary
  results.df$ModelType <- model.method
  results.df <- results.df %>%
    dplyr::select(all_of(df.colnames))

  # Create model with all input data (not just 70%). Results will give an idea
  # of this model's performance, but they will have been generated with
  # only subsets of the data.
  if (verbose) cat("Returning model...\n")

  # Determine training data for final model.
  # When cv.scheme is used, call format_cv() to get the training set defined
  # by the chosen scheme. The test set is always t1.a (held-out genotypes from
  # trial1). Training sets vary by scheme: CV0/CV00 use trial2+trial3;
  # CV1 uses t1.b+t2.b; CV2 uses t1.b+trial2.
  if (!is.null(cv.scheme)) {
    final.train <- format_cv(
      trial1 = trial1,
      trial2 = trial2,
      trial3 = trial3,
      cv.scheme = cv.scheme,
      stratified.sampling = stratified.sampling,
      proportion.train = proportion.train,
      seed = seed,
      remove.genotype = TRUE
    )$train.set
  } else {
    final.train <- df
  }

  # Compute column indices from final.train (may differ from df when
  # cv.scheme removes the genotype column)
  final.spectra.cols <- which(startsWith(names(final.train), "X"))
  final.ref.col <- which(names(final.train) == "reference")
  final.ref.spectra.cols <- c(final.ref.col, final.spectra.cols)

  # Set up cross-validation for final model (needed for SVM models)
  cv.kfold <- create_cv_control(k.folds = k.folds, task = task)

  if (model.method == "pls") {
    if (task == "classification") {
      # pls::plsr does not handle a factor response; train PLS classification
      # through caret instead, fixing ncomp to the modal best from iterations.
      full.model <- caret::train(reference ~ .,
        data = final.train[, final.ref.spectra.cols, drop = FALSE],
        method = "pls",
        tuneLength = get_mode(results.df$best.ncomp),
        trControl = cv.kfold,
        metric = best.model.metric
      )
    } else {
      df.plsr <- as.data.frame(final.train[, -final.spectra.cols, drop = FALSE])
      df.plsr$spectra <- as.matrix(final.train[, final.spectra.cols, drop = FALSE])
      full.model <- pls::plsr(reference ~ spectra,
        ncomp = get_mode(results.df$best.ncomp),
        data = df.plsr
      )
    }
  }
  if (model.method == "rf") {
    df.rf <- final.train[, final.ref.spectra.cols, drop = FALSE]
    names(df.rf)[1] <- "reference"
    full.model <- randomForest::randomForest(reference ~ .,
      data = df.rf,
      importance = FALSE,
      ntree = 500,
      mtry = get_mode(results.df$best.mtry)
    )
  }
  if (model.method == "svmLinear" || model.method == "svmRadial") {
    full.model <- caret::train(reference ~ .,
      data = final.train[, final.ref.spectra.cols, drop = FALSE],
      method = model.method,
      tuneLength = tune.length,
      trControl = cv.kfold,
      metric = best.model.metric
    )
  }

  return(list(
    model = full.model,
    summary.model.performance = summary.df,
    model.performance = results.df,
    predictions = as.data.frame(predictions.df),
    importance = importance.df
  ))
}
