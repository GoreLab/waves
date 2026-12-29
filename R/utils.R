#' Internal: mode of a vector
#' 
#' Compute the statistical mode of a vector.
#' 
#' @description Get the mode of a set of numbers. Used in getting summary of
#' results within [train_spectra()]
#'
#' @param vector.input The mode of this vector of numbers will be calculated
#' by this function
#' @return mode of the numbers in `vector.input`
#' @keywords internal
#' @noRd
get_mode <- function(vector.input) {
  as.matrix(vector.input)
  unique.vector <- unique(vector.input)
  unique.vector[which.max(tabulate(match(vector.input,
                                                unique.vector)))]
}

#' Internal: detect modeling task from the reference column
#'
#' Determines whether a spectral model should be trained as a regression or a
#' classification task based on the type of the `reference` column. A factor
#' reference triggers classification; a numeric reference triggers regression.
#'
#' @param reference The `reference` column of a training data set
#' @return Character string, either `"classification"` or `"regression"`
#' @keywords internal
#' @noRd
detect_task <- function(reference) {
  if (is.factor(reference)) "classification" else "regression"
}

#' Internal: detect whether a fitted model is a classifier
#'
#' Used by [predict_spectra()] to decide whether predictions should be returned
#' as class labels (classification) or numeric values (regression), since a
#' saved model carries no `reference` column to inspect.
#'
#' @param model A fitted model object (caret `train`, `randomForest`, or
#'   `pls` `mvr`)
#' @return `TRUE` if the model is a classifier, otherwise `FALSE`
#' @keywords internal
#' @noRd
is_classification_model <- function(model) {
  if (inherits(model, "train")) {
    return(isTRUE(model$modelType == "Classification"))
  }
  if (inherits(model, "randomForest")) {
    return(isTRUE(model$type == "classification"))
  }
  # pls::plsr (class "mvr") and other objects are regression
  FALSE
}

#' Internal: lifecycle deprecation helpers for spectral functions
#' 
#' Emit deprecation warnings for previously used arguments.
#' 
#' @param function_name Name of the calling function (e.g., "test_spectra", "train_spectra")
#' @param wavelengths Deprecated; kept for compatibility
#' @param preprocessing Deprecated; kept for compatibility
#' @param output.summary Deprecated; kept for compatibility
#' @param rf.variable.importance Deprecated; kept for compatibility
#' @param save.model Deprecated; kept for compatibility
#' @param return.model Deprecated; kept for compatibility
#' @return `NULL` (warnings are issued as side effects)
#' @keywords internal
#' @importFrom lifecycle is_present deprecate_stop
#' @noRd
handle_deprecations <- function(function_name,
                                wavelengths = lifecycle::deprecated(),
                                preprocessing = lifecycle::deprecated(),
                                output.summary = lifecycle::deprecated(),
                                rf.variable.importance = lifecycle::deprecated(),
                                save.model = lifecycle::deprecated(),
                                return.model = lifecycle::deprecated()) {
  
  if (lifecycle::is_present(wavelengths)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = paste0(function_name, "(wavelengths)"),
      details = "Wavelength specification is now inferred from column names."
    )
  }

  if (lifecycle::is_present(preprocessing)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = paste0(function_name, "(preprocessing)"),
      details = paste(
        "Argument `preprocessing` is deprecated.",
        "Use `pretreatment` instead:",
        "`pretreatment = 1:13` (all), or `pretreatment = 1` (raw only)."
      )
    )
  }

  if (lifecycle::is_present(rf.variable.importance)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = paste0(function_name, "(rf.variable.importance)"),
      details = "Variable importance is now output by default when
      `model.method` is set to `pls`, `rf`, or `svmLinear`."
    )
  }

  if (lifecycle::is_present(output.summary)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = paste0(function_name, "(output.summary)"),
      details = "Summary output is now returned by default."
    )
  }

  if (lifecycle::is_present(save.model)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = paste0(function_name, "(save.model)"),
      details = "Models are now saved by default."
    )
  }

  if (lifecycle::is_present(return.model)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = paste0(function_name, "(return.model)"),
      details = "Trained models are now returned by default."
    )
  }
}

#' Internal: extract class-specific metrics from a confusion matrix
#'
#' Pulls the per-class statistics that `caret::confusionMatrix()` already
#' computes and returns them as a flat, fixed-shape list. Accuracy alone is a
#' poor summary when classes are imbalanced, because a model that always
#' predicts the majority class scores well while learning nothing. These
#' metrics describe the two error types separately.
#'
#' For a two-class problem the statistics refer to the positive class (the
#' first level of the reference factor). For more than two classes, `caret`
#' reports one value per class and these are macro-averaged, so the returned
#' columns are the same either way.
#'
#' `FDR` and `FNR` are reported directly because they are the conventional
#' framing in screening and sorting applications, where the two error types
#' carry different costs. They are simple complements of the corresponding
#' `caret` statistics: `FDR = 1 - PPV` and `FNR = 1 - Sensitivity`.
#'
#' @param cm A `confusionMatrix` object
#' @return Named `list` of Sensitivity, Specificity, PPV, NPV, F1,
#'   BalancedAccuracy, FDR, and FNR
#' @keywords internal
#' @noRd
classification_metrics <- function(cm) {
  by.class <- cm$byClass

  # Binary gives a named vector; multi-class gives one row per class.
  # Some statistics are undefined rather than zero when a class is never
  # predicted (PPV is 0/0 if there are no positive predictions), which caret
  # returns as NaN. Report those as NA, R's conventional "not available".
  pull <- function(stat) {
    value <- if (is.matrix(by.class)) {
      mean(by.class[, stat], na.rm = TRUE)
    } else {
      unname(by.class[stat])
    }
    if (is.nan(value)) NA_real_ else value
  }

  sensitivity <- pull("Sensitivity")
  ppv <- pull("Pos Pred Value")

  list(
    Sensitivity = sensitivity,
    Specificity = pull("Specificity"),
    PPV = ppv,
    NPV = pull("Neg Pred Value"),
    F1 = pull("F1"),
    BalancedAccuracy = pull("Balanced Accuracy"),
    FDR = 1 - ppv,
    FNR = 1 - sensitivity
  )
}

#' Internal: metrics available for choosing among pretreatments
#'
#' [save_model()] selects the best pretreatment from a table of summary
#' statistics, so it can rank on any reported metric. This is a broader set
#' than `caret` can tune on during training, where the default summary function
#' produces only Accuracy and Kappa.
#'
#' @return Character vector of valid classification selection metrics
#' @keywords internal
#' @noRd
classification_selection_metrics <- function() {
  c("Accuracy", "Kappa", "F1", "BalancedAccuracy", "FDR", "FNR")
}

#' Internal: is a lower value better for this metric?
#'
#' Error rates are minimized; agreement statistics are maximized.
#'
#' @param metric Metric name
#' @return `TRUE` if smaller values indicate a better model
#' @keywords internal
#' @noRd
metric_is_minimized <- function(metric) {
  metric %in% c("RMSE", "FDR", "FNR")
}

#' Internal: summary column holding the mean of a metric
#'
#' Most metric names match their column name directly, but two regression
#' metrics do not: `best.model.metric = "RMSE"` is reported as `RMSEp` and
#' `"Rsquared"` as `R2p`.
#'
#' @param metric Metric name
#' @param task Either `"regression"` or `"classification"`
#' @return Column name in a widened summary `data.frame`
#' @keywords internal
#' @noRd
metric_column <- function(metric, task = "regression") {
  if (task == "regression") {
    metric <- switch(metric, RMSE = "RMSEp", Rsquared = "R2p", metric)
  }
  paste0(metric, "_mean")
}

#' Internal: widen a summary performance data.frame to one row
#'
#' Collapses the three-row (mean/sd/mode) summary produced by [train_spectra()]
#' into a single row whose columns are suffixed with the summary type, e.g.
#' `RMSEp_mean`, `RMSEp_sd`, `RMSEp_mode`. Metric and tuning columns are
#' selected by excluding the identifier columns, so the helper does not need to
#' be updated when the set of reported statistics changes.
#'
#' @param summary.df A summary performance `data.frame` containing
#'   `Pretreatment`, `SummaryType`, and `ModelType` columns
#' @return A one-row `data.frame` keyed by `Pretreatment`
#' @keywords internal
#' @importFrom tidyr pivot_longer pivot_wider
#' @importFrom magrittr %>%
#' @noRd
widen_summary <- function(summary.df) {
  summary.df %>%
    tidyr::pivot_longer(
      cols = !c("Pretreatment", "SummaryType", "ModelType")
    ) %>%
    tidyr::pivot_wider(
      id_cols = "Pretreatment",
      names_from = c("name", "SummaryType"),
      names_sep = "_"
    )
}

#' Internal: validate common inputs for spectral functions
#' 
#' Basic sanity checks used by training and testing workflows.
#' 
#' @param train.data Data frame with training observations (must contain `reference` and `unique.id`)
#' @param test.data Optional data frame with test observations
#' @param cv.scheme Optional CV scheme: one of `"CV0"`, `"CV00"`, `"CV1"`, `"CV2"`
#' @param trial1,trial2,trial3 Optional trial data frames used for CV schemes
#' @param model.method Modeling method (one of `"pls"`, `"rf"`, `"svmLinear"`, `"svmRadial"`)
#' @param tune.length Integer tuning length
#' @param best.model.metric Selection metric. For regression: `"RMSE"` or
#'   `"Rsquared"`. For classification: `"Accuracy"` or `"Kappa"`.
#' @param proportion.train Proportion assigned to training (0-1)
#' @param task Either `"regression"` (default) or `"classification"`. Controls
#'   which `best.model.metric` values are valid.
#' @return `NULL` (errors are thrown as side effects if validation fails)
#' @keywords internal
#' @importFrom rlang abort has_name
#' @noRd
validate_inputs <- function(train.data,
                            test.data = NULL,
                            cv.scheme = NULL,
                            trial1 = NULL,
                            trial2 = NULL,
                            trial3 = NULL,
                            model.method = "pls",
                            tune.length = 50,
                            best.model.metric = "RMSE",
                            proportion.train = 0.7,
                            task = "regression") {

  # Model method validation
  if (task == "classification") {
    if (!(best.model.metric %in% c("Accuracy", "Kappa"))) {
      rlang::abort('For classification (factor reference), best.model.metric
                   must be either "Accuracy" or "Kappa".')
    }
  } else {
    if (!(best.model.metric %in% c("RMSE", "Rsquared"))) {
      rlang::abort('best.model.metric must be either "RMSE" or "Rsquared".')
    }
  }

  if (!(model.method %in% c("pls", "rf", "svmLinear", "svmRadial"))) {
    rlang::abort('model.method must be "pls", "rf", "svmLinear", or "svmRadial".')
  }

  validate_cv_scheme(cv.scheme, trial1, trial2, trial3, test.data)

  # Data column validation
  if (!rlang::has_name(train.data, "reference")) {
    rlang::abort('The training dataset must include a column named "reference".')
  }

  if (!is.null(test.data) && !(rlang::has_name(test.data, "reference"))) {
    rlang::abort('The test dataset must include a column named "reference".')
  }

  if (!(rlang::has_name(train.data, "unique.id"))) {
    rlang::abort('The training dataset must include a column named "unique.id".')
  }

  if (!is.null(test.data) && !(rlang::has_name(test.data, "unique.id"))) {
    rlang::abort('The test dataset must include a column named "unique.id"')
  }

  # Missing values validation
  if (nrow(train.data) != nrow(na.omit(train.data))) {
    rlang::abort("Training data cannot contain missing values.")
  }

  if (!is.null(test.data) && (nrow(test.data) != nrow(na.omit(test.data)))) {
    rlang::abort("Test data cannot contain missing values.
                 Either omit missing values or exclude training data
                 (set as NULL).")
  }

  # Parameter range validation
  if (proportion.train > 1 || proportion.train < 0) {
    rlang::abort("'proportion.train' must be a number between 0 and 1.")
  }

  # Model method specific validation
  if (model.method == "rf" && tune.length > 5) {
    rlang::abort("The waves implementation of the random forest algorithm uses
                 oob cross-validation for model training
                 and requires a tune length of 5.")
  }
}

#' Internal: validate cross-validation scheme inputs
#'
#' @param cv.scheme Cross-validation scheme
#' @param trial1,trial2,trial3 Trial data for CV scheme
#' @param test.data Test data frame, which cannot be combined with a CV scheme
#' @return `NULL` (errors are thrown as side effects if validation fails)
#' @keywords internal
#' @importFrom rlang abort
#' @noRd
validate_cv_scheme <- function(cv.scheme, trial1, trial2, trial3 = NULL,
                               test.data = NULL) {
  if (!is.null(cv.scheme)) {
    if (!(cv.scheme %in% c("CV1", "CV2", "CV0", "CV00"))) {
      rlang::abort('cv.scheme must be NULL, "CV0", "CV00", "CV1", or "CV2".')
    }
    if (!is.null(test.data)) {
      rlang::abort(paste(
        "test.data cannot be used with cv.scheme. The test set is a held-out",
        "portion of trial1. Remove test.data, or set cv.scheme = NULL to test",
        "on test.data."
      ))
    }
    if (is.null(trial1)) {
      rlang::abort("trial1 must be provided if using cv.scheme.
                   trial1 is the trial you want to predict: a portion of its
                   genotypes is held out to form the test set for every scheme,
                   including CV0 and CV00. Training data comes from trial2 and,
                   optionally, trial3.")
    }
    if (is.null(trial2)) {
      rlang::abort("trial2 must be provided if using cv.scheme.
                   trial2 supplies training data from a second environment.
                   Only trial3 is optional.")
    }
    if (sum(colnames(trial1) != colnames(trial2)) > 0) {
      rlang::abort("Column names must match for trial1 and trial2
                   if using cv.scheme.")
    }
    if (!is.null(trial3) && sum(colnames(trial1) != colnames(trial3)) > 0) {
      rlang::abort("Column names must match for trial1, trial2, and trial3
                   if using cv.scheme and including trial3.")
    }
  }
}

#' Internal: drop trial3 when the cross-validation scheme does not use it
#'
#' @param cv.scheme Cross-validation scheme
#' @param trial3 Optional third trial
#' @return `trial3`, or `NULL` with a warning if `cv.scheme` is "CV1" or "CV2"
#' @keywords internal
#' @importFrom rlang warn
#' @noRd
drop_unused_trial3 <- function(cv.scheme, trial3 = NULL) {
  if (!is.null(trial3) && cv.scheme %in% c("CV1", "CV2")) {
    rlang::warn(paste0(
      'trial3 is not used by cv.scheme = "', cv.scheme, '" and will be ignored. ',
      'Only "CV0" and "CV00" use trial3 as training data.'
    ))
    return(NULL)
  }
  trial3
}

#' Internal: partition data for training and testing
#' 
#' Handles stratified and random splits as well as CV-scheme formatting.
#' 
#' @param df Training data frame
#' @param test.data Test data frame (optional)
#' @param iteration Current iteration number
#' @param num.iterations Total number of iterations
#' @param stratified.sampling Whether to use stratified sampling
#' @param proportion.train Proportion of data to use for training
#' @param split.test Whether to split test data
#' @param cv.scheme Cross-validation scheme
#' @param trial1,trial2,trial3 Trial data for CV scheme
#' @param train.index Pre-calculated training indices (for stratified sampling)
#' @param seed Seed for the first iteration, increased by 1 for each iteration after
#' @return List containing train and test data for current iteration
#' @keywords internal
#' @importFrom caret createDataPartition
#' @noRd
partition_data <- function(df,
                                     test.data = NULL,
                                     iteration,
                                     num.iterations,
                                     stratified.sampling = TRUE,
                                     proportion.train = 0.7,
                                     split.test = FALSE,
                                     cv.scheme = NULL,
                                     trial1 = NULL,
                                     trial2 = NULL,
                                     trial3 = NULL,
                                     train.index = NULL,
                                     seed = 1) {
  
  # Determine partition input
  if (is.null(test.data)) {
    partition.input.df <- df
  } else {
    partition.input.df <- test.data
  }
  
  if (!is.null(seed)) {
    seed <- seed + iteration - 1
  }

  partition.nrow <- nrow(partition.input.df)
  train.size <- round(proportion.train * partition.nrow)
  
  # Handle fixed training and test sets
  if (!is.null(test.data) && !split.test) {
    return(list(train = df, test = test.data))
  }
  
  # Handle CV scheme
  if (!is.null(cv.scheme)) {
    formatted.lists <- format_cv(
      trial1 = trial1,
      trial2 = trial2,
      trial3 = trial3,
      cv.scheme = cv.scheme,
      stratified.sampling = stratified.sampling,
      proportion.train = proportion.train,
      seed = seed,
      remove.genotype = TRUE
    )
    return(list(train = formatted.lists$train.set, test = formatted.lists$test.set))
  }
  
  # Handle stratified sampling
  if (stratified.sampling) {
    if (is.null(test.data)) {
      # No test set provided
      data.train <- df[train.index[[iteration]], ]
      data.test <- df[-train.index[[iteration]], ]
    } else if (split.test) {
      # Test set provided and split in a stratified random manner
      data.train <- rbind(df, test.data[train.index[[iteration]], ])
      data.test <- test.data[-train.index[[iteration]], ]
    }
  } else {
    # Random sample (not stratified)
    set.seed(seed)  # Different seed for each iteration
    train.idx <- sort(sample(
      x = seq_len(partition.nrow),
      size = train.size,
      replace = FALSE, prob = NULL
    ))
    
    if (is.null(test.data)) {
      # No test set provided
      data.train <- df[train.idx, ]
      data.test <- df[-train.idx, ]
    } else if (split.test) {
      # Test set provided and split randomly
      data.train <- rbind(df, test.data[train.idx, ])
      data.test <- test.data[-train.idx, ]
    }
  }
  
  return(list(train = data.train, test = data.test))
}

#' Internal: create cross-validation training control
#' 
#' Creates consistent caret trainControl objects for model training.
#' 
#' @param k.folds Number of cross-validation folds
#' @param task Either `"regression"` (default) or `"classification"`. For
#'   classification, `classProbs = TRUE` is set so that class probabilities are
#'   available from the fitted model. The default summary function is retained
#'   in both cases (it reports Accuracy and Kappa for classification), avoiding
#'   a dependency on the `MLmetrics` package.
#' @return caret trainControl object
#' @keywords internal
#' @importFrom caret trainControl
#' @noRd
create_cv_control <- function(k.folds = 5, task = "regression") {
  caret::trainControl(
    method = "cv",
    number = k.folds,
    classProbs = (task == "classification"),
    savePredictions = TRUE
  )
}

#' Internal: train individual spectral model
#' 
#' Trains a single model iteration with cross-validation.
#' 
#' @param train.ref.spectra Training data with reference and spectral columns
#' @param test.spectra Test spectral data (matrix)
#' @param model.method Model algorithm to use
#' @param tune.length Tuning parameter
#' @param k.folds Number of cross-validation folds
#' @param best.model.metric Metric for model selection
#' @param task Either `"regression"` (default) or `"classification"`
#' @return List containing model object, predictions and model performance metrics
#' @keywords internal
#' @importFrom caret trainControl train varImp
#' @importFrom stats predict
#' @noRd
train_individual_model <- function(train.ref.spectra,
                                   test.spectra,
                                   model.method = "pls",
                                   tune.length = 50,
                                   k.folds = 5,
                                   best.model.metric = "RMSE",
                                   task = "regression") {

  # Initialize return values
  predicted.values <- NULL
  best.ncomp <- NA
  best.mtry <- NA
  R2cv <- NA
  RMSEcv <- NA
  AccuracyCV <- NA
  KappaCV <- NA

  # Classification path -------------------------------------------------------
  # All methods are trained through caret with a factor response. Predictions
  # are returned as class labels; CV performance is reported as Accuracy/Kappa.
  if (task == "classification") {
    if (model.method == "rf") {
      cv.ctrl <- caret::trainControl(method = "oob", savePredictions = TRUE)
    } else {
      cv.ctrl <- create_cv_control(k.folds = k.folds, task = "classification")
    }
    data.trained <- caret::train(reference ~ .,
      data = train.ref.spectra,
      method = model.method,
      tuneLength = tune.length,
      trControl = cv.ctrl,
      metric = best.model.metric
    )

    predicted.values <- predict(data.trained, newdata = test.spectra)
    best.results <- merge(data.trained$bestTune, data.trained$results)
    AccuracyCV <- best.results$Accuracy
    KappaCV <- best.results$Kappa

    if (model.method == "pls") {
      best.ncomp <- data.trained$bestTune$ncomp
    } else if (model.method == "rf") {
      best.mtry <- data.trained$finalModel$mtry
    }

    # Variable importance. RF and PLS are supported via caret::varImp; svm
    # methods return NULL for classification (a future enhancement -- the
    # regression weight-vector approach does not transfer to kernlab's
    # multi-class coefficient layout).
    importance.df <- NULL
    if (model.method %in% c("pls", "rf")) {
      importance.df <- tryCatch({
        imp <- caret::varImp(data.trained)$importance
        # Multi-class varImp returns one column per class; collapse to a single
        # per-wavelength importance so the schema matches regression output.
        if (ncol(imp) > 1) {
          imp <- data.frame(Overall = rowMeans(imp), row.names = rownames(imp))
        }
        imp
      }, error = function(e) {
        warning("Could not compute variable importance: ",
                conditionMessage(e))
        NULL
      })
    }

    return(list(
      predictions = predicted.values,
      best.ncomp = best.ncomp,
      best.mtry = best.mtry,
      R2cv = NA,
      RMSEcv = NA,
      AccuracyCV = AccuracyCV,
      KappaCV = KappaCV,
      importance = importance.df
    ))
  }

  # Regression path -----------------------------------------------------------
  if (model.method != "rf") {
    cv.kfold <- create_cv_control(k.folds = k.folds)

    data.trained <- caret::train(reference ~ .,
      data = train.ref.spectra,
      method = model.method,
      tuneLength = tune.length,
      trControl = cv.kfold,
      metric = best.model.metric
    )
  }

  if (model.method == "pls") {
    # Extract best number of components
    best.ncomp <- data.trained$bestTune$ncomp
    predicted.values <- as.numeric(predict(data.trained$finalModel,
      newdata = test.spectra,
      ncomp = best.ncomp
    ))
    # Get cross-validation statistics for the best number of components from
    # caret's resampling results
    best.results <- merge(data.trained$bestTune, data.trained$results)
    RMSEcv <- best.results$RMSE
    R2cv <- best.results$Rsquared

  } else if (model.method == "svmLinear") {
    predicted.values <- as.numeric(predict(data.trained, newdata = test.spectra))
    best.results <- merge(data.trained$bestTune, data.trained$results)
    RMSEcv <- best.results$RMSE
    R2cv <- best.results$Rsquared

  } else if (model.method == "svmRadial") {
    predicted.values <- as.numeric(predict(data.trained, newdata = test.spectra))
    best.results <- merge(data.trained$bestTune, data.trained$results)
    RMSEcv <- best.results$RMSE
    R2cv <- best.results$Rsquared

  } else if (model.method == "rf") {
    cv.oob <- caret::trainControl(
      method = "oob",
      savePredictions = TRUE
    )
    data.trained <- caret::train(reference ~ .,
      data = train.ref.spectra,
      method = model.method,
      tuneLength = tune.length,
      trControl = cv.oob,
      metric = best.model.metric,
      importance = TRUE
    )
    # Extract best mtry (ntree is fixed at the randomForest default, not tuned)
    best.mtry <- data.trained$finalModel$mtry
    predicted.values <- as.numeric(predict(data.trained$finalModel,
      newdata = test.spectra
    ))
    best.results <- merge(data.trained$bestTune, data.trained$results)
    RMSEcv <- best.results$RMSE
    R2cv <- best.results$Rsquared
  }

  # Variable importance
  importance.df <- NULL
  if (model.method %in% c("pls", "rf")) {
    importance.df <- caret::varImp(data.trained$finalModel)
  } else if (model.method == "svmLinear") {
    # caret does not support varImp for svmLinear regression. Importance is
    # computed from the primal weight vector: w = X_sv^T * alpha, where X_sv
    # are the scaled support vectors used to fit the model and alpha are the
    # dual coefficients. Absolute values give per-wavelength importance
    # (standard for linear SVM).
    importance.df <- tryCatch({
      w <- t(data.trained$finalModel@xmatrix) %*% data.trained$finalModel@alpha
      data.frame(
        Overall = abs(as.vector(w)),
        row.names = names(train.ref.spectra)[-1]
      )
    }, error = function(e) {
      warning("Could not compute variable importance for svmLinear: ",
              conditionMessage(e))
      NULL
    })
  }

  return(list(
    predictions = predicted.values,
    best.ncomp = best.ncomp,
    best.mtry = best.mtry,
    R2cv = R2cv,
    RMSEcv = RMSEcv,
    AccuracyCV = NA,
    KappaCV = NA,
    importance = importance.df
  ))
}

#' Internal: calculate model performance statistics
#' 
#' Computes performance metrics for model predictions using spectacles package.
#' 
#' @param predicted.values Vector of predicted values
#' @param reference.values Vector of reference (observed) values
#' @param iteration Current iteration number
#' @param model.method Model algorithm used
#' @param R2cv,RMSEcv Cross-validation metrics (if available)
#' @param best.ncomp,best.mtry Best tuning parameters
#' @param importance.df Variable importance data frame
#' @param unique.ids Vector of unique identifiers for observations
#' @param task Either `"regression"` (default) or `"classification"`
#' @param AccuracyCV,KappaCV Cross-validation classification metrics
#' @return List containing performance results, predictions, and importance
#' @keywords internal
#' @importFrom spectacles postResampleSpectro
#' @importFrom caret confusionMatrix
#' @importFrom stats cor
#' @importFrom tibble rownames_to_column
#' @importFrom magrittr %>%
#' @noRd
calculate_performance <- function(predicted.values,
                                  reference.values,
                                  iteration,
                                  model.method,
                                  R2cv = NA,
                                  RMSEcv = NA,
                                  best.ncomp = NA,
                                  best.mtry = NA,
                                  importance.df = NULL,
                                  unique.ids = NULL,
                                  task = "regression",
                                  AccuracyCV = NA,
                                  KappaCV = NA) {

  # Format importance data if available (identical for both tasks)
  formatted.importance <- NULL
  if (!is.null(importance.df)) {
    formatted.importance <- cbind(
      "Iteration" = iteration,
      "ModelType" = model.method,
      importance.df
    ) %>%
      tibble::rownames_to_column(var = "wavelength")
    rownames(formatted.importance) <- NULL
  }

  # Classification path -------------------------------------------------------
  if (task == "classification") {
    pred.factor <- factor(predicted.values, levels = levels(reference.values))
    # The positive class is the first level of the reference factor, matching
    # the caret and base R convention. train_spectra() reports it when
    # verbose = TRUE so an unintended level order is visible.
    cm <- caret::confusionMatrix(pred.factor, reference.values,
                                 positive = levels(reference.values)[1])
    class.metrics <- classification_metrics(cm)

    results.df <- data.frame(
      Iteration = iteration,
      Accuracy = unname(cm$overall["Accuracy"]),
      Kappa = unname(cm$overall["Kappa"]),
      Sensitivity = class.metrics$Sensitivity,
      Specificity = class.metrics$Specificity,
      PPV = class.metrics$PPV,
      NPV = class.metrics$NPV,
      F1 = class.metrics$F1,
      BalancedAccuracy = class.metrics$BalancedAccuracy,
      FDR = class.metrics$FDR,
      FNR = class.metrics$FNR,
      AccuracyCV = AccuracyCV,
      KappaCV = KappaCV,
      best.ncomp = best.ncomp,
      best.mtry = best.mtry,
      stringsAsFactors = FALSE
    )

    predictions.df <- data.frame(
      Iteration = iteration,
      ModelType = model.method,
      unique.id = unique.ids,
      reference = reference.values,
      predicted = pred.factor,
      stringsAsFactors = FALSE
    )

    return(list(
      results = results.df,
      predictions = predictions.df,
      importance = formatted.importance
    ))
  }

  # Regression path -----------------------------------------------------------
  # Calculate correlation statistics
  R2sp <- cor(predicted.values, reference.values, method = "spearman")^2

  # Call spectacles and handle SE to SEP column naming
  spectacles.df <- tryCatch({
    spectacles.result <- spectacles::postResampleSpectro(
      pred = predicted.values,
      obs = reference.values
    )
    spectacles.df <- as.data.frame(t(spectacles.result))
    
    # Rename SE to SEP for consistency with package expectations
    if ("SE" %in% names(spectacles.df)) {
      names(spectacles.df)[names(spectacles.df) == "SE"] <- "SEP"
    }

    spectacles.df
  }, error = function(e) {
    # If spectacles fails, create default values
    data.frame(
      RMSE = NA, Rsquared = NA, RPD = NA, RPIQ = NA, 
      CCC = NA, Bias = NA, SEP = NA
    )
  })
  
  # Compile results
  results.df <- data.frame(
    Iteration = iteration,
    RMSEp = spectacles.df$RMSE,
    R2p = spectacles.df$Rsquared,
    RPD = spectacles.df$RPD,
    RPIQ = spectacles.df$RPIQ,
    CCC = spectacles.df$CCC,
    Bias = spectacles.df$Bias,
    SEP = spectacles.df$SEP,
    RMSEcv = RMSEcv,
    R2cv = R2cv,
    R2sp = R2sp,
    best.ncomp = best.ncomp,
    best.mtry = best.mtry,
    stringsAsFactors = FALSE
  )
  
  # Compile predictions
  predictions.df <- data.frame(
    Iteration = iteration,
    ModelType = model.method,
    unique.id = unique.ids,
    reference = reference.values,
    predicted = predicted.values,
    stringsAsFactors = FALSE
  )

  return(list(
    results = results.df,
    predictions = predictions.df,
    importance = formatted.importance
  ))
}

#' Internal: process pretreatment data for test_spectra
#' 
#' Handles extraction and organization of pretreated data across different datasets.
#' 
#' @param df.list List of pretreated data frames
#' @param methods.list List of method names
#' @param i Current pretreatment index
#' @param n.train Number of training observations
#' @param n.test Number of test observations
#' @param cv.scheme CV scheme (if any)
#' @param trial1,trial2,trial3 Trial data frames (if using cv.scheme)
#' @return List containing processed training and test data
#' @keywords internal
#' @noRd
process_pretreatment_data <- function(df.list,
                                       methods.list,
                                       i,
                                       n.train,
                                       n.test,
                                       cv.scheme = NULL,
                                       trial1 = NULL,
                                       trial2 = NULL,
                                       trial3 = NULL) {
  
  # Extract preprocessed data
  processed.train.data <- df.list[[methods.list[i]]][1:n.train, ]
  
  if (n.test == 0) {
    processed.test.data <- NULL
  } else {
    processed.test.data <- df.list[[methods.list[i]]][(n.train + 1):(n.train + n.test), ]
  }

  # Handle CV scheme data if present
  if (!is.null(cv.scheme)) {
    processed.trial1 <- df.list[[methods.list[i]]][seq_len(nrow(trial1)), ]
    processed.trial2 <- df.list[[methods.list[i]]][(nrow(trial1) + 1):(nrow(trial1) + nrow(trial2)), ]
    # trial3 is optional, so only subset it when it was supplied
    if (is.null(trial3)) {
      processed.trial3 <- NULL
    } else {
      processed.trial3 <- df.list[[methods.list[i]]][(nrow(trial1) + nrow(trial2) + 1):nrow(df.list[[methods.list[i]]]), ]
    }
  } else {
    processed.trial1 <- NULL
    processed.trial2 <- NULL
    processed.trial3 <- NULL
  }

  return(list(
    train.data = processed.train.data,
    test.data = processed.test.data,
    trial1 = processed.trial1,
    trial2 = processed.trial2,
    trial3 = processed.trial3
  ))
}

#' Internal: aggregate results for multiple pretreatments
#' 
#' Combines and formats results from multiple pretreatment methods.
#' 
#' @param training.results.i Current training results
#' @param methods.list List of method names
#' @param i Current pretreatment index
#' @param pretreatment Vector of pretreatment indices
#' @param counter Current counter value
#' @param existing.results Existing aggregated results (if any)
#' @return List of aggregated results
#' @keywords internal
#' @importFrom tidyr pivot_longer pivot_wider
#' @importFrom magrittr %>%
#' @importFrom rlang .data
#' @noRd
aggregate_pretreatment_results <- function(training.results.i,
                                            methods.list,
                                            i,
                                            pretreatment,
                                            counter,
                                            existing.results = NULL) {
  
  # Process summary based on number of pretreatments
  if (length(pretreatment) != 1) {
    # Add Pretreatment column to each data.frame in the training results list
    for (j in 2:length(training.results.i)) {
      if (!is.null(training.results.i[[j]])) {
        training.results.i[[j]] <- cbind("Pretreatment" = methods.list[i],
                                         training.results.i[[j]])
        rownames(training.results.i[[j]]) <- NULL
      }
    }

    # Reformat summary statistics data.frame for multiple pretreatments.
    # widen_summary() pivots every metric/tuning column (everything except the
    # identifier columns), so it works for both regression and classification,
    # which produce different metric columns.
    summary.i <- widen_summary(training.results.i$summary.model.performance)
  } else {
    summary.i <- training.results.i$summary.model.performance
  }

  # Initialize or update results
  if (counter == 1) {
    # Set up results compilations in first iteration
    if (length(pretreatment) != 1) {
      model.list <- list(training.results.i$model)
    } else {
      model.list <- training.results.i$model
    }
    summary.df <- summary.i
    results.df <- training.results.i$model.performance
    predictions.df <- training.results.i$predictions
    importance.df <- training.results.i$importance
  } else {
    # Add new results to existing objects
    model.list <- append(existing.results$model.list, list(training.results.i$model))
    summary.df <- rbind(existing.results$summary.df, summary.i)
    results.df <- rbind(existing.results$results.df, training.results.i$model.performance)
    predictions.df <- rbind(existing.results$predictions.df, training.results.i$predictions)
    importance.df <- rbind(existing.results$importance.df, training.results.i$importance)
  }

  return(list(
    model.list = model.list,
    summary.df = summary.df,
    results.df = results.df,
    predictions.df = predictions.df,
    importance.df = importance.df
  ))
}
