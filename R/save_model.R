#' @title Save spectral prediction model and model performance statistics
#' @name save_model
#' @description Given a set of pretreatment methods, saves the best spectral
#' prediction model and model statistics to \code{model.save.folder} as
#' \code{model.name.Rds} and \code{model.name_stats.csv} respectively. If only
#' one pretreatment method is supplied, results from that method are stored.
#' @details Wrapper that uses \code{\link{pretreat_spectra}},
#'   \code{\link{format_cv}}, and \code{\link{train_spectra}} functions.
#' @author Jenna Hershberger \email{jmh579@@cornell.edu}
#'
#' @inheritParams test_spectra
#' @inheritParams train_spectra
#' @inheritParams pretreat_spectra
#' @param best.model.metric Metric used to choose the best pretreatment when
#'   several are supplied, and to select the best model during tuning. For
#'   regression, must be "RMSE" or "Rsquared". For classification, may be any of
#'   "Accuracy", "Kappa", "F1", "BalancedAccuracy", "FDR", or "FNR". Error rates
#'   ("RMSE", "FDR", "FNR") are minimized and all others are maximized.
#'
#'   Note that \code{caret} can only tune within a model on Accuracy or Kappa.
#'   If a broader classification metric is requested, pretreatments are ranked on
#'   that metric while tuning inside each model uses Kappa, which unlike
#'   Accuracy is not inflated by majority-class guessing. This substitution is
#'   reported when \code{verbose = TRUE}. Selecting on "FDR" or "FNR" is useful
#'   when the two error types carry different costs, as in screening
#'   applications where a false positive wastes downstream resources but a false
#'   negative only reduces yield.
#' @param write.model If \code{TRUE}, the trained model will be saved in .Rds
#'   format to the location specified by \code{model.save.folder}. If
#'   \code{FALSE}, the best model will be output by the function but will not
#'   save to a file. Default is \code{TRUE}.
#' @param model.save.folder Path to folder where model will be saved. If not
#'   provided, will save to working directory.
#' @param model.name Name that model will be saved as in
#'   \code{model.save.folder}. Default is "PredictionModel".
#' @param autoselect.preprocessing DEPRECATED
#'   \code{autoselect.preprocessing = FALSE} is no longer supported. If
#'   multiple pretreatment methods are supplied, the best will be automatically
#'   selected as the model to be saved.
#'
#' @importFrom utils write.csv
#' @importFrom rlang abort
#' @importFrom lifecycle deprecated is_present deprecate_stop
#' @importFrom tibble add_column
#' @importFrom magrittr %>%
#'
#' @return List of model stats (in \code{data.frame}) and trained model object.
#'   If the parameter \code{write.model} is TRUE, both objects are saved to
#'   \code{model.save.folder}. To use the optimally trained model for
#'   predictions, use tuned parameters from \code{$bestTune}.
#' @export
#'
#' @examples
#' \donttest{
#' library(magrittr)
#' # num.iterations is set low to keep this example fast
#' test.model <- ikeogu.2017 %>%
#'   dplyr::filter(study.name == "C16Mcal") %>%
#'   dplyr::rename(reference = DMC.oven,
#'                 unique.id = sample.id) %>%
#'   dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
#'   na.omit() %>%
#'   save_model(
#'     df = .,
#'     write.model = FALSE,
#'     pretreatment = 1:2,
#'     model.name = "my_prediction_model",
#'     tune.length = 3,
#'     num.iterations = 1
#'   )
#' summary(test.model$best.model)
#' test.model$best.model.stats
#' }
save_model <- function(df = NULL,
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
                       preprocessing.method = lifecycle::deprecated()) {

  # Deprecated arguments -- these now throw errors, consistent with
  # train_spectra() and test_spectra() (see handle_deprecations()).
  if (lifecycle::is_present(save.model)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = "save_model(save.model)",
      with = "save_model(write.model)"
    )
  }

  if (lifecycle::is_present(wavelengths)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = "save_model(wavelengths)",
      details = "Wavelength specification is now inferred from column names."
    )
  }

  if (lifecycle::is_present(autoselect.preprocessing)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = "save_model(autoselect.preprocessing)",
      details = "If multiple pretreatment methods are supplied,
      the best will be selected automatically."
    )
  }

  if (lifecycle::is_present(preprocessing.method)) {
    lifecycle::deprecate_stop(
      when = "0.2.0",
      what = "save_model(preprocessing.method)",
      with = "save_model(pretreatment)"
    )
  }

  # Detect task (regression vs classification) from the reference column, using
  # trial1 if cv.scheme is provided because df is ignored. Adjust the selection
  # metric so a factor reference works without also requiring best.model.metric
  # to be changed from its regression default.
  task <- detect_task(
    if (is.null(cv.scheme)) df$reference else trial1$reference
  )
  if (task == "classification" && best.model.metric %in% c("RMSE", "Rsquared")) {
    best.model.metric <- "Accuracy"
  }

  # Error handling
  if (task == "classification") {
    if (!(best.model.metric %in% classification_selection_metrics())) {
      rlang::abort(paste0(
        "For classification (factor reference), best.model.metric must be one ",
        "of: ", paste(classification_selection_metrics(), collapse = ", "), "."
      ))
    }
  } else {
    if (!(best.model.metric %in% c("RMSE", "Rsquared"))) {
      rlang::abort('best.model.metric must be either "RMSE" or "Rsquared"')
    }
  }

  # save_model() ranks pretreatments on any reported metric, but caret can only
  # tune on Accuracy or Kappa with its default summary function. When a broader
  # metric is requested, tune on Kappa (which, unlike Accuracy, is not inflated
  # by majority-class guessing) and rank pretreatments on the requested metric.
  tuning.metric <- best.model.metric
  if (task == "classification" && !(best.model.metric %in% c("Accuracy", "Kappa"))) {
    tuning.metric <- "Kappa"
    if (verbose) {
      cat(paste0(
        "Selecting the best pretreatment by ", best.model.metric,
        "; tuning within each model on Kappa.\n"
      ))
    }
  }

  if (is.null(df) && is.null(cv.scheme)) {
    rlang::abort("df must be provided unless using cv.scheme.")
  }

  if (is.null(cv.scheme) && nrow(df) != nrow(na.omit(df))) {
    rlang::abort("Training data cannot contain missing values.")
  }

  if (!is.character(model.name)) {
    rlang::abort("model.name must be a string!")
  }

  if (is.null(model.save.folder)) {
    model.save.folder <- getwd()
  }

  # Choose best pretreatment method and set up training set
  methods.list <- c(
    "Raw_data", "SNV", "SNV1D", "SNV2D", "D1", "D2", "SG",
    "SNVSG", "SGD1", "SG.D1W5", "SG.D1W11", "SG.D2W5",
    "SG.D2W11"
  )

  training.results <- test_spectra(
    train.data = df,
    num.iterations = num.iterations,
    test.data = NULL,
    pretreatment = pretreatment,
    k.folds = k.folds,
    proportion.train = proportion.train,
    tune.length = tune.length,
    model.method = model.method,
    stratified.sampling = stratified.sampling,
    best.model.metric = tuning.metric,
    cv.scheme = cv.scheme,
    trial1 = trial1,
    trial2 = trial2,
    trial3 = trial3,
    split.test = FALSE,
    seed = seed,
    verbose = verbose
  )

  if (length(pretreatment) == 1) {
    best.model <- training.results$model
    # Widen to a single row so the returned and saved statistics have the same
    # shape regardless of how many pretreatments were supplied. test_spectra()
    # already returns the wide form when multiple pretreatments are used.
    best.model.stats <- training.results$summary.model.performance %>%
      tibble::add_column(Pretreatment = methods.list[pretreatment],
                         .before = "SummaryType") %>%
      widen_summary()
    if (verbose) print(best.model.stats)
  }

  if (length(pretreatment) != 1) {
    # Use results data frame to determine best pretreatment technique
    results.df <- training.results$summary.model.performance
    
    # Rank on the requested metric, minimizing error rates (RMSE, FDR, FNR)
    # and maximizing everything else.
    metric.col <- metric_column(best.model.metric, task = task)
    if (!(metric.col %in% names(results.df))) {
      rlang::abort(paste0("Column '", metric.col,
                          "' not found in summary statistics."))
    }
    metric.values <- results.df[[metric.col]]
    if (all(is.na(metric.values))) {
      rlang::abort(paste0(
        "All values of ", best.model.metric, " are NA, so the best ",
        "pretreatment cannot be chosen. This happens when a model never ",
        "predicts the positive class. Try a different metric."
      ))
    }
    best.type.num <- if (metric_is_minimized(best.model.metric)) {
      which.min(metric.values)
    } else {
      which.max(metric.values)
    }
    
    # Set chosen model as best.model for export
    best.model <- training.results$model[[best.type.num]]
    best.model.stats <- results.df[best.type.num, ]

    if (verbose) {
      cat("\nTraining Summary:\n")
      print(results.df)
      cat(paste0(
        "\nBest pretreatment technique: ",
        results.df$Pretreatment[best.type.num], "\n"
      ))
    }
  } # End multiple pretreatments if statement


  if (write.model) {
    if (verbose) {
      cat(paste0(
        "\nSaving model and model statistics to ",
        model.save.folder, ".\n"
      ))
    }
    # Output stats to model.save.folder as 'model.name_stats.csv'
    write.csv(best.model.stats,
      file = paste0(
        model.save.folder, "/", model.name,
        "_stats.csv"
      ), row.names = FALSE
    )
    # Save model in save location as 'model.name.Rds'
    saveRDS(best.model, file = paste0(
      model.save.folder, "/",
      model.name, ".Rds"
    ))
  }

  # Output list of model stats data frame and model
  output.list <- list(
    best.model = best.model,
    best.model.stats = best.model.stats
  )
  
  return(output.list)
}
