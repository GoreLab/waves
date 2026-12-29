library(waves)
library(magrittr)

# Shared classification data: bin DMC.oven into 3 ordered classes
cls_df <- ikeogu.2017 %>%
  dplyr::filter(study.name == "C16Mcal") %>%
  dplyr::rename(reference = DMC.oven, unique.id = sample.id) %>%
  dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
  na.omit()
.brks <- stats::quantile(cls_df$reference, probs = c(0, 1/3, 2/3, 1))
.continuous_ref <- cls_df$reference
cls_df$reference <- cut(cls_df$reference, breaks = .brks,
                        include.lowest = TRUE,
                        labels = c("low", "med", "high"))

# Two-class version of the same data, for binary-specific behavior
bin_df <- cls_df
bin_df$reference <- factor(
  ifelse(.continuous_ref >= stats::median(.continuous_ref), "high", "low"),
  levels = c("low", "high")
)

# ── Task detection ─────────────────────────────────────────────────────────────

test_that("detect_task distinguishes factor and numeric reference", {
  expect_equal(waves:::detect_task(factor(c("a", "b"))), "classification")
  expect_equal(waves:::detect_task(c(1.2, 3.4)), "regression")
})

# ── Classification output schema ───────────────────────────────────────────────

# PLS-DA on tertile-binned data triggers pls "No convergence" warnings that are
# unrelated to the waves logic under test, so PLS classification calls are
# wrapped in suppressWarnings() to keep test output clean.

test_that("train_spectra classification returns Accuracy/Kappa columns", {
  skip_on_cran()
  result <- suppressWarnings(
    train_spectra(cls_df, num.iterations = 2, tune.length = 3,
                  model.method = "pls", verbose = FALSE)
  )
  expect_true(all(c("Accuracy", "Kappa", "AccuracyCV", "KappaCV") %in%
                    names(result$model.performance)))
  expect_false("RMSEp" %in% names(result$model.performance))
})

test_that("train_spectra classification produces a Classification model", {
  skip_on_cran()
  result <- suppressWarnings(
    train_spectra(cls_df, num.iterations = 2, tune.length = 3,
                  model.method = "pls", verbose = FALSE)
  )
  expect_s3_class(result$model, "train")
  expect_equal(result$model$modelType, "Classification")
})

# ── Class-specific metrics ─────────────────────────────────────────────────────

test_that("classification returns class-specific metrics", {
  skip_on_cran()
  result <- suppressWarnings(
    train_spectra(cls_df, num.iterations = 2, tune.length = 3,
                  model.method = "pls", verbose = FALSE)
  )
  expect_true(all(c("Sensitivity", "Specificity", "PPV", "NPV", "F1",
                    "BalancedAccuracy", "FDR", "FNR") %in%
                    names(result$model.performance)))
})

test_that("FDR and FNR are the complements of PPV and Sensitivity", {
  skip_on_cran()
  result <- suppressWarnings(
    train_spectra(cls_df, num.iterations = 2, tune.length = 3,
                  model.method = "pls", verbose = FALSE)
  )
  perf <- result$model.performance
  expect_equal(perf$FDR, 1 - perf$PPV)
  expect_equal(perf$FNR, 1 - perf$Sensitivity)
})

test_that("classification metrics stay in [0, 1]", {
  skip_on_cran()
  result <- suppressWarnings(
    train_spectra(cls_df, num.iterations = 2, tune.length = 3,
                  model.method = "pls", verbose = FALSE)
  )
  for (m in c("Accuracy", "Sensitivity", "Specificity", "PPV", "NPV",
              "F1", "BalancedAccuracy", "FDR", "FNR")) {
    vals <- result$model.performance[[m]]
    vals <- vals[!is.na(vals)]
    expect_true(all(vals >= 0 & vals <= 1), info = m)
  }
})

test_that("multi-class output has the same columns as binary", {
  skip_on_cran()
  binary <- suppressWarnings(
    train_spectra(bin_df, num.iterations = 2, tune.length = 3,
                  model.method = "pls", verbose = FALSE)
  )
  multi <- suppressWarnings(
    train_spectra(cls_df, num.iterations = 2, tune.length = 3,
                  model.method = "pls", verbose = FALSE)
  )
  expect_identical(names(binary$model.performance),
                   names(multi$model.performance))
  expect_equal(nrow(binary$model.performance),
               nrow(multi$model.performance))
})

test_that("verbose reports the positive class", {
  skip_on_cran()
  expect_output(
    suppressWarnings(
      train_spectra(cls_df, num.iterations = 1, tune.length = 3,
                    model.method = "pls", verbose = TRUE)
    ),
    "Positive class"
  )
})

# ── All model methods ──────────────────────────────────────────────────────────

test_that("train_spectra classification works for all four methods", {
  skip_on_cran()
  skip_if_not_installed("kernlab")
  for (m in c("pls", "rf", "svmLinear", "svmRadial")) {
    tlen <- if (m == "rf") 5 else 2
    expect_no_error(
      suppressWarnings(
        train_spectra(cls_df, num.iterations = 2, tune.length = tlen,
                      model.method = m, verbose = FALSE)
      )
    )
  }
})

# ── Importance availability by method ──────────────────────────────────────────

test_that("classification importance: rf/pls non-null, svm NULL", {
  skip_on_cran()
  skip_if_not_installed("kernlab")
  expect_false(is.null(suppressWarnings(
    train_spectra(cls_df, num.iterations = 2, tune.length = 3,
                  model.method = "pls", verbose = FALSE))$importance))
  expect_false(is.null(train_spectra(cls_df, num.iterations = 2, tune.length = 5,
                                     model.method = "rf", verbose = FALSE)$importance))
  expect_null(train_spectra(cls_df, num.iterations = 2, tune.length = 2,
                            model.method = "svmLinear", verbose = FALSE)$importance)
  expect_null(train_spectra(cls_df, num.iterations = 2, tune.length = 2,
                            model.method = "svmRadial", verbose = FALSE)$importance)
})

# ── Metric handling ────────────────────────────────────────────────────────────

test_that("classification accepts Kappa and defaults regression metric to Accuracy", {
  skip_on_cran()
  expect_no_error(
    suppressWarnings(
      train_spectra(cls_df, num.iterations = 1, tune.length = 3,
                    model.method = "pls", best.model.metric = "Kappa",
                    verbose = FALSE)
    )
  )
  # passing the regression default "RMSE" with a factor reference is remapped,
  # not an error
  expect_no_error(
    suppressWarnings(
      train_spectra(cls_df, num.iterations = 1, tune.length = 3,
                    model.method = "pls", best.model.metric = "RMSE",
                    verbose = FALSE)
    )
  )
})

test_that("regression rejects classification metric", {
  skip_on_cran()
  reg_df <- ikeogu.2017 %>%
    dplyr::filter(study.name == "C16Mcal") %>%
    dplyr::rename(reference = DMC.oven, unique.id = sample.id) %>%
    dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
    na.omit()
  expect_error(
    train_spectra(reg_df, num.iterations = 1, tune.length = 3,
                  best.model.metric = "Accuracy", verbose = FALSE),
    "RMSE"
  )
})

# ── test_spectra classification ────────────────────────────────────────────────

test_that("test_spectra classification works with multiple pretreatments", {
  skip_on_cran()
  result <- test_spectra(cls_df, num.iterations = 2, tune.length = 5,
                         pretreatment = 1:2, model.method = "rf",
                         verbose = FALSE)
  expect_named(result, c("model", "summary.model.performance",
                         "model.performance", "predictions", "importance"))
  expect_true(any(grepl("Accuracy", names(result$summary.model.performance))))
})

test_that("test_spectra svmLinear classification returns NULL importance", {
  skip_on_cran()
  skip_if_not_installed("kernlab")
  result <- test_spectra(cls_df, num.iterations = 2, tune.length = 2,
                         pretreatment = 1:2, model.method = "svmLinear",
                         verbose = FALSE)
  expect_null(result$importance)
})

# ── save_model + predict_spectra round-trip ────────────────────────────────────

test_that("predict_spectra returns class labels for a classification model", {
  skip_on_cran()
  tmp <- tempdir()
  suppressWarnings(
    save_model(df = cls_df, write.model = TRUE, pretreatment = 1,
               model.save.folder = tmp, model.name = "test_cls_model",
               model.method = "pls", tune.length = 3,
               num.iterations = 2, verbose = FALSE)
  )
  newdata <- cls_df %>%
    dplyr::select(unique.id, dplyr::starts_with("X")) %>%
    head(10)
  preds <- predict_spectra(
    input.data = newdata,
    model.stats.location = file.path(tmp, "test_cls_model_stats.csv"),
    model.location = file.path(tmp, "test_cls_model.Rds"),
    model.method = "pls"
  )
  expect_true(all(preds$predicted.values %in% levels(cls_df$reference)))
  expect_false(is.numeric(preds$predicted.values))
})

# ── Cross-validation schemes ───────────────────────────────────────────────────

test_that("task is detected from the trials when df is not provided", {
  skip_on_cran()
  trial <- cbind(bin_df[, 1, drop = FALSE],
                 genotype = rep(1:20, length.out = nrow(bin_df)),
                 bin_df[, c("reference", paste0("X", seq(400, 2400, 50)))])
  result <- suppressWarnings(
    save_model(write.model = FALSE, pretreatment = 1, num.iterations = 1,
               tune.length = 3, cv.scheme = "CV1", trial1 = trial,
               trial2 = trial, stratified.sampling = FALSE, verbose = FALSE)
  )
  expect_true("Accuracy_mean" %in% names(result$best.model.stats))
  expect_equal(result$best.model$modelType, "Classification")
})
