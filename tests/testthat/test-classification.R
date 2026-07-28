library(waves)
library(magrittr)

# Shared classification data: bin DMC.oven into 3 ordered classes
cls_df <- ikeogu.2017 %>%
  dplyr::filter(study.name == "C16Mcal") %>%
  dplyr::rename(reference = DMC.oven, unique.id = sample.id) %>%
  dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
  na.omit()
.brks <- stats::quantile(cls_df$reference, probs = c(0, 1/3, 2/3, 1))
cls_df$reference <- cut(cls_df$reference, breaks = .brks,
                        include.lowest = TRUE,
                        labels = c("low", "med", "high"))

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
