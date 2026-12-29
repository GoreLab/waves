library(waves)
library(magrittr)

stat_df <- ikeogu.2017 %>%
  dplyr::filter(study.name == "C16Mcal") %>%
  dplyr::rename(reference = DMC.oven, unique.id = sample.id) %>%
  dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
  na.omit()

# ── RMSEcv / R2cv come from cross-validation, not calibration ─────────────────

test_that("PLS reports caret's resampled RMSEcv rather than calibration error", {
  skip_on_cran()
  # caret refits finalModel on the full training set with no validation
  # component, so pls::R2() and pls::RMSEP() silently return estimate = "train".
  # waves must read the cross-validation values from caret's resampling results.
  set.seed(1)
  train.ref.spectra <- stat_df[, c(which(names(stat_df) == "reference"),
                                   which(startsWith(names(stat_df), "X")))]
  fit <- caret::train(reference ~ ., data = train.ref.spectra, method = "pls",
                      tuneLength = 5, metric = "RMSE",
                      trControl = caret::trainControl(method = "cv", number = 5,
                                                      savePredictions = TRUE))
  best <- merge(fit$bestTune, fit$results)
  calibration.rmse <- pls::RMSEP(fit$finalModel,
                                 ncomp = fit$bestTune$ncomp)[["val"]][2]

  # The two differ, so the test can tell them apart
  expect_false(isTRUE(all.equal(best$RMSE, calibration.rmse)))

  res <- train_individual_model(
    train.ref.spectra = train.ref.spectra,
    test.spectra = as.matrix(stat_df[, startsWith(names(stat_df), "X")]),
    model.method = "pls", tune.length = 5, k.folds = 5,
    best.model.metric = "RMSE"
  )
  expect_false(isTRUE(all.equal(res$RMSEcv, calibration.rmse)))
})

test_that("finalModel carries no validation component", {
  skip_on_cran()
  # Documents why the pls:: accessors cannot return cross-validation values.
  set.seed(1)
  train.ref.spectra <- stat_df[, c(which(names(stat_df) == "reference"),
                                   which(startsWith(names(stat_df), "X")))]
  fit <- caret::train(reference ~ ., data = train.ref.spectra, method = "pls",
                      tuneLength = 3, metric = "RMSE",
                      trControl = caret::trainControl(method = "cv", number = 5))
  expect_null(fit$finalModel$validation)
  expect_equal(dimnames(pls::R2(fit$finalModel)$val)$estimate, "train")
})

test_that("all model methods report finite cross-validation statistics", {
  skip_on_cran()
  for (m in c("pls", "rf")) {
    tl <- if (m == "rf") 5 else 3
    result <- train_spectra(stat_df, num.iterations = 2, tune.length = tl,
                            model.method = m, seed = 1, verbose = FALSE)
    expect_true(all(is.finite(result$model.performance$RMSEcv)), info = m)
    expect_true(all(is.finite(result$model.performance$R2cv)), info = m)
    expect_true(all(result$model.performance$R2cv >= 0 &
                      result$model.performance$R2cv <= 1), info = m)
  }
})
