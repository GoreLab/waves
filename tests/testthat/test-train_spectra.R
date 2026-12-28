library(waves)
library(magrittr)

# Shared test data - small subset for speed
test_df <- ikeogu.2017 %>%
  dplyr::filter(study.name == "C16Mcal") %>%
  dplyr::rename(reference = DMC.oven, unique.id = sample.id) %>%
  dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
  na.omit()

# ── Seed reproducibility ───────────────────────────────────────────────────────

test_that("train_spectra is reproducible with the same seed", {
  skip_on_cran()
  r1 <- train_spectra(test_df, num.iterations = 3, tune.length = 3,
                      seed = 42, verbose = FALSE)
  r2 <- train_spectra(test_df, num.iterations = 3, tune.length = 3,
                      seed = 42, verbose = FALSE)
  expect_identical(r1$model.performance$RMSEp, r2$model.performance$RMSEp)
})

test_that("train_spectra gives different results for different seeds", {
  skip_on_cran()
  r1 <- train_spectra(test_df, num.iterations = 3, tune.length = 3,
                      seed = 1, verbose = FALSE)
  r2 <- train_spectra(test_df, num.iterations = 3, tune.length = 3,
                      seed = 2, verbose = FALSE)
  expect_false(identical(r1$model.performance$RMSEp, r2$model.performance$RMSEp))
})

# ── PLS final model ────────────────────────────────────────────────────────────

test_that("train_spectra PLS final model uses modal best ncomp from iterations", {
  skip_on_cran()
  result <- train_spectra(test_df, num.iterations = 3, tune.length = 5,
                          model.method = "pls", verbose = FALSE)
  modal_ncomp <- waves:::get_mode(result$model.performance$best.ncomp)
  expect_equal(result$model$ncomp, modal_ncomp)
})

# ── RF final model ─────────────────────────────────────────────────────────────

test_that("train_spectra RF final model has 500 trees", {
  skip_on_cran()
  result <- train_spectra(test_df, num.iterations = 3, tune.length = 5,
                          model.method = "rf", verbose = FALSE)
  expect_equal(result$model$ntree, 500)
})

test_that("train_spectra RF final model uses modal best mtry from iterations", {
  skip_on_cran()
  result <- train_spectra(test_df, num.iterations = 3, tune.length = 5,
                          model.method = "rf", verbose = FALSE)
  modal_mtry <- waves:::get_mode(result$model.performance$best.mtry)
  expect_equal(result$model$mtry, modal_mtry)
})

# ── SVM final model ────────────────────────────────────────────────────────────

test_that("train_spectra SVM final model does not include unique.id as predictor", {
  skip_on_cran()
  skip_if_not_installed("kernlab")
  result <- train_spectra(test_df, num.iterations = 3, tune.length = 3,
                          model.method = "svmLinear", verbose = FALSE)
  expect_false("unique.id" %in% result$model$coefnames)
  expect_equal(length(result$model$coefnames), sum(startsWith(names(test_df), "X")))
})

# ── SVM variable importance ────────────────────────────────────────────────────

test_that("svmLinear importance matches the weights of the fitted model", {
  skip_on_cran()
  skip_if_not_installed("kernlab")
  small_df <- test_df[, c("reference", paste0("X", seq(400, 2400, 50)))]
  spectra <- as.matrix(small_df[, -1])
  set.seed(1)
  result <- waves:::train_individual_model(small_df, spectra, "svmLinear",
                                           tune.length = 1, k.folds = 3)
  # Predictions from a linear model are a weighted sum of the scaled spectra, so
  # regressing them on the scaled spectra recovers the weights
  weights <- coef(lm(result$predictions ~ scale(spectra)))[-1]
  expect_equal(result$importance$Overall / max(result$importance$Overall),
               unname(abs(weights) / max(abs(weights))), tolerance = 1e-4)
})

# ── Performance statistics ─────────────────────────────────────────────────────

test_that("performance statistics match direct calculations", {
  skip_on_cran()
  result <- train_spectra(test_df, num.iterations = 2, tune.length = 3,
                          verbose = FALSE)
  for (i in 1:2) {
    pred <- result$predictions[result$predictions$Iteration == i, ]
    stats <- result$model.performance[i, ]
    error <- pred$predicted - pred$reference
    expect_equal(stats$RMSEp, sqrt(mean(error^2)))
    expect_equal(stats$Bias, mean(error))
    expect_equal(stats$R2p, cor(pred$predicted, pred$reference)^2)
    expect_equal(stats$R2sp, cor(pred$predicted, pred$reference,
                                 method = "spearman")^2)
  }
})

test_that("failed statistics are NA and do not change the user's environment", {
  suppressWarnings(
    result <- waves:::calculate_performance(c(1, 2), c(1, NA), 1, "pls",
                                            unique.ids = 1:2)
  )
  expect_true(is.na(result$results$RMSEp))
  expect_false(exists("spectacles.df", envir = globalenv(), inherits = FALSE))
})

# ── Seed ───────────────────────────────────────────────────────────────────────

test_that("seed changes the splits when sampling is not stratified", {
  skip_on_cran()
  ids <- lapply(c(1, 10), function(seed) {
    train_spectra(test_df, num.iterations = 2, tune.length = 2, seed = seed,
                  stratified.sampling = FALSE, verbose = FALSE)$predictions$unique.id
  })
  expect_false(identical(ids[[1]], ids[[2]]))
})
