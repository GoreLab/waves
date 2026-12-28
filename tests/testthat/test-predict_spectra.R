library(waves)

predict_df <- ikeogu.2017[, c("sample.id", "DMC.oven", paste0("X", 1000:1100))]
names(predict_df)[1:2] <- c("unique.id", "reference")
predict_df <- na.omit(predict_df)
train_df <- predict_df[1:80, ]
new_df <- predict_df[81:100, -2]

save_and_predict <- function(new.data, model.method = "pls", pretreatment = 1) {
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  saved <- save_model(train_df, pretreatment = pretreatment,
                      model.save.folder = folder, model.name = "m",
                      model.method = model.method, tune.length = 3,
                      num.iterations = 1, k.folds = 3, verbose = FALSE)
  lapply(new.data, predict_spectra,
         model.stats.location = file.path(folder, "m_stats.csv"),
         model.location = file.path(folder, "m.Rds"),
         model.method = model.method)
}

test_that("predict_spectra matches predictions made directly from the model", {
  skip_on_cran()
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  saved <- save_model(train_df, pretreatment = 2, model.save.folder = folder,
                      model.name = "m", tune.length = 3, num.iterations = 1,
                      k.folds = 3, verbose = FALSE)
  result <- predict_spectra(new_df, file.path(folder, "m_stats.csv"),
                            file.path(folder, "m.Rds"))
  snv <- as.matrix(pretreat_spectra(new_df, pretreatment = 2)[, -1])
  direct <- predict(saved$best.model, newdata = snv,
                    ncomp = saved$best.model$ncomp)
  expect_equal(result$predicted.values, as.numeric(direct))
  expect_equal(result$unique.id, new_df$unique.id)
})

test_that("predictions do not depend on column order or extra columns", {
  skip_on_cran()
  methods <- c("pls", "rf")
  if (requireNamespace("kernlab", quietly = TRUE)) {
    methods <- c(methods, "svmLinear", "svmRadial")
  }
  for (method in methods) {
    result <- save_and_predict(list(
      original = new_df,
      reversed = new_df[, c(1, ncol(new_df):2)],
      extra = predict_df[81:100, ],
      one.sample = new_df[1, ]
    ), model.method = method)
    expect_equal(result$reversed, result$original, info = method)
    expect_equal(result$extra, result$original, info = method)
    expect_equal(result$one.sample$predicted.values,
                 result$original$predicted.values[1], info = method)
  }
})

test_that("predict_spectra stops for missing values and missing wavelengths", {
  skip_on_cran()
  missing.value <- new_df[1:2, ]
  missing.value[1, 5] <- NA
  expect_error(save_and_predict(list(missing.value)), "missing spectral values")
  expect_error(save_and_predict(list(new_df[, -5])), "all of the wavelengths")
})
