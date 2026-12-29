library(waves)

filter_df <- as.data.frame(na.omit(ikeogu.2017[, c("sample.id", "study.name",
                                     paste0("X", 400:500))]))

test_that("filter_spectra keeps metadata column names", {
  one <- filter_spectra(filter_df[, -2], num.col.before.spectra = 1,
                        window.size = 20, verbose = FALSE)
  expect_equal(names(one), names(filter_df[, -2]))
  two <- filter_spectra(filter_df, num.col.before.spectra = 2,
                        window.size = 20, verbose = FALSE)
  expect_equal(names(two), names(filter_df))
})

test_that("filter_spectra returns distances and all rows when filter = FALSE", {
  result <- filter_spectra(filter_df, filter = FALSE, return.distances = TRUE,
                           num.col.before.spectra = 2, window.size = 20,
                           verbose = FALSE)
  expect_equal(nrow(result), nrow(filter_df))
  expect_equal(which(names(result) == "h.distances"), 3)
  subset.cols <- as.matrix(filter_df[, seq(3, ncol(filter_df), 20)])
  expect_equal(unname(result$h.distances),
               unname(mahalanobis(subset.cols, colMeans(subset.cols),
                                  cov(subset.cols))))
})

test_that("filter_spectra stops when there are missing values", {
  missing <- filter_df
  missing[1, 5] <- NA
  expect_error(filter_spectra(missing, num.col.before.spectra = 2),
               "missing values")
})
