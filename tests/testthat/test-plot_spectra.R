library(waves)

plot_df <- na.omit(ikeogu.2017[, c("sample.id", paste0("X", 400:500))])

test_that("plot_spectra accepts a NULL title with and without outliers", {
  no.outliers <- plot_spectra(plot_df, detect.outliers = FALSE,
                              alternate.title = NULL, verbose = FALSE)
  expect_true(ggplot2::is.ggplot(no.outliers))
  outliers <- plot_spectra(plot_df, detect.outliers = TRUE, window.size = 20,
                           alternate.title = NULL, verbose = FALSE)
  expect_match(outliers$labels$title, "Mahalanobis")
})

test_that("plot_spectra uses the supplied title", {
  result <- plot_spectra(plot_df, detect.outliers = FALSE,
                         alternate.title = "My title", verbose = FALSE)
  expect_equal(result$labels$title, "My title")
})
