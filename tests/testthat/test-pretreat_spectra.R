library(waves)

pretreat_df <- na.omit(ikeogu.2017[, c("sample.id", paste0("X", 400:500))])[1:5, ]
spectra <- as.matrix(pretreat_df[, -1])

test_that("pretreatments match direct calculations", {
  result <- pretreat_spectra(pretreat_df, pretreatment = 1:13)
  expect_length(result, 13)
  values <- function(x) unname(as.matrix(x[, -1]))
  snv <- t(apply(spectra, 1, function(x) (x - mean(x)) / sd(x)))
  expect_equal(values(result$Raw_data), unname(spectra))
  expect_equal(values(result$SNV), unname(snv))
  expect_equal(values(result$D1), unname(t(apply(spectra, 1, diff))))
  expect_equal(values(result$D2),
               unname(t(apply(spectra, 1, diff, differences = 2))))
  expect_equal(values(result$SNV1D), unname(t(apply(snv, 1, diff))))
})

test_that("each sample is pretreated independently", {
  all.samples <- pretreat_spectra(pretreat_df, pretreatment = 1:13)
  one.sample <- pretreat_spectra(pretreat_df[1, ], pretreatment = 1:13)
  for (method in names(all.samples)) {
    expect_equal(unlist(one.sample[[method]][1, -1]),
                 unlist(all.samples[[method]][1, -1]), info = method)
  }
})
