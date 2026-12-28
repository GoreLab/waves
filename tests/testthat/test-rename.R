library(waves)

wrappers <- c("AggregateSpectra", "DoPreprocessing", "FilterSpectra",
              "FormatCV", "PlotSpectra", "PredictFromSavedModel", "SaveModel",
              "TestModelPerformance", "TrainSpectralModel")

test_that("renamed functions pass every argument to the new function", {
  for (wrapper in wrappers) {
    fn <- getExportedValue("waves", wrapper)
    fn.call <- as.list(body(fn)[[length(body(fn))]])[-1]
    # Every argument should be passed as a variable, not a fixed value
    expect_true(all(vapply(fn.call, is.name, logical(1))), info = wrapper)
    expect_setequal(vapply(fn.call, deparse, character(1)),
                    names(formals(fn)))
    # Named arguments should be matched to the variable of the same name
    named <- fn.call[names(fn.call) != ""]
    passed <- vapply(named, deparse, character(1))
    if (wrapper == "SaveModel") {
      expect_equal(passed[["write.model"]], "save.model")
      passed <- passed[names(passed) != "write.model"]
    }
    expect_equal(unname(passed), names(passed), info = wrapper)
  }
})

test_that("renamed functions use the supplied arguments", {
  df <- ikeogu.2017[1:5, c("sample.id", paste0("X", 350:400))]
  expect_equal(DoPreprocessing(df, pretreatment = 2),
               pretreat_spectra(df, pretreatment = 2))
})
