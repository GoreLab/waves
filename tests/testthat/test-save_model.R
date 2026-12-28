library(waves)
library(magrittr)

test_df <- ikeogu.2017 %>%
  dplyr::filter(study.name == "C16Mcal") %>%
  dplyr::rename(reference = DMC.oven, unique.id = sample.id) %>%
  dplyr::select(unique.id, reference, dplyr::starts_with("X")) %>%
  na.omit()

# ── Seed forwarding ────────────────────────────────────────────────────────────

test_that("save_model forwards seed to test_spectra", {
  skip_on_cran()
  r1 <- save_model(test_df, write.model = FALSE, pretreatment = 1,
                   tune.length = 3, num.iterations = 3, seed = 1,
                   verbose = FALSE)
  r2 <- save_model(test_df, write.model = FALSE, pretreatment = 1,
                   tune.length = 3, num.iterations = 3, seed = 99999,
                   verbose = FALSE)
  expect_false(identical(r1$best.model.stats$RMSEp,
                         r2$best.model.stats$RMSEp))
})

test_that("save_model is reproducible with the same seed", {
  skip_on_cran()
  r1 <- save_model(test_df, write.model = FALSE, pretreatment = 1,
                   tune.length = 3, num.iterations = 3, seed = 42,
                   verbose = FALSE)
  r2 <- save_model(test_df, write.model = FALSE, pretreatment = 1,
                   tune.length = 3, num.iterations = 3, seed = 42,
                   verbose = FALSE)
  expect_identical(r1$best.model.stats$RMSEp, r2$best.model.stats$RMSEp)
})

# ── Output contract ────────────────────────────────────────────────────────────

test_that("save_model writes the file pair predict_spectra consumes", {
  skip_on_cran()
  tmp <- tempdir()
  save_model(test_df, write.model = TRUE, pretreatment = 1,
             model.save.folder = tmp, model.name = "sm_contract",
             tune.length = 3, num.iterations = 2, verbose = FALSE)
  expect_true(file.exists(file.path(tmp, "sm_contract.Rds")))
  expect_true(file.exists(file.path(tmp, "sm_contract_stats.csv")))
  # predict_spectra reads Pretreatment from the stats file
  stats <- utils::read.csv(file.path(tmp, "sm_contract_stats.csv"))
  expect_true("Pretreatment" %in% names(stats))
})

test_that("save_model selects a single best model across pretreatments", {
  skip_on_cran()
  result <- save_model(test_df, write.model = FALSE, pretreatment = 1:3,
                       tune.length = 3, num.iterations = 2, verbose = FALSE)
  expect_equal(nrow(result$best.model.stats), 1)
  expect_false(inherits(result$best.model, "list"))
})

test_that("save_model stats shape differs by pretreatment count", {
  skip_on_cran()
  # A single pretreatment returns the three-row mean/sd/mode summary, while
  # several return one row per pretreatment with suffixed column names.
  one <- save_model(test_df, write.model = FALSE, pretreatment = 1,
                    tune.length = 3, num.iterations = 2, verbose = FALSE)
  many <- save_model(test_df, write.model = FALSE, pretreatment = 1:3,
                     tune.length = 3, num.iterations = 2, verbose = FALSE)
  expect_equal(nrow(one$best.model.stats), 3)
  expect_true("RMSEp" %in% names(one$best.model.stats))
  expect_equal(nrow(many$best.model.stats), 1)
  expect_true("RMSEp_mean" %in% names(many$best.model.stats))
})

# ── Deprecated arguments ───────────────────────────────────────────────────────

test_that("save_model deprecated arguments warn", {
  skip_on_cran()
  # setup.R sets lifecycle_verbosity = "quiet" so deprecation warnings do not
  # clutter the suite; re-enable it for this test only.
  old <- options(lifecycle_verbosity = "warning")
  on.exit(options(old), add = TRUE)
  expect_warning(
    save_model(test_df, write.model = FALSE, pretreatment = 1,
               tune.length = 3, num.iterations = 2, verbose = FALSE,
               autoselect.preprocessing = TRUE),
    class = "lifecycle_warning_deprecated"
  )
})
