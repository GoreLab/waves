library(waves)
library(magrittr)

cv_df <- ikeogu.2017 %>%
  dplyr::mutate(genotype = rep(1:35, length.out = nrow(ikeogu.2017))) %>%
  dplyr::rename(reference = DMC.oven, unique.id = sample.id) %>%
  dplyr::select(unique.id, genotype, reference, dplyr::starts_with("X")) %>%
  na.omit()

trial_a <- cv_df[1:60, ]
trial_b <- cv_df[61:120, ]
trial_c <- cv_df[121:nrow(cv_df), ]

# ── Optional trial3 ────────────────────────────────────────────────────────────

test_that("process_pretreatment_data returns NULL trial3 when none supplied", {
  processed <- waves:::process_pretreatment_data(
    df.list = list(Raw_data = rbind(trial_a, trial_b)),
    methods.list = "Raw_data", i = 1,
    n.train = nrow(trial_a) + nrow(trial_b), n.test = 0,
    cv.scheme = "CV00", trial1 = trial_a, trial2 = trial_b, trial3 = NULL
  )
  expect_null(processed$trial3)
})

test_that("process_pretreatment_data slices trial3 correctly when supplied", {
  processed <- waves:::process_pretreatment_data(
    df.list = list(Raw_data = rbind(trial_a, trial_b, trial_c)),
    methods.list = "Raw_data", i = 1,
    n.train = nrow(trial_a) + nrow(trial_b) + nrow(trial_c), n.test = 0,
    cv.scheme = "CV00", trial1 = trial_a, trial2 = trial_b, trial3 = trial_c
  )
  expect_equal(nrow(processed$trial3), nrow(trial_c))
  expect_equal(processed$trial3$unique.id, trial_c$unique.id)
})

# ── CV schemes run with and without trial3 ─────────────────────────────────────

test_that("CV00 runs with only trial1 and trial2", {
  skip_on_cran()
  expect_no_error(
    test_spectra(train.data = trial_a, cv.scheme = "CV00",
                 trial1 = trial_a, trial2 = trial_b,
                 num.iterations = 2, tune.length = 3, verbose = FALSE)
  )
})

test_that("CV00 runs with all three trials", {
  skip_on_cran()
  expect_no_error(
    test_spectra(train.data = trial_a, cv.scheme = "CV00",
                 trial1 = trial_a, trial2 = trial_b, trial3 = trial_c,
                 num.iterations = 2, tune.length = 3, verbose = FALSE)
  )
})
