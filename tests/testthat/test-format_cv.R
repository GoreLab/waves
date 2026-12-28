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

# ── Genotype overlap check ─────────────────────────────────────────────────────

test_that("overlap check works for tibbles as well as data.frames", {
  expect_true(length(intersect(trial_a$genotype, trial_b$genotype)) > 0)
  for (convert in list(as.data.frame, tibble::as_tibble)) {
    for (scheme in c("CV0", "CV2")) {
      expect_no_error(
        format_cv(trial1 = convert(trial_a), trial2 = convert(trial_b),
                  cv.scheme = scheme, seed = 1)
      )
    }
  }
})

test_that("genuinely non-overlapping genotypes still error for CV0 and CV2", {
  no1 <- trial_a
  no1$genotype <- seq_len(nrow(no1))
  no2 <- trial_b
  no2$genotype <- 1000 + seq_len(nrow(no2))
  for (scheme in c("CV0", "CV2")) {
    expect_error(
      format_cv(trial1 = no1, trial2 = no2, cv.scheme = scheme, seed = 1),
      "no overlapping genotypes"
    )
  }
})

test_that("format_cv test set is always a subset of trial1", {
  cv.list <- format_cv(trial1 = trial_a, trial2 = trial_b,
                       cv.scheme = "CV00", proportion.train = 0.7,
                       seed = 1)
  expect_true(all(cv.list$test.set$unique.id %in% trial_a$unique.id))
  expect_true(nrow(cv.list$test.set) < nrow(trial_a))
})
