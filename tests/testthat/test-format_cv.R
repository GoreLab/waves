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
    test_spectra(cv.scheme = "CV00",
                 trial1 = trial_a, trial2 = trial_b,
                 num.iterations = 2, tune.length = 3, verbose = FALSE)
  )
})

test_that("CV00 runs with all three trials", {
  skip_on_cran()
  expect_no_error(
    test_spectra(cv.scheme = "CV00",
                 trial1 = trial_a, trial2 = trial_b, trial3 = trial_c,
                 num.iterations = 2, tune.length = 3, verbose = FALSE)
  )
})

# ── trial3 is only used by CV0 and CV00 ────────────────────────────────────────

test_that("trial3 is ignored with a warning for CV1 and CV2", {
  for (scheme in c("CV1", "CV2")) {
    expect_warning(
      with <- format_cv(trial_a, trial_b, trial_c, cv.scheme = scheme, seed = 1),
      "trial3 is not used"
    )
    without <- format_cv(trial_a, trial_b, cv.scheme = scheme, seed = 1)
    expect_equal(with, without)
  }
})

test_that("trial3 is used without a warning for CV0 and CV00", {
  for (scheme in c("CV0", "CV00")) {
    expect_no_warning(
      with <- format_cv(trial_a, trial_b, trial_c, cv.scheme = scheme, seed = 1)
    )
    without <- format_cv(trial_a, trial_b, cv.scheme = scheme, seed = 1)
    expect_gt(nrow(with$train.set), nrow(without$train.set))
  }
})

test_that("test_spectra and train_spectra warn about unused trial3 only once", {
  skip_on_cran()
  count_warnings <- function(expr) {
    n <- 0
    withCallingHandlers(expr, warning = function(w) {
      if (grepl("trial3 is not used", conditionMessage(w))) n <<- n + 1
      invokeRestart("muffleWarning")
    })
    n
  }
  expect_equal(count_warnings(
    test_spectra(cv.scheme = "CV1", trial1 = trial_a, trial2 = trial_b,
                 trial3 = trial_c, pretreatment = 1:2, num.iterations = 2,
                 tune.length = 3, verbose = FALSE)
  ), 1)
  expect_equal(count_warnings(
    train_spectra(df = trial_a, cv.scheme = "CV1", trial1 = trial_a,
                  trial2 = trial_b, trial3 = trial_c, num.iterations = 2,
                  tune.length = 3, verbose = FALSE)
  ), 1)
})

# ── train.data and df are not needed with a CV scheme ────────────────────────────────────────────────────────────

test_that("test_spectra ignores train.data when cv.scheme is used", {
  skip_on_cran()
  run_cv <- function(...) {
    test_spectra(..., cv.scheme = "CV00", trial1 = trial_a, trial2 = trial_b,
                 num.iterations = 2, tune.length = 3, verbose = FALSE)
  }
  without <- run_cv()
  with <- run_cv(train.data = data.frame(unused = NA))
  expect_equal(without$summary.model.performance,
               with$summary.model.performance)
  expect_equal(without$predictions, with$predictions)
})

test_that("test_spectra still requires train.data without a CV scheme", {
  expect_error(
    test_spectra(num.iterations = 2, verbose = FALSE),
    "train.data must be provided"
  )
})

test_that("train_spectra and save_model ignore df when cv.scheme is used", {
  skip_on_cran()
  run_train <- function(...) {
    train_spectra(..., cv.scheme = "CV00", trial1 = trial_a, trial2 = trial_b,
                  num.iterations = 2, tune.length = 3, verbose = FALSE)
  }
  run_save <- function(...) {
    save_model(..., cv.scheme = "CV00", trial1 = trial_a, trial2 = trial_b,
               write.model = FALSE, num.iterations = 2, tune.length = 3,
               verbose = FALSE)
  }
  unused <- data.frame(unused = NA)
  expect_equal(run_train()$summary.model.performance,
               run_train(df = unused)$summary.model.performance)
  expect_equal(run_save()$best.model.stats,
               run_save(df = unused)$best.model.stats)
})

test_that("train_spectra and save_model still require df without a CV scheme", {
  expect_error(train_spectra(num.iterations = 2, verbose = FALSE),
               "df must be provided")
  expect_error(save_model(write.model = FALSE, verbose = FALSE),
               "df must be provided")
})

# ── test.data cannot be combined with a CV scheme ─────────────────────────────

test_that("test.data with cv.scheme is an error", {
  for (split in c(TRUE, FALSE)) {
    expect_error(
      test_spectra(cv.scheme = "CV00", trial1 = trial_a, trial2 = trial_b,
                   test.data = trial_c, split.test = split,
                   num.iterations = 2, verbose = FALSE),
      "test.data cannot be used with cv.scheme"
    )
    expect_error(
      train_spectra(cv.scheme = "CV00", trial1 = trial_a, trial2 = trial_b,
                    test.data = trial_c, split.test = split,
                    num.iterations = 2, verbose = FALSE),
      "test.data cannot be used with cv.scheme"
    )
  }
})

# ── Required arguments ─────────────────────────────────────────────────────────

test_that("cv.scheme requires trial1 and trial2, and says why", {
  expect_error(
    test_spectra(cv.scheme = "CV00",
                 trial3 = trial_c, num.iterations = 2, verbose = FALSE),
    "trial1 is the trial you want to predict"
  )
  expect_error(
    test_spectra(cv.scheme = "CV00",
                 trial1 = trial_a, num.iterations = 2, verbose = FALSE),
    "trial2 supplies training data"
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

# ── Stratified sampling ────────────────────────────────────────────────────────

test_that("stratified sampling is balanced when genotypes are not sorted", {
  set.seed(5)
  geno <- data.frame(unique.id = 1:40, genotype = sample(paste0("g", 1:40)),
                     X1 = rnorm(40))
  geno$reference <- as.numeric(sub("g", "", geno$genotype))
  for (seed in 1:20) {
    test.set <- format_cv(geno, geno, cv.scheme = "CV2", seed = seed)$test.set
    quartiles <- table(cut(test.set$reference, c(0, 10, 20, 30, 40)))
    expect_lte(diff(range(quartiles)), 1)
  }
})

# ── Seeds with a CV scheme ─────────────────────────────────────────────────────

test_that("seed changes the splits when a CV scheme is used", {
  skip_on_cran()
  ids <- lapply(c(1, 10), function(seed) {
    train_spectra(num.iterations = 2, cv.scheme = "CV1", trial1 = trial_a,
                  trial2 = trial_b, tune.length = 2, seed = seed,
                  verbose = FALSE)$predictions$unique.id
  })
  expect_false(identical(ids[[1]], ids[[2]]))
})

test_that("CV00 model is not trained on the genotypes used to test it", {
  skip_on_cran()
  for (seed in c(1, 7)) {
    result <- train_spectra(num.iterations = 1, cv.scheme = "CV00",
                            trial1 = trial_a, trial2 = trial_b,
                            tune.length = 2, seed = seed, verbose = FALSE)
    tested <- trial_a$genotype[trial_a$unique.id %in%
                                 result$predictions$unique.id]
    trained.ids <- result$model$model$reference
    expected <- trial_b[!trial_b$genotype %in% tested, ]
    expect_equal(as.numeric(trained.ids), expected$reference)
  }
})
