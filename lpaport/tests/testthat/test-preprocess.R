skip_if_not_installed("mclust")
library(mclust)

dims <- c("PROBLEM", "QUESTION", "HYPOTHESIS", "DESIGN", "ANALYSIS", "CONCLUSION")

fit_sim <- function() {
  rec <- lpa_example_recipe()
  Z <- lpaport:::apply_recipe(rec, inquiry_sim, dims)$dims
  list(rec = rec, Z = Z, fit = Mclust(Z, G = 4, modelNames = "EEI", verbose = FALSE))
}

test_that("recipe is verified against calibration data and survives a round trip", {
  o <- fit_sim()
  tf <- tempfile(fileext = ".json")
  m <- lpa_export(o$fit, tf, preprocess = o$rec, raw_data = inquiry_sim)
  expect_equal(m$meta$recipe_check$n, nrow(inquiry_sim))
  expect_lt(m$meta$recipe_check$max_abs_diff, 1e-12)
  expect_true(lpa_selfcheck(tf)$pass)
  conf <- lpa_conform(tf, lpa_test_cases(o$fit, m, raw_data = inquiry_sim))
  expect_true(all(conf$pass))
  expect_equal(lpa_score(m, inquiry_sim)$profile,
               lpa_score(m, o$Z, input = "dims")$profile)
})

test_that("a recipe that does not reproduce the calibration scores is refused", {
  o <- fit_sim()
  bad <- o$rec
  k <- which(vapply(bad$steps, `[[`, "", "op") == "weighted_mean")[1]
  bad$steps[[k]]$weights <- c(1, 1, 1)
  expect_error(lpa_export(o$fit, preprocess = bad, raw_data = inquiry_sim),
               "does not reproduce")
  shuffled <- inquiry_sim[sample(nrow(inquiry_sim)), ]
  expect_error(lpa_export(o$fit, preprocess = o$rec, raw_data = shuffled),
               "does not reproduce")
})

test_that("missing, blank, and impossible raw values are handled", {
  o <- fit_sim()
  m <- lpa_export(o$fit, preprocess = o$rec)
  new <- inquiry_sim[rep(1, 5), ]
  new$I1_answer <- c("1", "", "  ", "2", "x")
  new[1:5, -1] <- inquiry_sim[1, -1]
  s <- lpa_score(m, new)
  expect_equal(s$status, c("ok", "ok", "ok", "invalid", "invalid"))
  expect_equal(s$note[4], "invalid: I1_answer")
  expect_true(all(is.na(s$profile[4:5])))
  expect_equal(s$PROBLEM[2], s$PROBLEM[3])
  expect_error(lpa_score(m, data.frame(zzz = 1)), "none of the raw")
})

test_that("recipes are validated when built", {
  expect_error(lpa_recipe(lpa_input("a"), lpa_weighted_mean("m", c("a", "b"))), "undefined")
  expect_error(lpa_recipe(lpa_input(c("a", "a"))), "Duplicated")
  expect_error(lpa_combine("c", c("a", "b"), rbind(c(0, 0, 1), c(0, 0, 2))), "twice")
  expect_error(lpa_standardize("z", "a", 0, -1), "positive")
  o <- fit_sim()
  expect_error(lpa_export(o$fit, preprocess = lpa_recipe(lpa_input("a"))), "does not produce")
})
