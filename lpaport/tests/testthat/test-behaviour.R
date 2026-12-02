skip_if_not_installed("mclust")
library(mclust)

make_fit <- function(seed = 21) {
  set.seed(seed)
  X <- rbind(matrix(rnorm(300, 0), 100), matrix(rnorm(300, 3), 100),
             cbind(rnorm(100, 0), rnorm(100, 3), rnorm(100, -2)))
  colnames(X) <- c("a", "b", "c")
  list(X = X, fit = Mclust(X, G = 3, modelNames = "EEI", verbose = FALSE))
}

test_that("ordering by mean puts the lowest profile first", {
  o <- make_fit()
  model <- lpa_export(o$fit, order = "mean")
  avg <- vapply(model$classes, function(k) mean(k$mean), numeric(1))
  expect_equal(order(avg), 1:3)
})

test_that("reference ordering recovers the profile order after refitting", {
  o <- make_fit()
  first <- lpa_export(o$fit, order = "size", labels = c("A", "B", "C"))
  # Refit on a permuted copy of the data: mclust may number classes differently.
  set.seed(99)
  refit <- Mclust(o$X[sample(nrow(o$X)), ], G = 3, modelNames = "EEI", verbose = FALSE)
  perm <- lpa_order(refit, by = "reference", reference = first)
  second <- lpa_export(refit, order = perm, labels = c("A", "B", "C"))
  m1 <- t(vapply(first$classes, `[[`, numeric(3), "mean"))
  m2 <- t(vapply(second$classes, `[[`, numeric(3), "mean"))
  expect_lt(max(abs(m1 - m2)), 0.05)
})

test_that("an explicit order must be a permutation", {
  o <- make_fit()
  expect_error(lpa_export(o$fit, order = c(1L, 1L, 2L)), "permutation")
})

test_that("columns are matched by name and incomplete rows are not scored", {
  o <- make_fit()
  model <- lpa_export(o$fit)
  shuffled <- o$X[1:4, c("c", "a", "b")]
  expect_equal(lpa_score(model, shuffled)$p_1, lpa_score(model, o$X[1:4, ])$p_1)
  with_na <- o$X[1:3, ]
  with_na[2, "b"] <- NA
  s <- lpa_score(model, with_na)
  expect_equal(s$status, c("ok", "incomplete", "ok"))
  expect_true(is.na(s$profile[2]))
  expect_error(lpa_score(model, o$X[1:2, c("a", "b")]), "lack")
})

test_that("borderline and region flags behave as documented", {
  o <- make_fit()
  model <- lpa_export(o$fit, borderline = 0.9)
  s <- lpa_score(model, o$X)
  expect_identical(s$borderline, s$confidence < 0.9)
  expect_true(all(is.na(s$second_profile[!s$borderline])))
  expect_true(all(!is.na(s$second_profile[s$borderline])))
  expect_false(any(s$out_of_range))
  far <- lpa_score(model, matrix(c(30, 30, 30), 1, dimnames = list(NULL, c("a", "b", "c"))))
  expect_true(far$out_of_range)
  expect_true(far$atypical)
  expect_true(is.finite(far$confidence))
})

test_that("a hand-edited model file fails its self-check", {
  o <- make_fit()
  tf <- tempfile(fileext = ".json")
  lpa_export(o$fit, tf)
  txt <- readLines(tf)
  i <- grep("\"log_det\"", txt)[1]
  txt[i] <- sub(": *(-?[0-9.eE+-]+)", ": 1.5", txt[i])
  writeLines(txt, tf)
  expect_false(lpa_selfcheck(tf)$pass)
  expect_error(lpa_score(tf, o$X[1, , drop = FALSE]), "self-check")
})

test_that("files with an unknown schema version are rejected", {
  o <- make_fit()
  tf <- tempfile(fileext = ".json")
  lpa_export(o$fit, tf)
  txt <- sub("\"lpaport\": \"1.0\"", "\"lpaport\": \"2.0\"", readLines(tf))
  writeLines(txt, tf)
  expect_error(lpa_read(tf), "not supported")
})

test_that("test cases avoid responses lying exactly on the atypical threshold", {
  set.seed(123)
  # n = 1001 puts the 0.999 quantile exactly on one calibration response.
  X <- rbind(matrix(rnorm(1002), 501), matrix(rnorm(1000, 4), 500))
  colnames(X) <- c("a", "b")
  fit <- Mclust(X, G = 2, modelNames = "VVV", verbose = FALSE)
  m <- lpa_export(fit)
  tc <- lpa_test_cases(fit, m, n_random = 200)
  thr <- m$region$mahalanobis2_max
  ids <- vapply(tc$cases, `[[`, "", "id")
  inputs <- t(vapply(tc$cases[!grepl("^(all|far|centre)", ids)], function(cs) unlist(cs$input), numeric(2)))
  s <- lpaport:::score_core(m, inputs)
  k <- s$profile
  q <- vapply(seq_len(nrow(inputs)), function(i) {
    cl <- m$classes[[k[i]]]
    sum(((inputs[i, ] - cl$mean) %*% t(cl$inv))^2)
  }, numeric(1))
  expect_true(all(abs(q - thr) > 1e-8 * thr))
  expect_true(all(lpa_conform(m, tc)$pass))
})
