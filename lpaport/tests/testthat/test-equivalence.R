skip_if_not_installed("mclust")
library(mclust)

sim_data <- function(n = 120, d = 3, seed = 11) {
  set.seed(seed)
  A <- matrix(rnorm(n * d), n, d)
  B <- matrix(rnorm(n * d, 2.5, 0.7), n, d)
  C <- matrix(rnorm(n * d), n, d) %*% chol(0.5 ^ abs(outer(1:d, 1:d, "-")))
  C[, 1] <- C[, 1] + 4
  X <- rbind(A, B, C)
  colnames(X) <- paste0("dim", seq_len(d))
  X
}

far_points <- function(X) {
  rbind(apply(X, 2, max) + 8, apply(X, 2, min) - 8, colMeans(X))
}

multivariate_models <- c("EII", "VII", "EEI", "VEI", "EVI", "VVI",
                         "EEE", "VEE", "EVE", "VVE", "EEV", "VEV", "EVV", "VVV")

test_that("all fourteen covariance structures reproduce mclust::predict", {
  X <- sim_data()
  newX <- rbind(X, far_points(X))
  for (m in multivariate_models) {
    fit <- Mclust(X, G = 3, modelNames = m, verbose = FALSE)
    if (is.null(fit)) next
    tf <- tempfile(fileext = ".json")
    lpa_export(fit, tf)
    model <- lpa_read(tf)
    chk <- lpa_check(fit, model, data = newX)
    expect_lt(chk$max_abs_diff, 1e-10, label = paste(m, "max difference"))
    expect_equal(chk$agreement, 1, label = paste(m, "agreement"))
    expect_true(lpa_selfcheck(model)$pass, label = paste(m, "self-check"))
    expect_equal(model$form, if (substr(m, 3, 3) == "I") "diagonal" else "full",
                 label = paste(m, "covariance form"))
    conf <- lpa_conform(model, lpa_test_cases(fit, model))
    expect_true(all(conf$pass), label = paste(m, "conformance"))
  }
})

test_that("univariate models E and V are supported", {
  set.seed(5)
  x <- c(rnorm(80, 0), rnorm(80, 3), rnorm(80, 7, 2))
  for (m in c("E", "V")) {
    fit <- Mclust(x, G = 3, modelNames = m, verbose = FALSE)
    model <- lpa_export(fit)
    expect_equal(model$d, 1L)
    chk <- lpa_check(fit, model, data = matrix(c(x, -20, 40), ncol = 1))
    expect_lt(chk$max_abs_diff, 1e-10, label = m)
    expect_true(all(lpa_conform(model, lpa_test_cases(fit, model))$pass), label = m)
  }
})

test_that("a single-class model is supported", {
  X <- sim_data()
  fit <- Mclust(X, G = 1, verbose = FALSE)
  model <- lpa_export(fit)
  s <- lpa_score(model, X[1:5, ])
  expect_equal(s$p_1, rep(1, 5))
  expect_true(all(is.na(s$second_profile)))
})

test_that("models with a uniform noise component reproduce mclust::predict", {
  X <- sim_data()
  set.seed(9)
  noisy <- rbind(X, matrix(runif(30, -6, 10), 10, 3, dimnames = list(NULL, colnames(X))))
  init_noise <- c(rep(FALSE, nrow(X)), rep(TRUE, 10))
  for (m in c("EEI", "VVV")) {
    fit <- Mclust(noisy, G = 3, modelNames = m, verbose = FALSE,
                  initialization = list(noise = init_noise))
    model <- lpa_export(fit)
    expect_false(is.null(model$noise))
    chk <- lpa_check(fit, model, data = rbind(noisy, far_points(noisy)))
    expect_lt(chk$max_abs_diff, 1e-10, label = m)
    conf <- lpa_conform(model, lpa_test_cases(fit, model))
    expect_true(all(conf$pass), label = m)
  }
})

test_that("tidyLPA results are accepted", {
  skip_if_not_installed("tidyLPA")
  X <- as.data.frame(sim_data())
  tp <- suppressWarnings(tidyLPA::estimate_profiles(X, n_profiles = 3, models = 1))
  model <- lpa_export(tp)
  expect_equal(model$meta$mclust_model, "EEI")
  chk <- lpa_check(tp, model)
  expect_lt(chk$max_abs_diff, 1e-10)
})

test_that("JSON round trip is exact at 17 significant digits", {
  X <- sim_data()
  fit <- Mclust(X, G = 3, modelNames = "VVV", verbose = FALSE)
  tf <- tempfile(fileext = ".json")
  in_memory <- lpa_export(fit, tf)
  from_file <- lpa_read(tf)
  expect_identical(in_memory$classes, from_file$classes)
})
