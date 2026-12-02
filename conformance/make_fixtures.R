# Generates the shared conformance fixtures for the R, JavaScript, and Python
# scorers. All data are simulated.
# Run from the repository root:  Rscript conformance/make_fixtures.R
suppressMessages({devtools::load_all("lpaport", quiet = TRUE); library(mclust)})

sim <- function(d, seed) {
  set.seed(seed); n <- 150
  A <- matrix(rnorm(n * d), n); B <- matrix(rnorm(n * d, 2.5, .7), n)
  C <- matrix(rnorm(n * d), n) %*% chol(0.5^abs(outer(1:d, 1:d, "-"))); C[, 1] <- C[, 1] + 4
  X <- rbind(A, B, C); colnames(X) <- paste0("dim", 1:d); X
}

write_fixture <- function(name, fit, ...) {
  dir.create(file.path("conformance", name), showWarnings = FALSE)
  m <- lpa_export(fit, file.path("conformance", name, "model.json"), model_version = "test", ...)
  tc <- lpa_test_cases(fit, m, file = file.path("conformance", name, "cases.json"))
  r <- lpa_conform(m, tc)
  cat(sprintf("%-14s %-4s G=%d d=%d  %s\n", name, fit$modelName, fit$G, m$d,
              capture.output(print(r))[1]))
}

X3 <- sim(3, 1); X4 <- sim(4, 2); X6 <- sim(6, 3)
write_fixture("eei_d6", Mclust(X6, G = 3, modelNames = "EEI", verbose = FALSE),
      labels = c("Low", "Middle", "High"))
write_fixture("vvv_d4", Mclust(X4, G = 3, modelNames = "VVV", verbose = FALSE), order = "size")
write_fixture("eve_d3", Mclust(X3, G = 4, modelNames = "EVE", verbose = FALSE), borderline = 0.8)
set.seed(4); x1 <- c(rnorm(100), rnorm(100, 3), rnorm(100, 7, 2))
write_fixture("v_univariate", Mclust(x1, G = 3, modelNames = "V", verbose = FALSE))
set.seed(5); Xn <- rbind(X3, matrix(runif(45, -6, 10), 15, 3, dimnames = list(NULL, colnames(X3))))
write_fixture("vvv_noise", Mclust(Xn, G = 3, modelNames = "VVV", verbose = FALSE,
                          initialization = list(noise = c(rep(FALSE, nrow(X3)), rep(TRUE, 15)))))
write_fixture("single_class", Mclust(X3, G = 1, modelNames = "XXX", verbose = FALSE))

# Model with a preprocessing recipe: simulated two-tier data (inquiry_sim).
rec <- lpa_example_recipe()
dm <- c("PROBLEM", "QUESTION", "HYPOTHESIS", "DESIGN", "ANALYSIS", "CONCLUSION")
Z <- lpaport:::apply_recipe(rec, inquiry_sim, dm)$dims
ft <- Mclust(Z, G = 4, modelNames = "EEI", verbose = FALSE)
dir.create("conformance/two_tier_raw", showWarnings = FALSE)
m <- lpa_export(ft, "conformance/two_tier_raw/model.json", model_version = "test",
                preprocess = rec, raw_data = inquiry_sim,
                labels = c("Developing", "Design-leaning", "Question-leaning", "Proficient"))
tc <- lpa_test_cases(ft, m, raw_data = inquiry_sim, file = "conformance/two_tier_raw/cases.json")
cat("two_tier_raw  ", capture.output(print(lpa_conform(m, tc)))[1], "\n")

# Recipe with recoding, standardization, ranges, and missing values without substitute.
set.seed(8)
r2 <- lpa_recipe(
  inputs = c(lpa_input(c("a", "b"), min = 1, max = 5), lpa_input("c", values = 1:5, missing = 3),
             lpa_input("age")),
  lpa_recode("c_rev", "c", 1:5, 5:1),
  lpa_weighted_mean("ab", c("a", "b")),
  lpa_standardize("z1", "ab", 3, 1.1),
  lpa_standardize("z2", "c_rev", 3, 1.2),
  lpa_standardize("z3", "age", 20, 4))
raw2 <- data.frame(a = sample(1:5, 300, TRUE), b = sample(1:5, 300, TRUE),
                   c = sample(1:5, 300, TRUE), age = round(rnorm(300, 20, 4), 1))
Z2 <- lpaport:::apply_recipe(r2, raw2, c("z1", "z2", "z3"))$dims
f2 <- Mclust(Z2, G = 2, modelNames = "VVV", verbose = FALSE)
dir.create("conformance/recode_standardize", showWarnings = FALSE)
m2 <- lpa_export(f2, "conformance/recode_standardize/model.json", model_version = "test",
                 preprocess = r2, raw_data = raw2)
tc2 <- lpa_test_cases(f2, m2, raw_data = raw2, file = "conformance/recode_standardize/cases.json")
cat("recode_standardize ", capture.output(print(lpa_conform(m2, tc2)))[1], "\n")
