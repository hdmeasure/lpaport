# lpaport <img src="man/figures/logo.png" align="right" height="139" alt="lpaport logo" />

Portable latent profile (Gaussian mixture) models: fit in R, classify
anywhere, and verify that every scorer agrees with `mclust`.

```r
library(lpaport)
library(mclust)
fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV")
path <- tempfile(fileext = ".json")
model <- lpa_export(fit, path)
lpa_check(fit, path)
lpa_score(model, iris[1:3, 1:4])
```

See `vignette("lpaport")` for the complete workflow. JavaScript and Python
scorers that read the same file are at
<https://github.com/hdmeasure/lpaport>.
