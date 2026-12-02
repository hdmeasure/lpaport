# lpaport <img src="lpaport/man/figures/logo.png" align="right" height="139" alt="lpaport logo" />

Portable latent profile (Gaussian mixture) models. Fit a model in R with
`mclust` or `tidyLPA`, export it to one self-describing JSON file, classify new
respondents in R, JavaScript, or Python, and verify that every scorer agrees
with `mclust`.

| Folder | Content |
|---|---|
| `lpaport/` | R package: export, preprocessing recipes, reference scorer, conformance tests |
| `js/` | Dependency-free scorer for browsers, Node.js, and Google Apps Script |
| `python/` | Pure-Python scorer and command line tool |
| `conformance/` | Shared conformance fixtures (simulated data) |

## Install

```r
# install.packages("remotes")
remotes::install_github("hdmeasure/lpaport", subdir = "lpaport")
```

For JavaScript (browsers and Node.js):

```bash
npm install lpaport
```

In Google Apps Script, copy `js/lpaport.js` into the project. For Python:

```bash
pip install "git+https://github.com/hdmeasure/lpaport.git#subdirectory=python"
```

## Verify

```bash
sh conformance/run_all.sh
```

The model file format is described by
`lpaport/inst/schema/lpaport-1.0.schema.json`. A scorer in another language is
correct when it reproduces every case in `conformance/*/cases.json`.

License: MIT.
