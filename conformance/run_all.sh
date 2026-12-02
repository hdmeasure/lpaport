#!/bin/sh
# Runs the conformance tests of all three scorers on every fixture.
# Run from the repository root:  sh conformance/run_all.sh [fixture folder]
set -e
FX="${1:-conformance}"
echo "== R"
Rscript -e 'suppressMessages(devtools::load_all("lpaport", quiet = TRUE))
  fx <- commandArgs(TRUE)[1]
  for (n in sort(list.files(fx))) { d <- file.path(fx, n)
    if (!file.exists(file.path(d, "model.json"))) next
    r <- lpa_conform(file.path(d, "model.json"), file.path(d, "cases.json"))
    cat(sprintf("%s  %-14s %s", if (all(r$pass)) "PASS" else "FAIL", n, capture.output(print(r))[1]), "\n") }' "$FX"
echo "== JavaScript"
node js/test/run.js "$FX"
echo "== Python"
LPAPORT_FIXTURES="$FX" python3 -m unittest discover -s python/tests 2>&1 | grep -E "PASS|FAIL|OK|Error"
