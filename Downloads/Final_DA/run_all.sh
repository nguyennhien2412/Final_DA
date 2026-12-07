#!/usr/bin/env bash
# Reproduces every table and figure from the raw survey file, in order.
# Usage (from the project root):  bash run_all.sh
set -euo pipefail
export LANG=C.UTF-8 LC_ALL=C.UTF-8          # UTF-8 labels (Φ, ρ, ≥) in R figures and tables
cd "$(dirname "$0")"

test -f data/raw/survey_results_public.csv -o -f data/raw/survey_results_public.csv.gz \
  || { echo "Missing data/raw/survey_results_public.csv — see README, section Data."; exit 1; }
if [ -f data/raw/survey_results_public.csv ] && command -v sha256sum >/dev/null; then
  (cd data/raw && sha256sum -c CHECKSUM.sha256) || echo "WARNING: raw file differs from the version analysed."
fi

echo "== Stage 1 (Python): profiling, preparation, EDA — RQ1"
(cd notebooks && jupyter nbconvert --to notebook --execute --inplace 01_profiling_eda.ipynb \
   && jupyter nbconvert --to html 01_profiling_eda.ipynb)

echo "== Stage 2 (R): ordinal EFA and validation — RQ2"
Rscript -e 'rmarkdown::render("R/02_efa.Rmd", quiet = TRUE)'

echo "== Stage 3 (R): factor scores vs. AI use and trust — RQ3"
Rscript -e 'rmarkdown::render("R/03_rq3.Rmd", quiet = TRUE)'

echo "== Verification: compare result tables with the author's run"
if command -v sha256sum >/dev/null; then
  sha256sum -c verify/expected_outputs.sha256 --quiet && echo "All result tables match the author's run." \
    || echo "Some tables differ from the author's run (see the lines above)."
fi

echo "Done: figures/ (fig01–fig09, figS1–figS4), tables/, data/processed/, rendered reports in notebooks/ and R/."
