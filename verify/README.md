# Verifying your run against the author's run

`expected_outputs.sha256` holds the SHA-256 checksums of every result table (`tables/*.csv`, including the
values plotted in each figure) and every processed data file (`data/processed/*.csv`) from the author's run.

`run_all.sh` checks them automatically at the end. To check by hand, from the project root:

```bash
sha256sum -c verify/expected_outputs.sha256          # Linux
shasum -a 256 -c verify/expected_outputs.sha256      # macOS
```

Every line should end in `OK`. Figures (PDF/PNG) are not checksummed: their bytes also depend on the installed
fonts and on file timestamps. Their content is covered by the `tables/<figure>_values.csv` files, which are.

Requirements for an exact match: the same raw file (`data/raw/CHECKSUM.sha256`), seed 2026 (set in the code),
and package versions close to those listed in the README; a different `psych` or pandas version can change the
last decimals of some estimates.
