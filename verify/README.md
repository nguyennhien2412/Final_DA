# Output Verification

`expected_outputs.sha256` contains SHA-256 checksums of the reference CSV outputs in `tables/` and `data/processed/`.

To verify reproduced outputs, run the following command from the repository root using Git Bash or Linux:

```bash
sha256sum -c verify/expected_outputs.sha256
```

Exact matches depend on the raw dataset, random seed, package versions and execution environment. Differences in numerical precision or CSV formatting may produce different checksums.

PDF and PNG figures are excluded because their file contents may vary across operating systems and fonts.
