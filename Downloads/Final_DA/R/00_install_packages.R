# Installs the R packages used in Stages 2-3 (tested with R 4.3.3).
# Versions used: psych 2.4.1, GPArotation 2024.2.1, ggplot2 3.4.4, dplyr 1.1.4, tidyr 1.3.1,
# readr 2.1.5, patchwork 1.2.0, scales 1.3.0, stringr 1.5.1, rmarkdown 2.25, knitr 1.45 (pandoc 3.1.3).
pkgs <- c("psych", "GPArotation", "ggplot2", "dplyr", "tidyr", "readr", "patchwork",
          "scales", "stringr", "rmarkdown", "knitr")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
cat("All packages available:", all(vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)), "\n")
