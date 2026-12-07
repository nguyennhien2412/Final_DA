# One Verdict or Many?

**An Exploratory Factor Analysis of Developers' Perceived AI Usefulness Across Software Development Tasks: Evidence from the 2026 Stack Overflow Developer Survey**

Final Individual Project — Research Through Data Visualisation.

## 1. Research Overview

This study investigates whether developers' perceived AI usefulness across seven software development tasks is better represented by a single general factor or multiple correlated latent dimensions.

The analysis addresses three research questions:

- **RQ1 — Explore & Describe:** Examine task-specific usefulness ratings, "Not applicable" response rates and associations across tasks.
- **RQ2 — Apply & Validate:** Identify latent dimensions using ordinal Exploratory Factor Analysis (EFA) and evaluate the stability of the retained factor structure.
- **RQ3 — Explain & Compare:** Examine associations between estimated factor scores, AI coding-assistant usage frequency and trust in AI output.

The study focuses on self-reported perceptions rather than objective AI effectiveness. Findings are exploratory, and associations are interpreted as non-causal.

## 2. Dataset

Source: [2026 Stack Overflow Developer Survey](https://survey.stackoverflow.co/).

- Original dataset: 30,903 responses.
- Eligible analytic sample: 10,091 respondents.
- Complete-case EFA sample: 6,534 respondents.

Before running the analysis, ensure that the following files are available in `data/raw/`:

- `survey_results_public.csv`
- `survey_results_schema.csv`

The raw response file is not included in the GitHub repository due to GitHub's file size limit. Download it from the original survey website and place it in `data/raw/`.

## 3. Requirements

- Python and Jupyter Notebook
- R and RStudio
- Python packages listed in `requirements.txt`
- R packages specified in `R/00_install_packages.R`

## 4. How to Reproduce

Execute the following steps in order.

### Step 1 — Install dependencies

From the repository root, install the Python packages:

```bash
python -m pip install -r requirements.txt
```

Open RStudio and set the working directory to the repository root using **Session → Set Working Directory → Choose Directory**.

Install the required R packages:

```r
source("R/00_install_packages.R")
```

### Step 2 — Data Profiling, Preparation and EDA (RQ1)

Open the following notebook in Jupyter Notebook:

```text
notebooks/01_profiling_eda.ipynb
```

Restart the kernel and run all cells sequentially.

### Step 3 — Ordinal EFA and Validation (RQ2)

Restart the R session in RStudio, ensure that the working directory is the repository root, and execute:

```r
source("R/02_efa.R")
```

This stage performs ordinal EFA, factor retention, sensitivity analyses and factor scoring.

### Step 4 — Factor-Score Associations (RQ3)

In RStudio, execute:

```r
source("R/03_rq3.R")
```

This stage examines associations between estimated factor scores, AI coding-assistant usage frequency and trust in AI output.

### Step 5 — Verify the Results

Open Git Bash or a compatible terminal from the repository root:

```bash
sha256sum -c verify/expected_outputs.sha256
```

The checksums compare the generated CSV files with the reference outputs. Exact matches may depend on package versions, operating systems and numerical precision.

## 5. Generated Outputs

| Directory         | Contents                                         |
| ----------------- | ------------------------------------------------ |
| `data/processed/` | Analytic dataset, codebook and factor scores     |
| `figures/`        | Research visualisations in PDF and PNG formats   |
| `tables/`         | Statistical results and underlying figure values |
| `verify/`         | Reference output checksums                       |

The `.Rmd` files are supplementary analysis reports. The standalone `.R` scripts are the primary scripts used to generate the reported R results.

All randomised analyses use seed `2026`.
