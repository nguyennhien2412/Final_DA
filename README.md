# One Verdict or Many?

**An Exploratory Factor Analysis of Developers' Perceived AI Usefulness Across Software Development Tasks: Evidence from the 2026 Stack Overflow Developer Survey**

Final Individual Project — Research Through Data Visualisation.

## 1. Research Overview

This study investigates whether developers' perceived AI usefulness across seven software development tasks is better represented by a single general factor or multiple correlated latent dimensions.

The analysis addresses three research questions:

- **RQ1 — Explore & Describe:** Explore task-specific usefulness ratings, "Not applicable" response rates and correlations.
- **RQ2 — Apply & Validate:** Identify latent dimensions using ordinal Exploratory Factor Analysis (EFA) and evaluate the stability of the retained factor structure.
- **RQ3 — Explain & Compare:** Examine associations between estimated factor scores, AI coding-assistant usage frequency and trust in AI output.

## 2. Dataset

Source: [2026 Stack Overflow Developer Survey](https://survey.stackoverflow.co/).

- Original dataset: 30,903 responses.
- Eligible analytic sample: 10,091 respondents.
- Complete-case EFA sample: 6,534 respondents.

The raw survey data and questionnaire schema are located in `data/raw/`.

## 3. Source Code

| File                               | Purpose                                               |
| ---------------------------------- | ----------------------------------------------------- |
| `notebooks/01_profiling_eda.ipynb` | Data profiling, preparation and EDA (RQ1)             |
| `R/00_install_packages.R`          | Install required R packages                           |
| `R/02_efa.R`                       | Ordinal EFA, validation and factor scoring (RQ2)      |
| `R/02_efa.Rmd`                     | R Markdown report for RQ2                             |
| `R/03_rq3.R`                       | Factor-score associations with AI use and trust (RQ3) |
| `R/03_rq3.Rmd`                     | R Markdown report for RQ3                             |
| `R/figstyle.R`                     | Shared R visualisation settings                       |
| `src/figstyle.py`                  | Shared Python visualisation settings                  |

## 4. How to Reproduce

### Requirements

- Python ≥ 3.11
- R ≥ 4.3
- Jupyter Notebook
- Pandoc (for R Markdown rendering)
- Bash (Git Bash or WSL on Windows)

### Step 1 — Install dependencies

From the repository root, run:

```bash
pip install -r requirements.txt
Rscript R/00_install_packages.R
```

### Step 2 — Execute the analysis

**Option A: Run the complete pipeline**

```bash
bash run_all.sh
```

This executes the Python notebook and renders the R Markdown reports in sequence.

**Option B: Run each stage separately**

Stage 1 — Data profiling, preparation and EDA:

```bash
cd notebooks
jupyter nbconvert --to notebook --execute --inplace 01_profiling_eda.ipynb
cd ..
```

Stage 2 — Ordinal EFA, validation and factor scoring:

```bash
Rscript R/02_efa.R
```

Stage 3 — Associations with AI usage and trust:

```bash
Rscript R/03_rq3.R
```

The reported research results were generated using the standalone R scripts. Alternatively, the corresponding `.Rmd` files can be rendered using RStudio.

### Step 3 — Review the outputs

| Directory         | Generated outputs                                |
| ----------------- | ------------------------------------------------ |
| `data/processed/` | Analytic dataset, codebook and factor scores     |
| `figures/`        | Research visualisations in PDF and PNG formats   |
| `tables/`         | Statistical results and underlying figure values |

Randomised analyses use seed `2026`. All analytical stages should be executed in sequence.
