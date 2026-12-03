# Project 3: Customer Segmentation, Retention Modeling, and Marketing Allocation

**Math 167R · Dhruv Shah**

Turns 1.47M grocery transactions (dunnhumby *Complete Journey*) into a $1,000,000 marketing plan:

1. **Features** – one row per household from Jan 1 to Sep 30, 2017 (RFM, basket size, breadth, promotion use, spending trend, product-mix roll-ups).
2. **Outcome** – `retained = 1` if the household bought anything Oct 1 to Dec 31, 2017.
3. **PCA** – 8 behavior variables reduced to 3 dimensions: engagement & value, promotion sensitivity, momentum (76% of variance).
4. **k-means** – k = 4 chosen by silhouette, elbow, bootstrap stability, size, and actionability.
5. **Segments** – 4 clusters + 1 rule-based overlay = 5 business segments (VIP Loyal, High-Value Declining, Promotion-Driven Growth, Occasional Room to Grow, Lapsing Low-Value).
6. **Logistic regression** – RFM model, test AUC 0.88, well calibrated; PCA scores and clusters do not improve it; multicollinearity diagnosed with VIF.
7. **Budget** – evidence-based, non-equal $1M allocation with a randomized holdout design to measure incremental impact.

The rendered report is `Project3_Customer_Segmentation.html` (self-contained, open it in any browser).

## How to reproduce

Requirements: R >= 4.1. Quarto >= 1.4 is needed only to re-render the HTML report. RStudio is **not** required.

Install the packages once (in an R console):

```r
install.packages(c("completejourney", "tidyverse", "cluster", "factoextra",
                   "pROC", "car", "scales", "patchwork", "knitr", "rmarkdown"))
```

Then, from the project root in a terminal:

```bash
# Option A: run everything and print all results to the console
Rscript show_results.R

# Option B: same analysis as one self-contained file (all scripts concatenated)
Rscript project3_full_code.R

# Option C: run the pipeline and write the summary tables to output/
Rscript run_analysis.R

# Option D: re-render the report (also runs the full analysis)
quarto render Project3_Customer_Segmentation.qmd
```

`console_output.txt` holds the output of Option A, so you can read the results without running anything. No local R? Upload the repo to [Posit Cloud](https://posit.cloud) (RStudio in the browser) and run the same commands there.

**Data.** The first run calls `completejourney::get_transactions()`, which downloads the full transaction table (~13 MB) from GitHub and caches it at `data/transactions_full.rds` (git-ignored). Later runs read the cache and work offline. The full table is used instead of `transactions_sample` because a random sample of line items makes the retention outcome unreliable (Section 3.2 of the report).

**Reproducibility.** All randomness (train/test split, k-means starts, bootstraps, CV folds) uses `SEED = 167`, set in `R/00_setup.R`. A full run takes about 30 seconds.

## Project structure

```
project3-customer-segmentation/
├── README.md                              <- this file
├── project3.Rproj                         <- RStudio project (sets the working directory)
├── Project3_Customer_Segmentation.qmd     <- Quarto report (sources the R/ scripts)
├── Project3_Customer_Segmentation.html    <- rendered, self-contained report
├── run_analysis.R                         <- runs R/00 to R/07 and writes output/*.csv
├── show_results.R                         <- runs R/00 to R/07 and prints every key result
├── project3_full_code.R                   <- all scripts in one runnable file
├── console_output.txt                     <- saved console output of show_results.R
├── R/
│   ├── 00_setup.R      <- packages, constants (dates, seed), helper functions (ARI, stability)
│   ├── 01_data.R       <- load tables, cache full transactions, split feature/holdout periods
│   ├── 02_features.R   <- product roll-ups, household features, outcome, demographics, campaigns
│   ├── 03_pca.R        <- PCA, sign orientation, component names
│   ├── 04_kmeans.R     <- k = 2..6 diagnostics, final k = 4, sensitivity checks
│   ├── 05_segments.R   <- cluster profiles, naming rules, High-Value Declining overlay
│   ├── 06_logistic.R   <- 7 candidate models, CV, test evaluation, cutoffs, calibration, VIF
│   └── 07_budget.R     <- segment evidence, $1M allocation, back-test
├── output/             <- CSV tables produced by run_analysis.R
│   ├── customer_features_segments.csv
│   ├── cluster_profile.csv, segment_profile.csv, k_diagnostics.csv
│   ├── model_comparison.csv
│   └── budget_allocation.csv
└── data/               <- local cache of the full transactions table (git-ignored)
```

Each script depends only on objects created by the scripts before it, so the numbered order is the execution order. The report does not duplicate code: it sources the scripts, then shows each script's code (folded) in the matching section.

## Git structure

Repository: <https://github.com/Dhruv-cs50/customer-segmentation-retention-project3>

The history has **one commit per analysis stage**, mirroring the numbered scripts, so it reads like the project:

| # | Commit | Files |
|---|---|---|
| 1 | Project skeleton | `README.md`, `.gitignore`, `project3.Rproj`, `data/.gitkeep`, `R/00_setup.R` |
| 2 | Data loading and customer-level features | `R/01_data.R`, `R/02_features.R` |
| 3 | PCA of customer behavior | `R/03_pca.R` |
| 4 | k-means clustering and choice of k | `R/04_kmeans.R` |
| 5 | Cluster profiles and business segments | `R/05_segments.R` |
| 6 | Logistic regression for return | `R/06_logistic.R` |
| 7 | $1M budget allocation and pipeline runner | `R/07_budget.R`, `run_analysis.R`, `output/` |
| 8 | Quarto report and rendered HTML | `Project3_Customer_Segmentation.qmd`, `.html` |
| 9 | Terminal runners and saved console output | `show_results.R`, `project3_full_code.R`, `console_output.txt` |

Conventions:

- **`main`** always runs and renders without errors.
- New work (for example, trying a different k or adding variables) goes on a short-lived `feature/<topic>` branch and is merged into `main` only after the report renders.
- **Ignored:** `data/` (raw data is downloaded, never committed), `.Rhistory`, `.RData`, `.Rproj.user/`, and Quarto build folders. The rendered HTML **is** committed so the report can be read without running anything.
