# Missing Data Imputation Benchmark

An R workflow for comparing missing-data imputation algorithms through
simulation and measuring how complete-case deletion versus each algorithm
changes substantive research conclusions.

This is a reproducible analysis repository, not an R package.

The workflow compares:

- **MICE** using predictive mean matching
- **MissForest** using random forests
- **MICEForest** using random-forest chained equations

The benchmark uses fully synthetic data with the same variable names, classes,
and category levels as the study data. It never introduces artificial
missingness into real records.

## Research Workflow

1. Generate complete synthetic mixed-type data.
2. Introduce MCAR, MAR, and MNAR missingness at 5%, 10%, 20%, and the observed
   real-data missingness rate.
3. Impute each synthetic dataset with MICE, MissForest, and MICEForest.
4. Evaluate continuous-variable RMSE, MAE, and bias plus categorical error.
5. Fit the `OutcomeLevel` ordinal model to the complete and imputed synthetic
   datasets, then evaluate coefficient RMSE, MAE, bias, direction agreement,
   and reference coverage.
6. Select the best balanced algorithm at the real-data missingness rate using
   equal weight for cell recovery and model recovery.
7. Restrict real-data inference to observed `OutcomeLevel` and exclude the
   single observed Education level 3 record.
8. Apply every algorithm only to naturally missing predictor cells.
9. Reserve a stratified holdout of fully observed eligible rows for outcome
   prediction validation.
10. Compare complete-case, MICE, MissForest, and MICEForest ordinal logistic
   regression analyses of `OutcomeLevel`.
11. Produce publication-ready tables, figures, and HTML/PDF manuscripts.

## Repository Structure

```text
.
├── R/                      # Pipeline modules
│   ├── run_pipeline.R      # Main analysis entry point
│   ├── render_manuscript.R # Sequential HTML/PDF rendering
│   └── validate_repo.R     # Lightweight repository validation
├── data/README.md          # Data placement and privacy guidance
├── docs/                   # Study documentation
├── manuscript_report.Rmd   # Dynamic manuscript
└── renv.lock               # Reproducible R dependencies
```

Generated results are written under `outputs/` and included in this repository.

## Data Privacy

The de-identified `data/Agona.xlsx` workbook is included for reproducibility.
Do not add identifiable, confidential, or restricted data to the repository.

The supplied data use numeric codes for categorical variables. Confirm their
clinical labels and reference categories against the study codebook before
publication.

## Requirements

- R 4.2 or later
- A LaTeX installation for PDF manuscript rendering
- The real study workbook, supplied separately

Restore the project environment:

```r
install.packages("renv")
renv::restore()
```

## Quick Start

Run a small pipeline check:

```bash
B=1 SIM_N=100 Rscript R/run_pipeline.R
```

Run the default analysis:

```bash
Rscript R/run_pipeline.R
```

Render both manuscript formats sequentially:

```bash
Rscript R/render_manuscript.R
```

Validate repository structure and R syntax:

```bash
Rscript R/validate_repo.R
```

## Configuration

The pipeline accepts environment variables:

| Variable | Default | Purpose |
|---|---:|---|
| `DATA_FILE` | `data/Agona.xlsx` | Real-data workbook |
| `B` | `100` | Monte Carlo replications |
| `SIM_N` | `500` | Synthetic observations per replication |
| `WORKERS` | `1` | Parallel workers on macOS/Linux |
| `INCLUDE_REAL_RATE` | `TRUE` | Include observed missingness in simulation grid |
| `OUTPUT_DIR` | `outputs` | Generated-output directory |

Example:

```bash
DATA_FILE="/secure/path/Agona.xlsx" B=10 WORKERS=6 Rscript R/run_pipeline.R
```

## Outputs

```text
outputs/
├── data/       # One completed real dataset per algorithm plus selected method
├── figures/    # High-resolution PNG and vector PDF figures
├── tables/     # Simulation and research-analysis CSV tables
├── manuscript_report.html
└── manuscript_report.pdf
```

The real-data analysis compares sample retention, outcome distributions,
ordinal-regression estimates, effect directions, statistical significance, and
holdout outcome-prediction performance.

## Method Selection

Methods are evaluated only where synthetic values were intentionally hidden and
the truth is known. The model fitted to each complete synthetic dataset is also
used as the finite-sample reference for evaluating the corresponding imputed
model.

At the observed real-data missingness rate, methods are ranked within each
missingness mechanism using two equally weighted domains:

- **Cell recovery:** RMSE, MAE, absolute bias, and categorical error.
- **Model recovery:** coefficient RMSE, coefficient MAE, absolute coefficient
  bias, and coefficient-direction error.

The algorithm with the lowest combined mean rank is identified as the best
balanced method, but every algorithm is applied to the real data.

This design aligns selection with the real dataset's incompleteness, connects
algorithm evaluation to the research question, and avoids an unsupported
assumption that the true missingness mechanism is known.

## Why Synthetic Truth Is Used

The real dataset already contains natural missingness, so the missing values and
the complete-data regression estimates are unknown. Artificially deleting more
real-data values would evaluate recovery only among cells that happened to be
observed and would still not create a fully observed reference dataset.

The simulation therefore provides the controlled comparison:

- complete synthetic values are known;
- missingness rate and mechanism are controlled;
- imputed values can be compared with the truth;
- imputed regression estimates can be compared with the complete synthetic-data
  estimates.

The real-data application then answers a different question: whether the
substantive conclusion is sensitive to the imputation algorithm.

## Reproducibility Notes

- The simulation is independent of real records.
- Observed real-data values are never overwritten.
- Every algorithm is evaluated under the same simulated missingness positions.
- Every algorithm is applied to the same eligible real-data analytic cohort.
- `OutcomeLevel` is not imputed for real-data inference.
- The observed Education level 3 record is excluded from real-data modeling.
- A stratified holdout of fully observed eligible rows is reserved before
  imputation and model fitting for exploratory prediction validation.
- The comparison uses one completed dataset per algorithm for a common
  algorithm-level comparison; it does not provide pooled multiple-imputation
  uncertainty.
- HTML and PDF manuscripts must be rendered sequentially because knitr formats
  share intermediate filenames.
- A full `B=100` run can be computationally expensive.

## Contributing

See [CONTRIBUTING.md](CONTRIBUTING.md). This project is available under the
[MIT License](LICENSE).
