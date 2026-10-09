# Stress-Testing Nemenyi and Model Confidence Set Procedures for Value-at-Risk Forecast Evaluation

**Research code and thesis guide**  
**Author:** Henry Yik Hieng Tie  
**Degree:** Master of Actuarial Studies (2026)

## Overview

This repository contains the R research workflow and Quarto thesis source files for a controlled comparison of the **Friedman–Nemenyi** procedure and the **Model Confidence Set (MCS)** procedure in Value-at-Risk (VaR) forecast evaluation. The simulation uses a known **oracle GJR-GARCH(1,1)** data-generating process calibrated from S&P 500 returns. The oracle supplies a benchmark against which model-selection conclusions and oracle retention can be assessed.

The study evaluates **5% lower-tail VaR** forecasts using **pinball (quantile) loss**, **empirical violation rates**, and **loss-based mean ranks**. The main baseline and sensitivity analyses cover forecast horizons **h = 1,...,10**; the Monte Carlo experiment in the supplied script focuses on **h = 1**. Chapter 4 presents the one-period-ahead results, with additional horizons reported in the appendix.

## Research questions and design

The workflow investigates whether the two procedures identify statistically competitive VaR forecasting models, how their conclusions differ, and whether greater selectivity reliably retains the known oracle. Experiments include:

1. **Motivating example:** real S&P 500 returns and four non-oracle forecasting methods.
2. **Baseline simulation:** five competing methods evaluated on one simulated oracle path.
3. **Forecast-error perturbations:** additive positive and negative shifts to oracle VaR forecasts.
4. **Evaluation-sample-size sensitivity:** varying the number of complete out-of-sample loss observations.
5. **Rolling estimation-window sensitivity:** varying how much recent history is used to estimate the models while keeping the forecast evaluation period aligned.
6. **Volatility-scale stress test:** scaling the oracle variance intercept (`omega`) by specified multipliers.
7. **Monte Carlo oracle-retention experiment:** 100 independently simulated paths, with repeated forecasts and statistical comparisons.

### Forecasting models

| Code name | Model | Role |
|---|---|---|
| `Oracle_GJRGARCH` | Oracle GJR-GARCH(1,1) | Known simulation benchmark, using fixed oracle parameters |
| `gjrGARCH` | Estimated GJR-GARCH(1,1) | Re-estimated asymmetric GARCH competitor |
| `eGARCH` | EGARCH(1,1) | Alternative asymmetric volatility specification |
| `sGARCH` | Standard GARCH(1,1) | Symmetric volatility benchmark |
| `HS` | Historical simulation | Empirical-quantile benchmark |

The motivating example instead compares the four non-oracle methods on observed S&P 500 returns. The oracle is meaningful only within the controlled simulation.

## Key settings verified from the supplied R Markdown scripts

| Setting | Value or implementation |
|---|---|
| Empirical calibration data | S&P 500 adjusted-close log returns, requested from `2024-01-01` to `2026-01-01` |
| Oracle process | GJR-GARCH(1,1), Student-t innovations, parameters fitted to empirical returns |
| Main simulation | `n_sim = 1000`; burn-in `n_burn_in = 100`; seed `123` |
| VaR probability | `alpha = 0.05` |
| Main horizons | `1:10` |
| Baseline initial estimation window | `200` observations |
| **Baseline estimation scheme** | **Rolling**, with effective `W = 200` |
| Rolling-window sensitivity | `W = 200, 175, 150, 125, 100, 75, 50` |
| Forecast-error shifts | `-0.1, -0.05, -0.01, -0.005, -0.001, 0.001, 0.005, 0.01, 0.05, 0.1` |
| Evaluation-sample truncations | `T = 100, 200, 300, 400, 500, 600, 700`; the full baseline sample is handled separately |
| Omega multipliers | `0.1, 1, 10, 100, 1000, 10000` |
| Monte Carlo | `100` replications; seed sequence based on `1234`; `h = 1`; rolling `W = 200` |
| Monte Carlo MCS | `alpha = 0.05`, `B = 5000`, `statistic = "Tmax"` |

**Important:** The baseline in the *uploaded latest* `02_forecasts` script explicitly sets `window_type <- "rolling"`. This supersedes the expanding-window statement in the earlier README. The shared helper's default remains expanding if `window_type` is not supplied; therefore, scripts must explicitly pass `window_type = "rolling"` whenever the rolling baseline is intended.

**Optional stress test:** The omega forecast, loss, and test chunks in the uploaded scripts are marked `eval=FALSE`. Existing omega result files may be read by the thesis, but a fresh run of the normal workflow **does not recreate them** until these chunks are deliberately enabled and executed in sequence.

## Project structure

The paths below are the canonical project paths used by the code. Uploaded filenames with suffixes such as `(3)` are versions of those files and should not be used as canonical paths inside the repository.

```text
project-root/
├── R/
│   └── helpers.R
├── 00_motivating_example.Rmd
├── 01_simulate_data.Rmd
├── 02_forecasts.Rmd
├── 03_losses.Rmd
├── 04_tests.Rmd
├── 05_monte_carlo_oracle_inclusion.Rmd
├── data/                       # Generated .rds objects and intermediate data
├── data/monte_carlo_forecasts/ # Optional per-replication forecasts
├── results/                    # Generated CSV summaries
├── _quarto.yml                 # Quarto book configuration (required)
├── index.qmd                   # Thesis front matter (required)
├── 01-introduction.qmd
├── 02-literature_review.qmd
├── 03-motivating_example.qmd
├── 04-baseline_experimental_design_and_results.qmd
├── 05-perturbation_and_stress_test_analysis.qmd
├── 06-monte_carlo_analysis.qmd
├── 07-conclusion.qmd
├── appendix.qmd
├── thesisrefs.bib              # Bibliography (referenced by Quarto configuration)
└── README.md
```

`_quarto.yml`, `index.qmd`, and the bibliography are shown because they are referenced by the previously supplied book configuration; they were not part of the latest uploaded source-file batch. The Quarto format used in that configuration is `monashhonours-typst`, which also requires the relevant extension/template to be installed.

## Reproducing the analysis

Run scripts from the **project root** so relative paths such as `R/helpers.R`, `data/`, and `results/` resolve correctly. Run each R Markdown document in a clean or appropriately initialized R session, allowing each stage to finish before starting the next.

### Step 1 — Motivating example (independent)

`00_motivating_example.Rmd`

Downloads observed S&P 500 returns; produces rolling-window VaR forecasts for four competing methods; evaluates pinball loss; and compares MCS with Friedman–Nemenyi. It is separate from the oracle simulation pipeline and can be run independently once the helper functions and packages are available.

**Outputs:**

- `data/motivating_example_results.rds`
- `results/motivating_example_pinball_summary.csv`
- `results/motivating_example_mcs_nemenyi_comparison.csv`

### Step 2 — Simulate the oracle dataset

`01_simulate_data.Rmd`

Downloads S&P 500 returns, fits the GJR-GARCH specification, fixes the fitted coefficients as oracle parameters, simulates a return/conditional-volatility path, constructs competing volatility-model specifications, and saves the simulation setup.

**Output:** `data/simulated_data.rds`

### Step 3 — Generate forecasts

`02_forecasts.Rmd`

Loads the oracle simulation and generates **rolling-window baseline forecasts (`W=200`)** for the five methods over horizons `1:10`. It also produces rolling-window sensitivity forecasts and additive oracle-quantile perturbation forecasts. The omega simulation is present but disabled by default.

**Outputs:**

- `data/forecast_results.rds`
- `data/sigma_forecast_tables.rds`
- `data/quantile_forecast_tables.rds`
- `data/rolling_window_sensitivity_forecasts.rds`
- `data/quantile_error_sensitivity_forecasts.rds`
- `data/omega_sensitivity_forecasts.rds` **(optional; disabled chunk)**

### Step 4 — Compute losses and descriptive summaries

`03_losses.Rmd`

Computes VaR hit indicators, pinball losses, empirical violation rates, and summaries by model and horizon. It restricts the baseline comparison to **complete common forecast dates** across all models. It then prepares evaluation-sample-size, rolling-window, and quantile-error sensitivity loss samples. Rolling-window comparisons use a common sample across settings as well as models.

**Core outputs:**

- `data/loss_results.rds`
- `data/pinball_summary_wide.rds`
- `data/violation_summary_wide.rds`
- `data/evaluation_sample_size_losses.rds`
- `data/rolling_window_sensitivity_losses.rds`
- `data/quantile_error_sensitivity_losses.rds`
- `data/clean_quantile_error_pinball_summary.rds`
- `data/omega_sensitivity_losses.rds` **(optional; disabled chunk)**

**CSV summaries include:**

- `results/pinball_summary_wide.csv`
- `results/violation_summary_wide.csv`
- `results/evaluation_sample_size_pinball_summary_by_horizon.csv`
- `results/rolling_window_pinball_summary_by_horizon.csv`
- `results/rolling_window_loss_counts.csv`
- `results/quantile_error_pinball_summary_by_horizon.csv`
- `results/omega_pinball_summary.csv` **(optional)**

### Step 5 — Run statistical comparisons

`04_tests.Rmd`

Runs MCS and the Friedman omnibus test followed, when appropriate, by the Nemenyi post-hoc comparison. Produces baseline and sensitivity-analysis results, including rank summaries, retained sets, and oracle-retention indicators where constructed. The optional omega tests are disabled by default.

**Core outputs:**

- `data/test_results.rds`
- `data/evaluation_sample_size_tests.rds`
- `data/rolling_window_sensitivity_tests.rds`
- `data/quantile_error_sensitivity_tests.rds`
- `data/omega_sensitivity_tests.rds` **(optional; disabled chunk)**

**CSV summaries include:**

- `results/mcs_included_summary.csv`
- `results/nemenyi_not_different_summary.csv`
- `results/evaluation_sample_size_mcs_summary_by_horizon.csv`
- `results/evaluation_sample_size_nemenyi_summary_by_horizon.csv`
- `results/rolling_window_mcs_summary_by_horizon.csv`
- `results/rolling_window_nemenyi_summary_by_horizon.csv`
- `results/quantile_error_mcs_summary_by_horizon.csv`
- `results/quantile_error_nemenyi_summary_by_horizon.csv`
- `results/omega_mcs_summary.csv` and `results/omega_nemenyi_summary.csv` **(optional)**

Additional intermediate `.rds` files for perturbation summaries are created by the loss and test scripts and are read by the thesis appendix.

### Step 6 — Run the Monte Carlo experiment (separate branch)

`05_monte_carlo_oracle_inclusion.Rmd`

Requires the oracle setup from **Step 2**, but not the baseline forecast, loss, or test output objects from Steps 3–5. It generates **100 independently seeded oracle paths**, reruns the benchmark forecasts, calculates complete-common-sample losses, and performs MCS and Friedman–Nemenyi comparisons within each replication. It then summarises oracle/model inclusion frequencies and Nemenyi rank diagnostics.

The script sets `save_replication_forecasts <- TRUE`, so saving each replication's forecast objects can require substantial disk space.

**Outputs:**

- `data/monte_carlo_oracle_inclusion_results.rds`
- `data/monte_carlo_simulated_paths.csv`
- `data/monte_carlo_forecasts/`
- `results/monte_carlo_pinball_summary_by_replication.csv`
- `results/monte_carlo_pinball_summary_by_model_horizon.csv`
- `results/monte_carlo_pinball_summary_by_model.csv`
- `results/monte_carlo_nemenyi_rank_distribution_by_replication.csv`
- `results/monte_carlo_nemenyi_rank_distribution_by_model_horizon.csv`
- `results/monte_carlo_oracle_nemenyi_rank_distribution_by_horizon.csv`
- `results/monte_carlo_test_inclusion_by_replication.csv`
- `results/monte_carlo_inclusion_rates_by_model_horizon.csv`
- `results/monte_carlo_inclusion_rates_by_model.csv`
- `results/monte_carlo_oracle_inclusion_rates_by_horizon.csv`

## Statistical methodology and interpretation

- **Pinball loss:** lower is better for the targeted 5% conditional quantile. A violation occurs when the observed return falls at or below the VaR quantile forecast.
- **Mean ranks:** losses are ranked within each common evaluation observation; lower average rank indicates better relative performance.
- **Friedman–Nemenyi:** first tests the omnibus equality-of-ranks hypothesis. The post-hoc Nemenyi procedure is used **only if Friedman rejects**. The reported comparison set contains models not significantly different from the best-ranked model; it is **not** the same object as the MCS superior set.
- **MCS:** iteratively assesses and eliminates inferior models according to the specified MCS procedure and significance level, yielding a superior model set.
- **Oracle retention:** whether the known data-generating benchmark remains in the procedure's reported set. A smaller set is not automatically more reliable if it excludes the oracle.
- **Common sample:** comparisons within a given horizon must use the same valid loss observations across models; cross-setting comparisons additionally align observations when the sensitivity script requires it.
- **Evaluation-sample sensitivity:** uses the **last** `T` complete observations from the existing baseline loss sample, not fresh simulations for each `T`.
- **Volatility-scale experiment:** changes the oracle variance intercept while keeping the remaining oracle dynamics fixed as implemented in the stress-test code. The thesis calls this an SNR/volatility stress test; it should not be interpreted as an independently measured signal-to-noise ratio unless separately defined.

## Thesis source and where results appear

| Source file | Main content |
|---|---|
| `01-introduction.qmd` | Research motivation, aims, and thesis roadmap |
| `02-literature_review.qmd` | VaR forecasting, forecast evaluation, and model-comparison literature |
| `03-motivating_example.qmd` | Real-data motivating example |
| `04-baseline_experimental_design_and_results.qmd` | Oracle DGP, five competing models, rolling estimation, loss construction, baseline comparisons |
| `05-perturbation_and_stress_test_analysis.qmd` | Forecast-error perturbations; evaluation-sample, rolling-window, and omega/volatility stress tests |
| `06-monte_carlo_analysis.qmd` | Repeated-simulation oracle-inclusion and ranking analysis |
| `07-conclusion.qmd` | Findings, method comparison, contribution, limitations, and future research |
| `appendix.qmd` | Extended results for horizons `h=2,...,10` and supplementary tables |

The `.qmd` files are **reporting documents**: their code chunks read saved research objects from the analysis project (often under `research_refactor/data/`). They are not substitutes for running the `.Rmd` analysis scripts. Keep the `research_refactor/` relative path valid in the thesis project or update the paths deliberately.

### Rendering the thesis

After generating or restoring all required result objects, render the Quarto book from its thesis project root, for example:

```bash
quarto render
```

The previously supplied configuration specifies `project: type: book`, includes the chapter and appendix files, and uses the `monashhonours-typst` format. Rendering requires Quarto, the Typst/template dependencies, bibliography and all referenced data objects. This README does **not** claim the supplied chapters were successfully rendered or the simulations were rerun.

## Dependencies and reproducibility

The R code uses packages including `quantmod`, `rugarch`, `dplyr`, `tidyr`, `purrr`, `tibble`, `zoo`, `stringr`, `MCS`, `tsutils`, `gt`, and other packages referenced in individual scripts. The motivating example also requests `katex`. Install all packages actually requested by `load_research_packages()` and used by the thesis chunks before execution. The helper `R/helpers.R` contains reusable functions for simulation, forecasting, loss construction, complete-case filtering, sensitivity samples, MCS, and Friedman–Nemenyi.

For a reproducible handover:

1. Preserve the R scripts, `R/helpers.R`, Quarto sources, bibliography, and Quarto configuration together with package/version information (for example, `sessionInfo()` or a lockfile).
2. Run the motivating example separately, then the baseline pipeline **01 → 02 → 03 → 04**. Run Monte Carlo **05** after **01** when required.
3. If the omega analysis must be regenerated, enable and run the omega sections in **02 → 03 → 04**, checking their data dependencies and simulation settings first.
4. Verify that the baseline result object records a **rolling** estimation window and that Chapter 4 agrees with the `W=200` rolling-window sensitivity case when the same observations and settings are used.
5. Check common-sample counts, missing forecasts, retained-model labels, and oracle-inclusion indicators before interpreting any comparison.
6. Check that all `.qmd` file paths resolve and that the appendix contains the additional horizons referenced in the thesis body.
7. Render the thesis only after all expected `.rds` files are present and consistent with the final research code.

## Notes on scope

The results describe a controlled simulation calibrated to one empirical period and one oracle specification. The baseline and stress-test results are not Monte Carlo inclusion probabilities; repeated-sample inclusion rates come from the separate Monte Carlo experiment. Neither a small Nemenyi comparison set nor a large MCS set should be interpreted in isolation as proof of forecast superiority or method reliability.

**Source of this README:** revised against the uploaded R Markdown analysis scripts, `R/helpers.R`, thesis chapters, and appendix. It documents code and reported analyses; it is not an independent validation of saved `.rds` contents or successful execution.
