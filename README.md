# VaR Forecasting Research Workflow

This README is a project guide. It explains what each file does, the order to run the workflow, and the main outputs saved in the `data/` and `results/` folders.

The project builds a controlled Value-at-Risk (VaR) forecasting experiment for comparing GARCH-type models and historical simulation. Forecast performance is evaluated using pinball loss and empirical violation rates, then compared using the Model Confidence Set (MCS) procedure and the Nemenyi post-hoc test.

## Run Order

Run the main workflow in this order:

1. `01_simulate_data.Rmd`
2. `02_forecasts.Rmd`
3. `03_losses.Rmd`
4. `04_tests.Rmd`

The Monte Carlo experiment is separate:

5. `05_monte_carlo_oracle_inclusion.Rmd`

The Monte Carlo file only needs the simulated-data setup from `01_simulate_data.Rmd`, because it generates its own simulated paths, forecasts, losses, and test results inside the Monte Carlo loop.

## File Summary

### `R/helpers.R`

Contains the shared functions used across the project. This keeps the R Markdown files cleaner and avoids repeating the same forecasting, loss, and testing code.

Main responsibilities:

- load required R packages;
- create `rugarch` GARCH specifications;
- download and transform S&P 500 returns;
- fit GARCH models;
- simulate GJR-GARCH paths;
- compute standardized quantiles for VaR forecasts;
- run GARCH and historical simulation forecasts;
- compute hit indicators, pinball loss, and violation rates;
- keep complete common loss samples across models;
- truncate evaluation samples;
- run MCS and Nemenyi tests;
- create labels for sensitivity-analysis settings.

### `01_simulate_data.Rmd`

Creates the simulated dataset used by the main forecasting experiment.

What it does:

- loads required packages and creates project folders;
- downloads S&P 500 data;
- fits a GJR-GARCH model to the S&P 500 returns;
- stores the fitted GJR-GARCH parameters as the oracle parameters;
- creates an oracle GJR-GARCH simulation specification;
- simulates a return path and volatility path;
- fits candidate GARCH models to the simulated returns;
- creates a parameter comparison table;
- saves all important simulation objects.

Main output:

- `data/simulated_data.rds`

### `02_forecasts.Rmd`

Generates VaR quantile forecasts and volatility forecasts.

What it does:

- loads `data/simulated_data.rds`;
- defines the VaR level, initial estimation window, and forecast horizons;
- sets up five benchmark models:
  - `Oracle_GJRGARCH`;
  - `sGARCH`;
  - `eGARCH`;
  - `gjrGARCH`;
  - `HS`;
- runs the main expanding-window forecast experiment;
- checks how many valid forecasts each model produced;
- saves the main forecast objects;
- runs rolling-window-size sensitivity forecasts;
- runs quantile-error sensitivity forecasts;
- contains optional omega sensitivity forecast code.

Main outputs:

- `data/forecast_results.rds`
- `data/sigma_forecast_tables.rds`
- `data/quantile_forecast_tables.rds`
- `data/rolling_window_sensitivity_forecasts.rds`
- `data/quantile_error_sensitivity_forecasts.rds`
- `data/omega_sensitivity_forecasts.rds` if the optional omega chunk is enabled

Note: the omega sensitivity chunk is currently marked `eval=FALSE`, so it does not run automatically unless that setting is changed.

### `03_losses.Rmd`

Computes forecast evaluation losses.

What it does:

- loads the simulated returns and forecast results;
- computes hit indicators for VaR violations;
- computes pinball loss for every model, horizon, and time point;
- applies the complete common sample filter so models are compared on the same valid forecast times;
- computes mean pinball loss and empirical violation rates;
- saves the main loss results;
- creates evaluation-sample-size sensitivity losses;
- creates rolling-window-size sensitivity losses using common complete samples across rolling-window settings and models;
- creates quantile-error sensitivity losses;
- contains optional omega sensitivity loss code.

Main outputs:

- `data/loss_results.rds`
- `data/evaluation_sample_size_losses.rds`
- `data/rolling_window_sensitivity_losses.rds`
- `data/quantile_error_sensitivity_losses.rds`
- `data/omega_sensitivity_losses.rds` if the optional omega chunk is enabled
- `results/pinball_summary_wide.csv`
- `results/violation_summary_wide.csv`
- `results/evaluation_sample_size_pinball_summary_by_horizon.csv`
- `results/rolling_window_pinball_summary_by_horizon.csv`
- `results/rolling_window_loss_counts.csv`
- `results/quantile_error_pinball_summary_by_horizon.csv`
- `results/omega_pinball_summary.csv` if the optional omega chunk is enabled

### `04_tests.Rmd`

Runs the statistical model-comparison tests.

What it does:

- loads the main loss results;
- runs MCS across the selected horizons;
- runs the Nemenyi test across the selected horizons;
- creates an optional Nemenyi model-comparison-with-best plot for `H1`;
- saves the main MCS and Nemenyi test outputs;
- runs MCS and Nemenyi for evaluation-sample-size sensitivity;
- runs MCS and Nemenyi for rolling-window-size sensitivity;
- runs MCS and Nemenyi for quantile-error sensitivity;
- contains optional omega sensitivity test code.

Main outputs:

- `data/test_results.rds`
- `data/evaluation_sample_size_tests.rds`
- `data/rolling_window_sensitivity_tests.rds`
- `data/quantile_error_sensitivity_tests.rds`
- `data/omega_sensitivity_tests.rds` if the optional omega chunk is enabled
- `results/mcs_included_summary.csv`
- `results/nemenyi_not_different_summary.csv`
- `results/evaluation_sample_size_mcs_summary_by_horizon.csv`
- `results/evaluation_sample_size_nemenyi_summary_by_horizon.csv`
- `results/rolling_window_mcs_summary_by_horizon.csv`
- `results/rolling_window_nemenyi_summary_by_horizon.csv`
- `results/quantile_error_mcs_summary_by_horizon.csv`
- `results/quantile_error_nemenyi_summary_by_horizon.csv`
- `results/omega_mcs_summary.csv` if the optional omega chunk is enabled
- `results/omega_nemenyi_summary.csv` if the optional omega chunk is enabled

### `05_monte_carlo_oracle_inclusion.Rmd`

Runs the Monte Carlo oracle-inclusion experiment.

What it does:

- loads the oracle setup from `data/simulated_data.rds`;
- simulates many independent return paths from the oracle GJR-GARCH model;
- forecasts each simulated path using the benchmark models;
- computes pinball losses using complete common samples across models;
- runs MCS and Nemenyi tests for each replication;
- records whether each method includes the oracle model;
- records Nemenyi rank diagnostics, including rank distributions and rank-1 percentages;
- summarizes Monte Carlo inclusion rates by model and horizon.

Current key settings:

- `n_monte_carlo = 100`;
- `horizons = 1`;
- `initial_window = 200`;
- `window_type = "rolling"`;
- MCS uses `alpha = 0.05`, `B = 5000`, and `statistic = "Tmax"`.

Main outputs:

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

## Folder Summary

### `data/`

Stores binary `.rds` objects and some intermediate CSV files. These files are mainly used to pass objects from one R Markdown file to the next.

### `results/`

Stores final CSV tables that are easier to inspect, report, or include in the thesis.

### `data/monte_carlo_forecasts/`

Stores the forecast objects from each Monte Carlo replication when `save_replication_forecasts = TRUE`.

## Important Design Notes

- The main forecast experiment in `02_forecasts.Rmd` uses expanding-window forecasting by default.
- The Monte Carlo experiment in `05_monte_carlo_oracle_inclusion.Rmd` currently uses rolling-window forecasting with a rolling window equal to `initial_window = 200`.
- Pinball loss summaries and statistical tests use complete common loss samples, so models are compared on the same valid forecast times within each horizon.
- Quantile-error sensitivity excludes zero quantile error because a zero perturbation duplicates the oracle model.
- Omega sensitivity code is included but currently optional because those chunks are marked `eval=FALSE`.

## Research Structure

The workflow supports the following research aims:

1. Establish a controlled VaR forecasting framework for comparing competing GARCH-type and historical simulation models.
2. Evaluate VaR forecasts using pinball loss and empirical violation rates.
3. Apply the Nemenyi post-hoc procedure and the Model Confidence Set procedure to a multiple-model quantile forecast comparison problem.
4. Stress-test the procedures by varying evaluation sample size, quantile forecast error, estimation-window length, and the volatility environment.
5. Assess how consistently the procedures identify superior models, especially the oracle model.
6. Compare when the Nemenyi and MCS conclusions agree or differ.
