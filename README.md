# Research R Markdown Refactor

This folder is a cleaned version of the current `Research P V7.Rmd` workflow.

Run the files in this order:

1. `01_simulate_data.Rmd`
2. `02_forecasts.Rmd`
3. `03_losses.Rmd`
4. `04_tests.Rmd`

The shared functions live in `R/helpers.R`. This keeps the Rmd files readable and avoids repeating the same expanding-window GARCH code for every model.

## What Moved Where

`01_simulate_data.Rmd`

- Uses the S&P 500 section and GJR-GARCH fit from the original file to estimate data-generating parameters.
- Simulates the return path and saves `data/simulated_data.rds`.
- Replaces the original simulation block around lines 1790-1910.

`02_forecasts.Rmd`

- Runs expanding-window sigma and quantile forecasts for Oracle GJR-GARCH, sGARCH, eGARCH, gjrGARCH and historical simulation.
- Adds rolling-window sensitivity scenarios that keep the evaluation period anchored at `initial_window = 200` while varying the rolling training window across 200, 150, 100 and 50 observations.
- Adds separate quantile-error sensitivity scenarios where `Oracle_GJRGARCH_Perturbed` is shifted away from the oracle by values such as `-0.1`, `-0.05`, `0.05`, and `0.1`.
- Warns and removes `Quantile_Error = 0` if it appears, because that scenario duplicates `Oracle_GJRGARCH` and makes the sensitivity test invalid.
- Stores code-safe scenario keys such as `qerr_minus_0_10`, plus readable labels such as `QE = -0.10` for CSV summaries.
- Saves `data/forecast_results.rds`.
- Splits the forecasting part out of the old `compute_sim_pinball()` function.

`03_losses.Rmd`

- Computes hit matrices, loss matrices, mean pinball loss and violation rates.
- Adds evaluation-sample-size sensitivity by keeping `initial_window = 200` fixed and truncating the existing out-of-sample loss table to 200, 400 and 600 aligned observations per horizon.
- Computes pinball loss summaries for each rolling-window size while keeping the same evaluation period.
- Creates a common complete-case rolling-window sample that keeps only forecast times where every rolling-window size and every model has a valid loss.
- Computes the same loss summaries for each perturbed-oracle quantile-error scenario.
- Saves `data/loss_results.rds` and CSV summaries in `results/`.
- Splits the loss calculation out of the old `compute_sim_pinball()` function.

`04_tests.Rmd`

- Runs the MCS procedure and Nemenyi test across all horizons.
- Runs MCS and Nemenyi again for the truncated 200, 400 and 600 observation evaluation samples.
- Runs MCS and Nemenyi again for each rolling-window size.
- Runs MCS and Nemenyi again using the common complete-case rolling-window sample for the clean rolling-window-size comparison.
- Runs MCS and Nemenyi again for each perturbed-oracle quantile-error scenario.
- Saves `data/test_results.rds` and CSV summaries in `results/`.
- Replaces the repeated horizon-specific MCS and Nemenyi chunks with reusable functions.

## Suggested Cleanup Of The Original File

Keep the current full file as an archive while you check the refactor. After the new files reproduce the results you need, move exploratory plots and explanation into your thesis/report document, and keep the four Rmd files as the reproducible pipeline.

The most important cleanup is not just splitting by line number. The important change is separating the objects by purpose:

- simulated data
- forecasts
- losses
- statistical tests

Each file reads the `.rds` object from the previous file and writes one object for the next file.
