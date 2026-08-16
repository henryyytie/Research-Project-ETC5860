# Shared functions for the research workflow.

# Check if required packages are installed. If not, provide warning message and if yes, load the packages. 
## Input: List of packages
load_research_packages <- function(packages) {
  missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages) > 0) {
    stop(
      "Please install these packages before knitting: ",
      paste(missing_packages, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(lapply(packages, library, character.only = TRUE))
}

# Sets up a consistent standard model configuration.(Including oracle model where fixed parameter is applied)
## Input: model type (e.g. sGarch, eGarch, GJRGarch)
make_garch_spec <- function(model, fixed.pars = NULL) {
  rugarch::ugarchspec(
    variance.model = list(model = model, garchOrder = c(1, 1)),
    mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
    distribution.model = "std",
    fixed.pars = fixed.pars
  )
}

# Downloads S&P 500 stock market index and calculate its log returns.
## Input: nil
get_sp500_returns <- function(from = "2024-01-01", to = "2026-01-01") {
  gspc <- quantmod::getSymbols(
    "^GSPC",
    src = "yahoo",
    from = from,
    to = to,
    auto.assign = FALSE
  )

  prices <- quantmod::Ad(gspc)
  stats::na.omit(diff(log(prices)))
}

# Estimate the model parameter
## Input: Model specification and returns data
fit_garch_model <- function(spec, returns) {
  rugarch::ugarchfit(
    spec = spec,
    data = returns,
    solver = "hybrid"
  )
}

# Extract coefficient estimates from a fitted rugarch model.
## Input: Model fitting 
garch_coefficients <- function(fit) {
  fit@fit$coef
}

# Simulating data and extract the return and volatility(sigma)
## Input: model specification 
simulate_gjrgarch_path <- function(sim_spec, n.sim = 1000, n.start = 100, seed = 123) {
  set.seed(seed)

  sim_path <- rugarch::ugarchpath(
    sim_spec,
    n.sim = n.sim,
    n.start = n.start,
    m.sim = 1
  )

  list(
    path = sim_path,
    returns = as.numeric(fitted(sim_path)),
    sigma = as.numeric(sigma(sim_path))
  )
}

# Compute quantile(VaR) for different statistical probability distribution
## Input: distribution (Normal / Student t), alpha value, additional estimated parameter
standardized_quantile <- function(distribution, alpha, pars, sigma_qdist = 1) {
  q_args <- list(
    distribution = distribution,
    p = alpha,
    mu = 0,
    sigma = sigma_qdist
  )
  # Conditioning adding extra shape and skew parameters
  if ("shape" %in% names(pars)) {
    q_args$shape <- unname(pars["shape"])
  }

  if ("skew" %in% names(pars)) {
    q_args$skew <- unname(pars["skew"])
  }

  do.call(rugarch::qdist, q_args)
}

# Run the volatility forecast across horizon
## Input: Name for model output, vector of actual returns data, either garch/historical 
run_forecast_model <- function(model_name,
                               actual_returns,
                               method = c("garch", "historical"),
                               spec = NULL,
                               quantile_error = 0,
                               alpha = 0.05,
                               horizons = 1:20,
                               initial_window = 200,
                               sigma_qdist = 1,
                               window_type = c("expanding", "rolling"),
                               rolling_window = NULL) {
  # Check and match the input against allowed option, if unspecified, it defaults to the first option ("garch" / "expanding")
  method <- match.arg(method)
  window_type <- match.arg(window_type)
  # Total number of data points in actual returns
  n <- length(actual_returns)
  # Total number of different forecast horizons
  n_h <- length(horizons)

  # Stops the function with an error message if the starting window size is larger than or equal to the entire data set
  if (initial_window >= n) {
    stop("initial_window must be smaller than the number of observations.", call. = FALSE)
  }

  if (window_type == "rolling") {
    # Set rolling window to inital window if no value is provided
    if (is.null(rolling_window)) {
      rolling_window <- initial_window
    }

    # Ensure rolling window is valid positive integer
    if (length(rolling_window) != 1 || is.na(rolling_window) || rolling_window <= 0) {
      stop("rolling_window must be a single positive number.", call. = FALSE)
    }

    rolling_window <- as.integer(rolling_window)

    # A warning message when rolling window is greater than initial window to ensure the same evaluation period
    if (rolling_window > initial_window) {
      stop(
        "rolling_window must be less than or equal to initial_window so the ",
        "evaluation period stays fixed across rolling-window settings.",
        call. = FALSE
      )
    }
  }

  # If use garch, make sure the model specification is provided
  if (method == "garch" && is.null(spec)) {
    stop("A rugarch specification must be supplied when method = 'garch'.", call. = FALSE)
  }

  # Standardise quantile error to match with the length of horizon.
  if (length(quantile_error) == 1) {
    quantile_error_vec <- rep(quantile_error, n_h)
  } else if (length(quantile_error) == n_h) {
    quantile_error_vec <- as.numeric(quantile_error)
  } else {
    stop("quantile_error must have length 1 or the same length as horizons.", call. = FALSE)
  }
  
  # Matrix Allocation & Parameter Checking
  quantile_mat <- matrix(NA_real_, nrow = n, ncol = n_h)
  sigma_mat <- if (method == "garch") matrix(NA_real_, nrow = n, ncol = n_h) else NULL

  fixed_pars <- if (method == "garch") unlist(spec@model$fixed.pars) else NULL
  # Checks whether model parameters are fixed or need to be re-estimated at every step.
  uses_fixed_pars <- method == "garch" && length(fixed_pars) > 0
  
  # The Forecasting Loop
  for (i in seq.int(initial_window, n - 1)) {
    # Determines the maximum valid forecast horizon for current step i so forecasts do not exceed the length of the data set n
    max_h_now <- min(max(horizons), n - i)
    horizons_now <- horizons[horizons <= max_h_now]

    # Expanding window use all available historical data from 1 to i
    # Rolling window uses a fixed-length window
    if (window_type == "expanding") {
      train_data <- actual_returns[seq_len(i)]
    } else {
      train_start <- i - rolling_window + 1
      train_data <- actual_returns[train_start:i]
    }
    

    # Branch A: Historical Simulation Method (Quantile Forecast)
    if (method == "historical") {
      q_forecast <- as.numeric(stats::quantile(
        train_data,
        probs = alpha,
        na.rm = TRUE,
        type = 7
      ))

      # Store the forecast target into the matrix
      for (h in horizons_now) {
        h_col <- match(h, horizons)
        quantile_mat[i + h, h_col] <- q_forecast + quantile_error_vec[h_col]
      }

      # Skips the remaining GARCH logic for this loop step
      next
    }

    # GARCH Forecasting Method - Fit and Forecast 
    if (uses_fixed_pars) {
      # If fixed parameter is used, bypass fitting procedure and directly proceed to forecast
      fc <- tryCatch(
        suppressWarnings(
          rugarch::ugarchforecast(spec, data = train_data, n.ahead = max_h_now)
        ),
        error = function(e) NULL
      )

      pars <- fixed_pars
      distribution <- spec@model$modeldesc$distribution
    } else {
      # If there is no predefined parameter, fit the model 
      fit_now <- tryCatch(
        suppressWarnings(fit_garch_model(spec, train_data)),
        error = function(e) NULL
      )

      if (is.null(fit_now)) {
        next
      }

      # Obtain the forecast using the fitted model
      fc <- tryCatch(
        suppressWarnings(rugarch::ugarchforecast(fit_now, n.ahead = max_h_now)),
        error = function(e) NULL
      )

      pars <- garch_coefficients(fit_now)
      distribution <- fit_now@model$modeldesc$distribution
    }

    # Skips processing for this iteration and continues to the next time step if the calculation failed and return null
    if (is.null(fc)) {
      next
    }

    # Calculating Value-at-Risk (Quantiles)
    mu_hat <- as.numeric(fitted(fc))
    sigma_hat <- as.numeric(sigma(fc))
    q_alpha <- standardized_quantile(distribution, alpha, pars, sigma_qdist)

    # Loop and store the value into the matrix
    for (h in horizons_now) {
      h_col <- match(h, horizons)
      sigma_mat[i + h, h_col] <- sigma_hat[h]
      quantile_mat[i + h, h_col] <- mu_hat[h] + sigma_hat[h] * q_alpha + quantile_error_vec[h_col]
    }
  }

  # Assign column label to the output matrix
  colnames(quantile_mat) <- paste0("Quantile_H", horizons)

  if (!is.null(sigma_mat)) {
    colnames(sigma_mat) <- paste0("Sigma_H", horizons)
  }

  # Formatting Output into data frame
  list(
    model_name = model_name,
    method = method,
    window_type = window_type,
    rolling_window = if (window_type == "rolling") rolling_window else NA_integer_,
    sigma_mat = sigma_mat,
    quantile_mat = quantile_mat,
    sigma_df = if (!is.null(sigma_mat)) data.frame(Time = seq_len(n), sigma_mat) else NULL,
    quantile_df = data.frame(Time = seq_len(n), quantile_mat),
    quantile_error = quantile_error_vec
  )
}

# To run backtests across multiple forecasting models at once
## Input: model specification, vector of actual return data
run_forecast_benchmark <- function(model_settings,
                                   actual_returns,
                                   alpha = 0.05,
                                   horizons = 1:20,
                                   initial_window = 200,
                                   sigma_qdist = 1,
                                   window_type = c("expanding", "rolling"),
                                   rolling_window = NULL) {
  window_type <- match.arg(window_type)

  # Loop over every single model in model_settings
  # Results are collected into a single output list stored in model_evals
  model_evals <- lapply(names(model_settings), function(model_name) {
    # Extract model specification
    model_setup <- model_settings[[model_name]]

    # Run the forecast model engine
    run_forecast_model(
      model_name = model_name,
      actual_returns = actual_returns,
      method = model_setup$method,
      spec = model_setup$spec,
      quantile_error = model_setup$quantile_error,
      alpha = alpha,
      horizons = horizons,
      initial_window = initial_window,
      sigma_qdist = sigma_qdist,
      window_type = window_type,
      rolling_window = rolling_window
    )
  })

  # Label output elements
  names(model_evals) <- names(model_settings)
  model_evals
}

# Compute the quantile loss and violation rate 
## Input: evaluation output, actual returns data
compute_loss_for_model <- function(model_eval,
                                   actual_returns,
                                   alpha = 0.05,
                                   horizons = 1:20) {
  n <- length(actual_returns)
  n_h <- length(horizons)

  # Actual return matrix 
  actual_mat <- matrix(actual_returns, nrow = n, ncol = n_h)
  colnames(actual_mat) <- paste0("Actual_H", horizons)

  # Identifying Risk Breaches (Violations)
  quantile_mat <- model_eval$quantile_mat
  hit_mat <- actual_mat <= quantile_mat
  # Calculating Pinball Loss (Quantile Loss)
  loss_mat <- (alpha - hit_mat) * (actual_mat - quantile_mat)
  colnames(loss_mat) <- paste0("H", horizons)

  # Convert loss matrix into data frame and attach time index 
  loss_df <- data.frame(Time = seq_len(n), loss_mat)

  # Tidy Data Conversion (loss_long)
  loss_long <- loss_df |>
    # Collapses all horizon columns (except Time) into two key columns: Horizon and Pinball_Loss
    tidyr::pivot_longer(
      cols = -Time,
      names_to = "Horizon",
      values_to = "Pinball_Loss"
    ) |>
    # Appends the model name and maps the matching actual return to each time row
    dplyr::mutate(
      Model = model_eval$model_name,
      Actual_Return = actual_returns[Time]
    ) |>
    # Reorders columns cleanly for summary analysis
    dplyr::select(Model, Time, Horizon, Actual_Return, Pinball_Loss)

  # Generate summary table computing the average pinball loss across time for each forecast horizon
  pinball_summary <- tibble::tibble(
    Model = model_eval$model_name,
    Horizon = paste0("H", horizons),
    Mean_Pinball_Loss = colMeans(loss_mat, na.rm = TRUE)
  )

  # Generate summary table computing the empirical violation rate
  violation_summary <- tibble::tibble(
    Model = model_eval$model_name,
    Horizon = paste0("H", horizons),
    Violation_Rate = colMeans(hit_mat, na.rm = TRUE)
  )

  # Formatting output into data frame
  list(
    model_name = model_eval$model_name,
    actual_mat = actual_mat,
    hit_mat = hit_mat,
    loss_mat = loss_mat,
    loss_df = loss_df,
    loss_long = loss_long,
    pinball_summary = pinball_summary,
    violation_summary = violation_summary
  )
}

# To compute the pinball loss and violation rate across multiple forecasting models at once
## Input: model evaluation, actual return data
compute_all_losses <- function(model_evals,
                               actual_returns,
                               alpha = 0.05,
                               horizons = 1:20) {
  # Loop over every evaluated model and run the compute loss for each of the model
  loss_evals <- lapply(model_evals, compute_loss_for_model, actual_returns, alpha, horizons)

  # Extract the loss long data from each of the model, combine them into a single data frame, drop NA values
  loss_all_models <- dplyr::bind_rows(lapply(loss_evals, `[[`, "loss_long"))
  loss_all_models_valid <- dplyr::filter(loss_all_models, !is.na(Pinball_Loss))

  # Aggregating & Reshaping Pinball Loss Scores
  # Extract the pinball summary from each model, combine them into a single data frame 
  pinball_summary <- dplyr::bind_rows(lapply(loss_evals, `[[`, "pinball_summary"))
  # Reshape the summary table into wide format so each columns(model) has its average pinball loss value
  pinball_summary_wide <- pinball_summary |>
    tidyr::pivot_wider(names_from = Model, values_from = Mean_Pinball_Loss)

  # Aggregating & Reshaping Violation Rates
  # Extract the violation summary from each model, combine them into a single data frame
  violation_summary <- dplyr::bind_rows(lapply(loss_evals, `[[`, "violation_summary"))
  # Reshape the summary table into wide format so each column (model) has its own violation rate
  violation_summary_wide <- violation_summary |>
    tidyr::pivot_wider(names_from = Model, values_from = Violation_Rate)

  # Consolidated Output
  list(
    loss_evals = loss_evals,
    loss_all_models = loss_all_models,
    loss_all_models_valid = loss_all_models_valid,
    pinball_summary = pinball_summary,
    pinball_summary_wide = pinball_summary_wide,
    violation_summary = violation_summary,
    violation_summary_wide = violation_summary_wide
  )
}

# Keep only a fixed number of aligned out-of-sample loss observations per horizon.
## Input: long-format loss table, target evaluation sample size, horizon vector
truncate_loss_long_by_evaluation_size <- function(loss_long,
                                                  evaluation_size,
                                                  horizons = NULL,
                                                  from = c("start", "end")) {
  from <- match.arg(from)

  horizon_names <- if (is.null(horizons)) {
    unique(loss_long$Horizon)
  } else if (is.character(horizons)) {
    horizons
  } else {
    paste0("H", horizons)
  }

  truncated_loss <- lapply(horizon_names, function(horizon_name) {
    horizon_loss <- loss_long |>
      dplyr::filter(Horizon == horizon_name)

    loss_comparison <- horizon_loss |>
      dplyr::select(Time, Model, Pinball_Loss) |>
      tidyr::pivot_wider(names_from = Model, values_from = Pinball_Loss) |>
      dplyr::arrange(Time)

    complete_times <- loss_comparison$Time[stats::complete.cases(loss_comparison)]

    if (length(complete_times) < evaluation_size) {
      stop(
        horizon_name,
        " only has ",
        length(complete_times),
        " complete loss observations, so it cannot be truncated to ",
        evaluation_size,
        ".",
        call. = FALSE
      )
    }

    selected_times <- if (from == "start") {
      utils::head(complete_times, evaluation_size)
    } else {
      utils::tail(complete_times, evaluation_size)
    }

    horizon_loss |>
      dplyr::filter(Time %in% selected_times) |>
      dplyr::arrange(Time, Model)
  })

  dplyr::bind_rows(truncated_loss)
}

# Summarise mean pinball loss from an already-truncated long-format loss table.
## Input: long-format loss table containing Model, Horizon and Pinball_Loss
summarise_loss_long_pinball <- function(loss_long) {
  pinball_summary <- loss_long |>
    dplyr::filter(!is.na(Pinball_Loss)) |>
    dplyr::group_by(Model, Horizon) |>
    dplyr::summarise(
      N_Forecasts = dplyr::n(),
      Mean_Pinball_Loss = mean(Pinball_Loss),
      .groups = "drop"
    )

  pinball_summary_wide <- pinball_summary |>
    dplyr::select(Model, Horizon, Mean_Pinball_Loss) |>
    tidyr::pivot_wider(names_from = Model, values_from = Mean_Pinball_Loss)

  list(
    pinball_summary = pinball_summary,
    pinball_summary_wide = pinball_summary_wide
  )
}

# Build a common complete-case sample across several loss-result settings.
# For each horizon, this keeps only times where every setting and every model
# has a valid loss. This is useful when comparing rolling-window sizes.
build_common_complete_case_loss_samples <- function(loss_results_by_setting,
                                                    horizons = NULL,
                                                    setting_size_name = "Rolling_Window_Size") {
  setting_names <- names(loss_results_by_setting)

  if (is.null(setting_names) || any(setting_names == "")) {
    stop("loss_results_by_setting must be a named list.", call. = FALSE)
  }

  horizon_names <- if (is.null(horizons)) {
    unique(unlist(lapply(loss_results_by_setting, function(item) {
      unique(item$loss_results$loss_all_models$Horizon)
    })))
  } else if (is.character(horizons)) {
    horizons
  } else {
    paste0("H", horizons)
  }

  model_names <- sort(unique(unlist(lapply(loss_results_by_setting, function(item) {
    unique(item$loss_results$loss_all_models$Model)
  }))))

  expected_pairs <- length(setting_names) * length(model_names)

  valid_loss_all_settings <- dplyr::bind_rows(lapply(setting_names, function(setting_name) {
    item <- loss_results_by_setting[[setting_name]]
    setting_size <- item[[setting_size_name]]

    item$loss_results$loss_all_models_valid |>
      dplyr::filter(Horizon %in% horizon_names) |>
      dplyr::mutate(
        Setting = setting_name,
        Setting_Size = setting_size
      )
  }))

  common_times <- valid_loss_all_settings |>
    dplyr::distinct(Setting, Model, Horizon, Time) |>
    dplyr::group_by(Horizon, Time) |>
    dplyr::summarise(
      N_Valid_Setting_Model_Pairs = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::filter(N_Valid_Setting_Model_Pairs == expected_pairs) |>
    dplyr::select(Horizon, Time)

  common_loss_all_settings <- valid_loss_all_settings |>
    dplyr::semi_join(common_times, by = c("Horizon", "Time")) |>
    dplyr::arrange(Setting_Size, Horizon, Time, Model)

  loss_long_by_setting <- lapply(setting_names, function(setting_name) {
    common_loss_all_settings |>
      dplyr::filter(Setting == setting_name) |>
      dplyr::select(Model, Time, Horizon, Actual_Return, Pinball_Loss)
  })
  names(loss_long_by_setting) <- setting_names

  common_counts <- common_times |>
    dplyr::count(Horizon, name = "N_Common_Forecasts") |>
    dplyr::arrange(as.numeric(gsub("H", "", Horizon)))

  setting_counts <- common_loss_all_settings |>
    dplyr::count(Setting, Setting_Size, Model, Horizon, name = "N_Forecasts") |>
    dplyr::arrange(Setting_Size, as.numeric(gsub("H", "", Horizon)), Model)

  list(
    common_times = common_times,
    common_counts = common_counts,
    setting_counts = setting_counts,
    common_loss_all_settings = common_loss_all_settings,
    loss_long_by_setting = loss_long_by_setting,
    model_names = model_names
  )
}

# Isolate performance data for a single chosen forecast horizon and convert it into a clean numeric matrix
## Input: combined long format data containing pinball loss record for all models, extract a single horizon value
loss_long_to_matrix <- function(loss_long, horizon_name) {
  # Filtering and Reshaping Data
  loss_comparison <- loss_long |>
    dplyr::filter(Horizon == horizon_name) |>
    dplyr::select(Time, Model, Pinball_Loss) |>
    # Each model has its own column 
    tidyr::pivot_wider(names_from = Model, values_from = Pinball_Loss) |>
    # Ensure time index in ascending order 
    dplyr::arrange(Time)

  # Keeping only time periods where all models have full data
  loss_comparison <- loss_comparison[stats::complete.cases(loss_comparison), ]
  # Drop time index
  as.matrix(loss_comparison[-1])
}


# Run MCS procedure for a single forecast horizon
# Input: specific horizon, combined long format data containing pinball loss record for all models
run_mcs_horizon <- function(horizon_name,
                            loss_long,
                            alpha_mcs = 0.05,
                            B = 5000,
                            statistic = "Tmax",
                            seed = 123) {
  # Convert the loss data into an aligned, time-ordered numeric matrix.
  loss_data <- loss_long_to_matrix(loss_long, horizon_name)

  set.seed(seed)
  # Running the MCS Test
  mcs_result <- MCS::MCSprocedure(
    Loss = loss_data,
    alpha = alpha_mcs,
    B = B,
    statistic = statistic
  )

  # Extracting Included and Excluded Models
  included_models <- mcs_result@Info$included
  excluded_models <- mcs_result@Info$excluded

  # Constructing Summary Table
  summary <- tibble::tibble(
    Horizon = horizon_name,
    N_Forecasts = nrow(loss_data),
    N_Included = length(included_models),
    Included_Models = paste(included_models, collapse = ", "),
    Excluded_Models = ifelse(
      length(excluded_models) == 0,
      "None",
      paste(excluded_models, collapse = ", ")
    )
  )

  # Function Return Value
  list(
    Horizon = horizon_name,
    Loss_Data = loss_data,
    MCS_Result = mcs_result,
    Included_Models = included_models,
    Summary = summary
  )
}

# Run MCS procedure across multiple forecast horizons at once
## Input: vector of horizon, combined long format data containing pinball loss record for all models
run_mcs_all_horizons <- function(horizons,
                                 loss_long,
                                 alpha_mcs = 0.05,
                                 B = 5000,
                                 statistic = "Tmax",
                                 seed = 123) {
  horizon_names <- paste0("H", horizons)

  # Loop through each horizon and collect the output result into a single list
  mcs_results <- lapply(horizon_names, function(horizon_name) {
    run_mcs_horizon(horizon_name, loss_long, alpha_mcs, B, statistic, seed)
  })
  # Assign horizon names to the list element
  names(mcs_results) <- horizon_names

  # Aggregating Summary Reports
  # Extract summary table from each horizon and combine them into a single data frame
  included_summary <- dplyr::bind_rows(lapply(mcs_results, `[[`, "Summary"))

  # Creating the Long Inclusion Table
  # Two-column table listing models that survived the MCS test alongside its corresponding horizon
  included_long <- dplyr::bind_rows(lapply(mcs_results, function(result) {
    tibble::tibble(
      Horizon = result$Horizon,
      Included_Model = result$Included_Models
    )
  }))

  # Constructing the Boolean Comparison Grid
  included_matrix <- included_long |>
    dplyr::mutate(Included = TRUE) |>
    tidyr::pivot_wider(
      names_from = Included_Model,
      values_from = Included,
      values_fill = FALSE
    )

  # Returning Consolidated Results
  list(
    Results = mcs_results,
    Included_Summary = included_summary,
    Included_Long = included_long,
    Included_Matrix = included_matrix
  )
}

# Evaluates model performance using the Nemenyi test for a single forecast horizon
# Run Nemenyi for a specific forecast horizon to evaluate relative model ranks and statistical differences
# Input: a target forecast horizon (eg H1), combined long format data containing pinball loss record for all models
run_nemenyi_horizon <- function(horizon_name,
                                loss_long,
                                conf.level = 0.95,
                                plottype = "none") {
  # Convert the loss data into an aligned, time-ordered numeric matrix
  loss_data <- loss_long_to_matrix(loss_long, horizon_name)

  # Running the Nemenyi Test
  nemenyi_result <- tsutils::nemenyi(
    loss_data,
    conf.level = conf.level,
    plottype = plottype
  )

  # Extracts the average rank of each model across all time steps and sorts them in ascending order
  mean_ranks <- sort(nemenyi_result$means)
  # Pulls the name of the top-ranked model
  best_model <- names(mean_ranks)[1]
  # Extracts the numerical average rank value of that top-ranked model
  best_mean_rank <- mean_ranks[1]
  # Extracts the calculated Critical Difference (CD) value
  critical_difference <- nemenyi_result$cd

  # Grouping Models Against the Best Model
  # Identifies models whose average rank falls within the Critical Difference boundary
  not_different_from_best <- names(mean_ranks)[
    mean_ranks <= best_mean_rank + critical_difference
  ]
  # Models whose rank distance exceeds the Critical Difference are statistically significantly worse.
  significantly_worse <- setdiff(names(mean_ranks), not_different_from_best)

  # Detailed Model Rank Summary
  rank_summary <- tibble::tibble(
    Horizon = horizon_name,
    Model = names(mean_ranks),
    Mean_Rank = as.numeric(mean_ranks),
    Best_Model = best_model,
    Rank_Difference_From_Best = as.numeric(mean_ranks - best_mean_rank),
    Critical_Difference = critical_difference,
    Not_Significantly_Different_From_Best = names(mean_ranks) %in% not_different_from_best
  )

  # High-Level Horizon Summary
  summary <- tibble::tibble(
    Horizon = horizon_name,
    N_Forecasts = nrow(loss_data),
    Best_Model = best_model,
    Best_Mean_Rank = as.numeric(best_mean_rank),
    Critical_Difference = critical_difference,
    N_Not_Significantly_Different = length(not_different_from_best),
    Models_Not_Significantly_Different_From_Best = paste(
      not_different_from_best,
      collapse = ", "
    ),
    Models_Significantly_Worse = ifelse(
      length(significantly_worse) == 0,
      "None",
      paste(significantly_worse, collapse = ", ")
    )
  )

  # Output List
  list(
    Horizon = horizon_name,
    Loss_Data = loss_data,
    Nemenyi_Result = nemenyi_result,
    Rank_Summary = rank_summary,
    Not_Different_From_Best = not_different_from_best,
    Summary = summary
  )
}

# Runs Nemenyi tests across multiple forecast horizons
## Input: vector of horizon, combined long format data containing pinball loss record for all models
run_nemenyi_all_horizons <- function(horizons,
                                     loss_long,
                                     conf.level = 0.95,
                                     plottype = "none") {
  # Converts numeric horizon values into text label strings
  horizon_names <- paste0("H", horizons)

  # Loop through each horizon, run Nemenyi test and collects all individual horizon results into a list
  nemenyi_results <- lapply(horizon_names, function(horizon_name) {
    run_nemenyi_horizon(horizon_name, loss_long, conf.level, plottype)
  })
  # Assigns horizon text labels
  names(nemenyi_results) <- horizon_names

  # Combining Horizon Summaries
  # Extract the summary table from each horizon result and stacks them vertically into a single consolidated table
  not_different_summary <- dplyr::bind_rows(lapply(nemenyi_results, `[[`, "Summary"))
  # Extracts the rank summary table from each horizon result and stacks them vertically into one master table
  rank_summary <- dplyr::bind_rows(lapply(nemenyi_results, `[[`, "Rank_Summary"))

  # Filtering Top Performers
  not_different_long <- rank_summary |>
    dplyr::filter(Not_Significantly_Different_From_Best) |>
    dplyr::select(Horizon, Model, Mean_Rank, Best_Model, Rank_Difference_From_Best)

  # Reshapes the filtered top-performer table into comparison grid
  not_different_matrix <- not_different_long |>
    dplyr::select(Horizon, Model) |>
    dplyr::mutate(Not_Different_From_Best = TRUE) |>
    tidyr::pivot_wider(
      names_from = Model,
      values_from = Not_Different_From_Best,
      values_fill = FALSE
    )

  # Consolidated Output
  list(
    Results = nemenyi_results,
    Not_Different_Summary = not_different_summary,
    Not_Different_Long = not_different_long,
    Not_Different_Matrix = not_different_matrix,
    Rank_Summary = rank_summary
  )
}

# Converts numerical quantile error value into a formatted text string
## Input: A value or vector of quantile error 
format_quantile_error <- function(x) {
  sprintf("%+g", x)
}

# converts the numbers into a clean, text-based key.
## Input: A value or vector of quantile error 
make_quantile_error_key <- function(x) {
  # formats the number into text containing an explicit sign
  label <- format_quantile_error(x)
  # Replaces a + sign with plus_
  label <- sub("^\\+", "plus_", label)
  # Replaces a - sign with minus_
  label <- sub("^-", "minus_", label)

  # Add qerr_ at the beginning of the text and replace . with _
  paste0("qerr_", gsub("\\.", "_", label))
}

# Creates a clean, human-readable label designed
## Input: A value or vector of quantile error
make_quantile_error_label <- function(x) {
  # Add QE = at the start of the text and format the text containing an explicit sign
  paste0("QE = ", format_quantile_error(x))
}

# Shorten the name for labelling
## Input: A character string or vector of text strings
shorten_names <- function(text) {
  text %>%
    str_replace_all("Oracle_GJRGARCH_Perturbed", "Perturbed") %>%
    str_replace_all("Oracle_GJRGARCH", "Oracle")
}
