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
  # If no package missing, load the library
  invisible(lapply(packages, library, character.only = TRUE))
}

# Sets up a consistent standard model configuration.(Including oracle model where fixed parameter is applied)
## Input: model type (e.g. sGarch, eGarch, GJRGarch) / if fixed parameter is provided, lock in the fixed parameter for oracle model specification
make_garch_spec <- function(model, fixed.pars = NULL) {
  rugarch::ugarchspec(
    # Define the volatility part of the model
    variance.model = list(model = model, garchOrder = c(1, 1)),
    # Define the return mean equation
    mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
    # Define the distribution for the model error 
    distribution.model = "std",
    # Pass the fixed parameter into the model configuration (for oracle model configuration)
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
  
  # Extract the adjusted close price
  prices <- quantmod::Ad(gspc)
  # Calculates log returns and removes missing values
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
standardized_quantile <- function(distribution, alpha, pars) {
  # Create a quantile argument list for qdist function
  q_args <- list(
    distribution = distribution,
    p = alpha,
    mu = 0,
    sigma = 1
  )
  # Check if there is shape or skew in parameter, if yes, add to the list argument 
  # Shape mean the degree of freedom
  if ("shape" %in% names(pars)) {
    q_args$shape <- unname(pars["shape"])
  }
  
  if ("skew" %in% names(pars)) {
    q_args$skew <- unname(pars["skew"])
  }
  
  # Using those argument list and return the quantile(VaR) value (q_alpha value in computing the VaR)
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
    # Determines the maximum valid forecast horizon for current step i to prevent forecasting beyond the end of the data
    max_h_now <- min(max(horizons), n - i)
    horizons_now <- horizons[horizons <= max_h_now]
    
    # Expanding window / Rolling window
    # Rolling window uses a fixed-length window
    if (window_type == "expanding") {
      # Expanding window use all available historical data from 1 to i
      train_data <- actual_returns[seq_len(i)]
    } else {
      # Rolling window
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
        # Creates a small function that receives the error object
        # If an error happens, return NULL
        error = function(e) NULL
      )
      
      # Extract the parameter estimate
      pars <- fixed_pars
      # Extract the distribution type from the GARCH specification
      distribution <- spec@model$modeldesc$distribution
      # Since this model uses fixed parameters, take the parameters and distribution directly from the specification, then use them later to calculate the VaR quantile
      
    } else {
      # If there is no predefined parameter, fit the model 
      fit_now <- tryCatch(
        suppressWarnings(fit_garch_model(spec, train_data)),
        # Creates a small function that receives the error object
        # If an error happens, return NULL
        error = function(e) NULL
      )
      
      # skips to the next loop if model fitting fails (Skip forecasting)
      if (is.null(fit_now)) {
        next
      }
      
      # Obtain the forecast using the fitted model
      fc <- tryCatch(
        # rugarch to forecast from the fitted model.
        suppressWarnings(rugarch::ugarchforecast(fit_now, n.ahead = max_h_now)),
        # This handles error 
        # fc will either contain a valid forecast object, or NULL if forecasting failed
        error = function(e) NULL
      )
      
      # Extract the parameter estimate
      pars <- garch_coefficients(fit_now)
      # Extract the distribution type from the GARCH specification
      distribution <- fit_now@model$modeldesc$distribution
    }
    
    # Skip the extraction of sigma and quantile forecast if the fc contains NULL and move to the next loop 
    if (is.null(fc)) {
      next
    }
    
    # Calculating Value-at-Risk (Quantiles)
    # Extract the forecast mean return
    mu_hat <- as.numeric(fitted(fc))
    # Extract the forecasted volatility (conditional standard deviation)
    sigma_hat <- as.numeric(sigma(fc))
    # Calculate standardized quantile used for VaR
    q_alpha <- standardized_quantile(distribution, alpha, pars)
    
    # Loop and store the value into the matrix
    for (h in horizons_now) {
      # find which column should store the forecast for horizon (if h = 5, h_col = 5)
      h_col <- match(h, horizons)
      # GARCH forecast volatility at horizon h
      sigma_mat[i + h, h_col] <- sigma_hat[h]
      quantile_mat[i + h, h_col] <- mu_hat[h] + sigma_hat[h] * q_alpha + quantile_error_vec[h_col]
    }
  }
  
  # Assign column label to the output matrix
  colnames(quantile_mat) <- paste0("Quantile_H", horizons)
  
  # If sigma_mat is not NULL, then give it column names.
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
    # creates a data frame version of the sigma forecasts with time indexing
    sigma_df = if (!is.null(sigma_mat)) data.frame(Time = seq_len(n), sigma_mat) else NULL,
    # creates a data frame version of the quantile forecasts with time indexing 
    quantile_df = data.frame(Time = seq_len(n), quantile_mat),
    quantile_error = quantile_error_vec
  )
}

# To run backtests across multiple forecasting models at once
## Input: model setting - list that contains the setup for each model, vector of actual return data
run_forecast_benchmark <- function(model_settings,
                                   actual_returns,
                                   alpha = 0.05,
                                   horizons = 1:20,
                                   initial_window = 200,
                                   window_type = c("expanding", "rolling"),
                                   rolling_window = NULL) {
  # Check and match the input against allowed option, if unspecified, it defaults to the first option ("expanding")
  window_type <- match.arg(window_type)
  
  # Loop over every single model in model_settings
  # For each model name in the model setting, run the following code
  # Results are collected into a single output list stored in model_evals
  model_evals <- lapply(names(model_settings), function(model_name) {
    # Extract one particular model type
    model_setup <- model_settings[[model_name]]
    
    # Run the forecast model engine
    run_forecast_model(
      # Pass current model name into the function
      model_name = model_name,
      actual_returns = actual_returns,
      # Which method to use (Define in model setting) - garch / historical
      method = model_setup$method,
      # Define the model specification (Define in model setting) 
      spec = model_setup$spec,
      # Pass the quantile error setting
      quantile_error = model_setup$quantile_error,
      alpha = alpha,
      horizons = horizons,
      initial_window = initial_window,
      window_type = window_type,
      rolling_window = rolling_window
    )
  })
  
  # Labels each element in the resulting list with its corresponding model name
  names(model_evals) <- names(model_settings)
  # model_evals is a list containing forecast results for all models (Eg. model_evals$Oracle_GJRGARCH, model_evals$HS)
  model_evals
}

# Compute the quantile loss and violation rate 
# Calculates forecast evaluation results for ONE model
## Input: evaluation output, actual returns data
compute_loss_for_model <- function(model_eval,
                                   actual_returns,
                                   alpha = 0.05,
                                   horizons = 1:20) {
  # The number of return observations
  n <- length(actual_returns)
  # The number of forecast horizons
  n_h <- length(horizons)
  
  # Creates a matrix from the actual returns
  actual_mat <- matrix(actual_returns, nrow = n, ncol = n_h)
  # Gives names to the columns of actual return matrix (actual_mat)
  colnames(actual_mat) <- paste0("Actual_H", horizons)
  
  # Identifying Risk Breaches (Violations)
  # Extract the quantile forecast matrix for ONE model
  quantile_mat <- model_eval$quantile_mat
  # Checks whether the actual return is less than or equal to the forecasted quantile
  hit_mat <- actual_mat <= quantile_mat
  colnames(hit_mat) <- paste0("H", horizons)
  # Calculating Pinball Loss (Quantile Loss) for every time point and every horizon
  loss_mat <- (alpha - hit_mat) * (actual_mat - quantile_mat)
  # Gives names to the loss matrix columns
  colnames(loss_mat) <- paste0("H", horizons)
  
  # Creates a data frame with time indexing
  loss_df <- data.frame(Time = seq_len(n), loss_mat)
  hit_df <- data.frame(Time = seq_len(n), hit_mat)
  
  # Reshapes the hit/violation table so each row represents one time point and one horizon
  hit_long <- hit_df |>
    tidyr::pivot_longer(
      # Reshape all columns except Time
      cols = -Time,
      # H1, H2,... under the same column named "Horizon"
      names_to = "Horizon",
      # The value (TRUE/FALSE) falls under column named "HIT"
      values_to = "Hit"
    )
  
  # Turns the loss table from wide format into long format, then adds model information
  loss_long <- loss_df |>
    # Collapses all horizon columns (except Time) into two key columns: Horizon and Pinball_Loss
    tidyr::pivot_longer(
      # Reshape all columns except Time
      cols = -Time,
      # The old column names should go into a new column called Horizon
      names_to = "Horizon",
      # The old loss values should go into a new column called Pinball_Loss
      values_to = "Pinball_Loss"
    ) |>
    dplyr::left_join(hit_long, by = c("Time", "Horizon")) |>
    # Appends the model name and maps the matching actual return to each time row
    dplyr::mutate(
      # Adds a new column
      Model = model_eval$model_name,
      # Adds the actual return for each time row
      Actual_Return = actual_returns[Time]
      # Now the table has: Time, Horizon, Pinball_Loss, Model, Actual_Return
    ) |>
    # Reorders columns cleanly for summary analysis
    dplyr::select(Model, Time, Horizon, Actual_Return, Hit, Pinball_Loss)
  
  # Creates small summary tables for ONE model: average pinball loss by horizon and empirical violation rate by horizon.
  # Generate summary table computing the average pinball loss across time for each forecast horizon
  pinball_summary <- tibble::tibble(
    # Create a column "Model" and extract the model name
    Model = model_eval$model_name,
    # Create a column "Horizon" and each row represent one horizon
    Horizon = paste0("H", horizons),
    # Calculates average pinball loss for each horizon by computing the column mean of the loss matrix
    Mean_Pinball_Loss = colMeans(loss_mat, na.rm = TRUE)
  )
  
  # Generate summary table computing the empirical violation rate
  violation_summary <- tibble::tibble(
    # Create a column "Model" and extract the model name
    Model = model_eval$model_name,
    # Create a column "Horizon" and each row represent one horizon
    Horizon = paste0("H", horizons),
    # Calculates average violation rate for each horizon by computing the column mean of the hit matrix
    Violation_Rate = colMeans(hit_mat, na.rm = TRUE)
  )
  
  # A list lets the function return many outputs at the same time
  list(
    # saves the name of the model being evaluated
    model_name = model_eval$model_name,
    # returns the matrix of actual returns
    actual_mat = actual_mat,
    # returns the violation matrix
    hit_mat = hit_mat,
    # returns the matrix of pinball losses.
    loss_mat = loss_mat,
    # returns the loss matrix as a data frame with a Time column
    loss_df = loss_df,
    # returns the loss data in long format - Long format is useful for grouping, plotting, and statistical tests
    loss_long = loss_long,
    # returns the average pinball loss by horizon
    pinball_summary = pinball_summary,
    # returns the violation rate by horizon
    violation_summary = violation_summary
  )
}

# Keep only loss rows where every model has a valid loss for the same horizon and time
filter_complete_loss_sample <- function(loss_long,
                                        horizons = NULL) {
  # Create horizon name 
  horizon_names <- if (is.null(horizons)) {
    # If horizons is not provided in the function, extract it from loss_long data ("H1", "H2",...)
    unique(loss_long$Horizon)
  } else {
    # Change the format of horizon from numerical value to "H1","H2",..
    paste0("H", sub("^H", "", horizons))
  }
  
  # Starts with the full long-format loss table
  valid_loss <- loss_long |>
    # Extract the specific horizons row & keeps rows where Pinball_Loss is not missing
    dplyr::filter(Horizon %in% horizon_names, !is.na(Pinball_Loss))
  
  # Extract the model names
  model_names <- sort(unique(loss_long$Model))
  # Count the number of models 
  expected_models <- length(model_names)
  
  # Finds the Horizon and Time combinations where every model has a valid loss
  complete_times <- valid_loss |>
    # Valid loss already contain the selected horizons and valid pinball loss value
    # Keep unique combination of model, horizon, time
    dplyr::distinct(Model, Horizon, Time) |>
    # Group by horizon and time
    dplyr::group_by(Horizon, Time) |>
    # Count how many models have valid losses for that specific horizon and time
    dplyr::summarise(
      N_Valid_Models = dplyr::n(),
      .groups = "drop"
    ) |>
    # Keep rows where the number of valid models equals the total number of expected models
    dplyr::filter(N_Valid_Models == expected_models) |>
    # Only keep horizon and time column (Count column no longer needed)
    dplyr::select(Horizon, Time)
  
  # Valid loss already contain the selected horizons and valid pinball loss value
  valid_loss |>
    # Keeps rows whose Horizon and Time appear in "complete_times"
    dplyr::semi_join(complete_times, by = c("Horizon", "Time")) |>
    # Sort using horizons, time then model
    dplyr::arrange(as.numeric(gsub("H", "", Horizon)), Time, Model)
}

# To compute the pinball loss and violation rate for ALL models
## Input: model evaluation, actual return data
compute_all_losses <- function(model_evals,
                               actual_returns,
                               alpha = 0.05,
                               horizons = 1:20) {
  # Loop over every evaluated model and run the compute loss for each of the model
  # the function will apply compute_loss_for_model() to every model forecast result
  loss_evals <- lapply(model_evals, compute_loss_for_model, actual_returns, alpha, horizons)
  # So loss_evals becomes a list where each element contains the loss results for one model
  # Eg. loss_evals$gjrGARCH, loss_evals$HS and each item contains loss_mat, loss_long, pinball_summary, violation_summary
  
  # Combines the long-format loss tables from ALL models into one big table
  loss_all_models <- dplyr::bind_rows(lapply(loss_evals, `[[`, "loss_long"))
  # Keeps only rows where the pinball loss actually exists
  loss_all_models_valid <- dplyr::filter(loss_all_models, !is.na(Pinball_Loss))
  # Keeps only horizon-time rows where every model has a valid loss
  loss_all_models_common <- filter_complete_loss_sample(loss_all_models, horizons)
  
  # Aggregating & Reshaping Pinball Loss Scores
  # Computes mean pinball loss using the complete common sample
  pinball_summary <- loss_all_models_common |>
    dplyr::group_by(Model, Horizon) |>
    dplyr::summarise(
      Mean_Pinball_Loss = mean(Pinball_Loss),
      .groups = "drop"
    )
  # Reshape the summary table into wide format so each columns(model) has its average pinball loss value
  pinball_summary_wide <- pinball_summary |>
    tidyr::pivot_wider(names_from = Model, values_from = Mean_Pinball_Loss)
  
  # Aggregating & Reshaping Violation Rates
  # Computes violation rates using the same complete common sample
  violation_summary <- loss_all_models_common |>
    dplyr::group_by(Model, Horizon) |>
    dplyr::summarise(
      Violation_Rate = mean(Hit),
      .groups = "drop"
    )
  # Reshape the summary table into wide format so each column (model) has its own violation rate
  violation_summary_wide <- violation_summary |>
    tidyr::pivot_wider(names_from = Model, values_from = Violation_Rate)
  
  common_counts <- loss_all_models_common |>
    dplyr::distinct(Model, Horizon, Time) |>
    dplyr::count(Horizon, Model, name = "N_Common_Forecasts") |>
    dplyr::arrange(as.numeric(gsub("H", "", Horizon)), Model)
  
  # Consolidated Output into a list
  list(
    # returns the full loss result for each individual model
    loss_evals = loss_evals,
    # returns one combined long-format table for all models
    loss_all_models = loss_all_models,
    # returns the cleaned version of loss_all_models (With no missing pinball loss value)
    loss_all_models_valid = loss_all_models_valid,
    # returns the complete common sample used for final model comparison
    loss_all_models_common = loss_all_models_common,
    # returns the number of common forecasts used by model and horizon
    common_counts = common_counts,
    # returns the average pinball loss summary in long format (One row per model and horizon)
    pinball_summary = pinball_summary,
    # returns the same pinball loss summary in wide format
    pinball_summary_wide = pinball_summary_wide,
    # returns the violation-rate summary in long format (One row per model and horizon)
    violation_summary = violation_summary,
    # returns the same violation-rate summary in wide format
    violation_summary_wide = violation_summary_wide
  )
}

# Keep only a fixed number of loss observations for each horizon - each horizon have the same evaluation sample size
## Input: long-format loss table, target evaluation sample size, horizon vector
truncate_loss_long_by_evaluation_size <- function(loss_long,
                                                  evaluation_size,
                                                  horizons = NULL) {
  
  # converts the horizon input into a consistent format ("H1", "H2", "H3", ...)
  horizon_names <- if (is.null(horizons)) {
    # If horizon is not specified, compute across all horizons
    unique(loss_long$Horizon)
  } else if (is.character(horizons)) {
    # If horizons is in character form (Eg. "H1", "H10"), then keep it as it is
    horizons
  } else {
    # If not, convert it to string format by adding "H" in front of the number
    paste0("H", horizons)
  }
  
  # Starts a loop over each horizon name
  truncated_loss <- lapply(horizon_names, function(horizon_name) {
    # Loop through each horizon  
    horizon_loss <- loss_long |>
      # keeps only the rows for the current horizon
      dplyr::filter(Horizon == horizon_name)
    
    loss_comparison <- horizon_loss |>
      # Reshapes the data into table where rows = time steps and columns = models
      dplyr::select(Time, Model, Pinball_Loss) |>
      # Each model has its column (every row is one time point, and every model’s loss appears side by side)
      tidyr::pivot_wider(names_from = Model, values_from = Pinball_Loss) |>
      # Sort the row by time
      dplyr::arrange(Time)
    
    # Identifies time steps where every model has a valid loss value, guaranteeing identical evaluation windows across models
    complete_times <- loss_comparison$Time[stats::complete.cases(loss_comparison)]
    # Important because MCS or Nemenyi need each model to be compared over the same set of observations
    
    # Validation check to ensure the data available is = to preset evaluation size 
    # Check whether there are enough complete observations for the current horizon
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

    # Keep the last evaluation_size complete time points
    selected_times <- utils::tail(complete_times, evaluation_size)
    
    # Filters the horizon data frame to keep only rows matching selected_times and sorts them chronologically by time and model name
    # horizon_loss contains the loss data for one horizon only
    horizon_loss |>
      # keeps only the rows where Time is inside selected_times - this line applies the chosen evaluation window to the current horizon
      dplyr::filter(Time %in% selected_times) |>
      # sorts the remaining rows by time and model
      dplyr::arrange(Time, Model)
  })
  
  # Stacks all the horizon-specific tables into one big table
  dplyr::bind_rows(truncated_loss)
}

# Summarize the average pinball loss for each model and each horizon
## Input: long-format loss table containing Model, Horizon and Pinball_Loss
summarise_loss_long_pinball <- function(loss_long) {
  pinball_summary <- loss_long |>
    # Remove missing pinball loss value 
    dplyr::filter(!is.na(Pinball_Loss)) |>
    # Group by model and horizon
    dplyr::group_by(Model, Horizon) |>
    dplyr::summarise(
      # Compute the number of valid forecast
      N_Forecasts = dplyr::n(),
      # Compute the average pinball loss
      Mean_Pinball_Loss = mean(Pinball_Loss),
      # Remove the grouping after summarising
      .groups = "drop"
    )
  
  # Reshape to wide format 
  pinball_summary_wide <- pinball_summary |>
    # keeps columns needed for the wide summary table
    dplyr::select(Model, Horizon, Mean_Pinball_Loss) |>
    # Each model name becomes its own column
    tidyr::pivot_wider(names_from = Model, values_from = Mean_Pinball_Loss)
  
  list(
    # pinball_summary: long format, better for analysis.
    pinball_summary = pinball_summary,
    # pinball_summary_wide: wide format, better for comparison tables.
    pinball_summary_wide = pinball_summary_wide
  )
}


# Build comparable loss samples across different settings
## Input: A list of group results, horizons, and optional setting value field
build_common_complete_case_loss_samples <- function(loss_results_by_setting,
                                                    horizons = NULL,
                                                    setting_value_name = NULL) {
  # Extracts the names of each setting from the list (Eg. window_100, window_200)
  setting_names <- names(loss_results_by_setting)
  
  # If names are missing, throw an error
  if (is.null(setting_names) || any(setting_names == "")) {
    # This is important because the function needs setting names to label and track results
    stop("loss_results_by_setting must be a named list.", call. = FALSE)
  }
  
  horizon_names <- if (is.null(horizons)) {
    # If horizon is not specified, collect all unique horizon names across all settings
    unique(unlist(lapply(loss_results_by_setting, function(item) {
      item$loss_results$loss_all_models$Horizon
    })))
  } else {
    # If not, convert it to string format by adding "H" in front of the number (Eg. "H1", "H10")
    paste0("H", sub("^H", "", horizons))
  }
  
  # Look through every setting, extract all model names, remove duplicates, sort them, and store them in model_names
  # Collects all model names across all settings (HS, eGARCH, ...)
  model_names <- sort(unique(unlist(lapply(loss_results_by_setting, function(item) {
    # Extract the model names in item 
    unique(item$loss_results$loss_all_models$Model)
  }))))
  
  # Calculates valid rows that must exist at each time point for that time point to be considered complete
  # Eg. setting_names = 3 and 5 different models = 15 values for each horizons
  # Expected pair is the required number of valid observations for a horizon-time point to be treated as complete across all settings and all models
  expected_pairs <- length(setting_names) * length(model_names)
  
  # Start a loop over every setting name and stack the result together and store in valid_loss_all_settings
  valid_loss_all_settings <- dplyr::bind_rows(lapply(setting_names, function(setting_name) {
    # Extracts the loss result for the current setting
    # item contain result from one particular setting (Eg. "window_100")
    item <- loss_results_by_setting[[setting_name]]
    # Extracts the setting value if a field name is supplied; otherwise uses the setting name
    if (is.null(setting_value_name)) {
      # If no setting value field is provided, the code uses the setting name itself as the setting value.
      setting_value <- setting_name
      # This checks whether the requested setting value field exists inside the current item.
    } else if (setting_value_name %in% names(item)) {
      # If the field exists, this extracts it
      setting_value <- item[[setting_value_name]]
      # If the user gave a setting_value_name, but that field does not exist in the current item.
    } else {
      stop(
        "Setting '",
        setting_name,
        "' does not contain a field named '",
        setting_value_name,
        "'.",
        call. = FALSE
      )
    }
    
    setting_loss <- if ("loss_all_models_common" %in% names(item$loss_results)) {
      item$loss_results$loss_all_models_common
    } else {
      item$loss_results$loss_all_models_valid
    }
    
    # Extract the valid, non-missing loss table for this setting
    setting_loss |>
      # Filter for specify horizons
      dplyr::filter(Horizon %in% horizon_names) |>
      dplyr::mutate(
        # Add new column "setting" - the label or list name & "Setting_Value" - actual numeric value used for sorting and summaries
        Setting = setting_name,
        Setting_Value = setting_value
      )
  }))
  
  # Extract the time points which are valid for every model
  common_times <- valid_loss_all_settings |>
    # Keep unique combination (Prevent duplicate rows)
    dplyr::distinct(Setting, Model, Horizon, Time) |>
    # Group the data by horizon and time
    dplyr::group_by(Horizon, Time) |>
    dplyr::summarise(
      # Counts the valid pairs exist at each horizon-time combination
      N_Valid_Setting_Model_Pairs = dplyr::n(),
      # Removes the grouping after summarising
      .groups = "drop"
    ) |>
    # Keeps only time points where the count equals the required full count
    dplyr::filter(N_Valid_Setting_Model_Pairs == expected_pairs) |>
    # Keeps only the horizon and time columns
    dplyr::select(Horizon, Time)
  
  # Start with table contains valid loss rows from all settings and all models
  common_loss_all_settings <- valid_loss_all_settings |>
    # Keeps only rows whose Horizon and Time are in common_times
    dplyr::semi_join(common_times, by = c("Horizon", "Time")) |>
    # Sort the table by setting value, horizon, time and model
    dplyr::arrange(Setting_Value, Horizon, Time, Model)
  
  # Creates a separate filtered loss table for each setting
  # Loops through each setting name
  loss_long_by_setting <- lapply(setting_names, function(setting_name) {
    # starts with the common complete loss table
    common_loss_all_settings |>
      # Takes only the rows for the current setting (Eg. rolling window = 50)
      dplyr::filter(Setting == setting_name) |>
      dplyr::select(Model, Time, Horizon, Actual_Return, dplyr::any_of("Hit"), Pinball_Loss)
  })
  # Gives names back to the list to access later (Eg Instead of loss_long_by_setting[[1]], we can use loss_long_by_setting$window_100)
  names(loss_long_by_setting) <- setting_names
  
  # Creates a summary of how many common forecast times remain
  # common_times contains the horizon-time pairs that are complete across all settings and all models
  common_counts <- common_times |>
    # Counts the number of common time points for each horizon - how many complete forecast observations remain after the common-sample filter
    dplyr::count(Horizon, name = "N_Common_Forecasts") |>
    # Sorts horizons in numeric order (H1, H2,...)
    dplyr::arrange(as.numeric(gsub("H", "", Horizon)))
  
  # Creates a detailed count table
  # Start with table contains only the common complete loss observations across all settings and all models
  setting_counts <- common_loss_all_settings |>
    # Counts how many valid forecasts each setting-model-horizon combination has after filtering
    # Confirms that each setting-model-horizon combination has the same number of observations after filtering
    dplyr::count(Setting, Setting_Value, Model, Horizon, name = "N_Forecasts") |>
    # sorts the table by setting value then horizons then model
    dplyr::arrange(Setting_Value, as.numeric(gsub("H", "", Horizon)), Model)
  
  list(
    # returns the common valid evaluation times
    common_times = common_times,
    # returns the number of common valid forecasts per horizon
    common_counts = common_counts,
    # returns the number of valid forecasts for each setting, model, and horizon
    setting_counts = setting_counts,
    # returns the full combined loss table after common-sample filtering
    common_loss_all_settings = common_loss_all_settings,
    # returns a list of separate loss tables, one per setting (loss_long_by_setting$window_100, loss_long_by_setting$window_200,..)
    loss_long_by_setting = loss_long_by_setting,
    # returns the list of model names found in the data
    model_names = model_names
  )
}

# Take a long-format loss table and convert one horizon into a wide comparison table
## Input: combined long format data containing pinball loss record for all models, extract a single horizon value
loss_long_to_comparison_table <- function(loss_long, horizon_name) {
  # Filtering and Reshaping Data
  loss_comparison <- loss_long |>
    # keeps rows for the selected horizon
    dplyr::filter(Horizon == horizon_name) |>
    # keeps columns needed for the statistical test
    dplyr::select(Time, Model, Pinball_Loss) |>
    # Each model has its own column 
    tidyr::pivot_wider(names_from = Model, values_from = Pinball_Loss) |>
    # Ensure time index in ascending order 
    dplyr::arrange(Time)

  # Keep rows where all columns have valid values
  loss_comparison[stats::complete.cases(loss_comparison), ]
}

# Take a long-format loss table and convert one horizon into a matrix
# Matrix is used later for statistical tests like MCS and Nemenyi.
## Input: combined long format data containing pinball loss record for all models, extract a single horizon value
loss_long_to_matrix <- function(loss_long, horizon_name) {
  loss_comparison <- loss_long_to_comparison_table(loss_long, horizon_name)
  # Drop time index
  as.matrix(loss_comparison[-1])
}


# Run MCS procedure for ONE forecast horizon
# Input: specific horizon, combined long format data containing pinball loss record for all models
run_mcs_horizon <- function(horizon_name,
                            loss_long,
                            alpha_mcs = 0.05,
                            B = 5000,
                            statistic = "Tmax",
                            seed = 123) {
  # Convert the loss data (long format) into matrix
  loss_data <- loss_long_to_matrix(loss_long, horizon_name)
  
  set.seed(seed)
  # Running the MCS Test
  mcs_result <- MCS::MCSprocedure(
    # Gives the loss matrix with each column is one model & each row is one time point 
    Loss = loss_data,
    # Define significance level
    alpha = alpha_mcs,
    # Pass the number of bootstrap replication
    B = B,
    statistic = statistic
  )
  
  # Extracting Included and Excluded Models
  included_models <- mcs_result@Info$included
  excluded_models <- mcs_result@Info$excluded
  
  # Constructing Summary Table
  summary <- tibble::tibble(
    # Stores the horizon being tested
    Horizon = horizon_name,
    # Stores the number of forecast loss observations used in the test : counts the number of rows in the loss matrix
    N_Forecasts = nrow(loss_data),
    # Counts how many models were included in the final confidence set
    N_Included = length(included_models),
    # Turns the included model names into text (Eg. HS,eGARCH)
    Included_Models = paste(included_models, collapse = ", "),
    # If no exclude model, then "None", if yes, then print exclude model 
    Excluded_Models = ifelse(
      length(excluded_models) == 0,
      "None",
      paste(excluded_models, collapse = ", ")
    )
  )
  
  # Function Return Value
  list(
    # Returns the horizon that was tested
    Horizon = horizon_name,
    # Returns the loss data 
    Loss_Data = loss_data,
    # Return the contains detailed MCS output, not just the summary
    MCS_Result = mcs_result,
    # Model in the superior model set 
    Included_Models = included_models,
    # Returns the clean summary table contain (Horizon, N_Forecasts, N_Included, Included_Models, Excluded_Models)
    Summary = summary
  )
}

# Run MCS procedure for ALL forecast horizons at once
## Input: vector of horizon, combined long format data containing pinball loss record for all models
run_mcs_all_horizons <- function(horizons,
                                 loss_long,
                                 alpha_mcs = 0.05,
                                 B = 5000,
                                 statistic = "Tmax",
                                 seed = 123) {
  # Converts numeric horizons into text horizon names
  horizon_names <- paste0("H", sub("^H", "", horizons))
  
  # Loop through each horizon in "horizon_names" and collect the output result into a single list named "mcs_results"
  mcs_results <- lapply(horizon_names, function(horizon_name) {
    run_mcs_horizon(horizon_name, loss_long, alpha_mcs, B, statistic, seed)
  })
  # mcs_results[[1]]:  MCS result for H1
  
  # Assign horizon names to the list element - Become "mcs_results$H1"
  names(mcs_results) <- horizon_names
  
  # Combines MCS summary tables from ALL horizons into one table
  included_summary <- dplyr::bind_rows(lapply(mcs_results, `[[`, "Summary"))
  
  # Create long table which gives one row per included model per horizon
  included_long <- dplyr::bind_rows(lapply(mcs_results, function(result) {
    tibble::tibble(
      # Extract the horizon
      Horizon = result$Horizon,
      # Stores models included in the MCS set
      Included_Model = result$Included_Models
    )
  }))
  
  # Creates a TRUE/FALSE table showing which models are included in the MCS set for each horizon.
  included_matrix <- included_long |>
    # Add a new column "Included" and every value = TRUE
    dplyr::mutate(Included = TRUE) |>
    tidyr::pivot_wider(
      # each Include_Model become new column
      names_from = Included_Model,
      # The value comes from the "Include"
      values_from = Included,
      # fills missing combinations with FALSE
      values_fill = FALSE
    )
  
  # Returning Consolidated Results
  list(
    # Return the full MCS result for each horizon
    Results = mcs_results,
    # Return the combined summary table for all horizons
    Included_Summary = included_summary,
    # Return long-format table of included models
    Included_Long = included_long,
    # Return a wide TRUE/FALSE matrix
    Included_Matrix = included_matrix
  )
}

# Run Nemenyi for ONE forecast horizon to evaluate relative model ranks and statistical differences
# Input: a target forecast horizon (eg H1), combined long format data containing pinball loss record for all models
run_nemenyi_horizon <- function(horizon_name,
                                loss_long,
                                conf.level = 0.95,
                                plottype = "none") {
  # Convert the loss data into a comparison table and matrix
  loss_comparison <- loss_long_to_comparison_table(loss_long, horizon_name)
  loss_data <- as.matrix(loss_comparison[-1])
  
  # Compare the loss data row by row 
  rank_matrix <- t(apply(loss_data, 1, function(x) {
    # Rank the smallest loss as 1, 2, ... (If there is tie, take the average)
    rank(x, ties.method = "average")
  }))
  # Gives the rank matrix the same model names as the loss matrix
  colnames(rank_matrix) <- colnames(loss_data)
  
  # Creates a long-format table of ranks
  rank_long <- data.frame(
    # Add time into the data frame
    Time = loss_comparison$Time,
    # Add the rank matrix where column: model & row: time point
    rank_matrix,
    # Keep the column names exactly the same
    check.names = FALSE
  ) |>
    # Change from wide format to long format 
    tidyr::pivot_longer(
      # Reshape all columns except time
      cols = -Time,
      # All model falls under a column called "Model"
      names_to = "Model",
      # Fill the values into a column named "Rank"
      values_to = "Rank"
    ) |>
    # Add a new column named "Horizon"
    dplyr::mutate(Horizon = horizon_name, .before = 1) |>
    # Sort by time, rank then model
    dplyr::arrange(Time, Rank, Model)
  
  # Creates a rank distribution table shows how frequently each model receives each rank
  rank_distribution <- rank_long |>
    # Group the data by horizon, model then rank
    dplyr::group_by(Horizon, Model, Rank) |>
    dplyr::summarise(
      # Count how many times this model received this rank
      N_Times = dplyr::n(),
      # R removes the last grouping variable (Rank) 
      .groups = "drop_last"
    ) |>
    dplyr::mutate(
      # Calculates the total number of forecast dates for that model and horizon
      N_Forecasts = sum(N_Times),
      # Calculates the share of forecast dates where the model received that rank.
      Rank_Share = N_Times / N_Forecasts
    ) |>
    # Removes the grouping
    dplyr::ungroup() |>
    # Sort by horizon model then rank
    dplyr::arrange(Horizon, Model, Rank)
  
  # Extract rank 1 information from the full rank distribution
  rank_one_summary <- rank_distribution |>
    # Filter row where rank = 1
    dplyr::filter(Rank == 1) |>
    # Create a new clean table and keeps only the columns defined
    dplyr::transmute(
      # Keep the model name
      Model,
      # Rename N_Times to Rank 1 Count 
      Rank_1_Count = N_Times,
      # Rename Rank_Share to Rank 1 Percentage
      Rank_1_Percentage = 100 * Rank_Share
    )
  
  # Run the Nemenyi Test
  nemenyi_result <- tsutils::nemenyi(
    loss_data,
    conf.level = conf.level,
    plottype = plottype
  )
  
  # Extracts the average ranks from the Nemenyi test and sorts them.
  mean_ranks <- sort(nemenyi_result$means)
  # Get the name of the top-ranked model (Eg. Oracle_GJRGARCH)
  best_model <- names(mean_ranks)[1]
  # Get the average rank value of the best model
  best_mean_rank <- mean_ranks[1]
  # Extracts the critical difference from the Nemenyi test result.
  critical_difference <- nemenyi_result$cd
  
  # Grouping Models Against the Best Model
  # Finds the models that are not significantly different from the best model
  not_different_from_best <- names(mean_ranks)[
    mean_ranks <= best_mean_rank + critical_difference
  ]
  # Models whose rank distance exceeds the Critical Difference are statistically significantly worse.
  significantly_worse <- setdiff(names(mean_ranks), not_different_from_best)
  
  # Detailed Model Rank Summary
  rank_summary <- tibble::tibble(
    # Returns the horizon that was tested
    Horizon = horizon_name,
    # Return the model name 
    Model = names(mean_ranks),
    # Return each model’s average rank
    Mean_Rank = as.numeric(mean_ranks),
    # Identify best model
    Best_Model = best_model,
    # Calculates how far each model’s average rank is from the best model’s average rank
    Rank_Difference_From_Best = as.numeric(mean_ranks - best_mean_rank),
    # Return the critical difference value from the Nemenyi test
    Critical_Difference = critical_difference,
    # Check whether each model is in the not_different_from_best group(Return TRUE/FALSE)
    Not_Significantly_Different_From_Best = names(mean_ranks) %in% not_different_from_best
  ) |>
    # Matches rows where the model names are the same
    dplyr::left_join(rank_one_summary, by = "Model") |>
    dplyr::mutate(
      # Modify column to replaces missing Rank_1_Count values with 0.
      Rank_1_Count = dplyr::coalesce(Rank_1_Count, 0L),
      # Modify column to replaces missing Rank_1_Percentage values with 0.
      Rank_1_Percentage = dplyr::coalesce(Rank_1_Percentage, 0)
    )
  
  # High-Level Horizon Summary
  summary <- tibble::tibble(
    # Returns the horizon that was tested
    Horizon = horizon_name,
    # Stores the number of forecast loss observations used in the test : counts the number of rows in the loss matrix
    N_Forecasts = nrow(loss_data),
    # Record the best performing model
    Best_Model = best_model,
    # Record the average rank value of the best model
    Best_Mean_Rank = as.numeric(best_mean_rank),
    # Return the critical difference value from the Nemenyi test
    Critical_Difference = critical_difference,
    # Counts the number of models that are not significantly different from the best model
    N_Not_Significantly_Different = length(not_different_from_best),
    # Convert the names of those models into one readable text string
    Models_Not_Significantly_Different_From_Best = paste(
      not_different_from_best,
      collapse = ", "
    ),
    # Models that significantly worse 
    Models_Significantly_Worse = ifelse(
      length(significantly_worse) == 0,
      "None",
      paste(significantly_worse, collapse = ", ")
    )
  )
  
  # Output List
  list(
    # Return the horizon that was tested
    Horizon = horizon_name,
    # Store the loss matrix used in the Nemenyi test
    Loss_Data = loss_data,
    # Stores the full raw output 
    Nemenyi_Result = nemenyi_result,
    # Stores the detailed model-level rank table (Eg. Mean_Rank, Best_Model, Rank_Difference_From_Best, Critical_Difference)
    Rank_Summary = rank_summary,
    # Stores the time-by-model rank table used to build the Nemenyi mean ranks
    Rank_Long = rank_long,
    # Stores how often each model receives each rank
    Rank_Distribution = rank_distribution,
    # Stores the names of models that are not significantly different from the best model
    Not_Different_From_Best = not_different_from_best,
    # Stores the compact one-row summary table (Horizon, N_Forecasts, Best_Model, Best_Mean_Rank, Critical_Difference, N_Not_Significantly_Different, Models_Not_Significantly_Different_From_Best, Models_Significantly_Worse)
    Summary = summary
  )
}

# Runs Nemenyi tests for ALL forecast horizons
## Input: vector of horizon, combined long format data (pinball loss for models, horizons, and time points.)
run_nemenyi_all_horizons <- function(horizons,
                                     loss_long,
                                     conf.level = 0.95,
                                     plottype = "none") {
  # Converts numeric horizon values into text horizon names
  horizon_names <- paste0("H", sub("^H", "", horizons))
  
  # Loop through each horizon in "horizon_names" and collect the output result into a single list named "nemenyi_results"
  nemenyi_results <- lapply(horizon_names, function(horizon_name) {
    run_nemenyi_horizon(horizon_name, loss_long, conf.level, plottype)
  })
  # nemenyi_results[[1]]:  Nemenyi result for H1
  
  # Assign horizon names to the list element - Become "nemenyi_results$H1"
  names(nemenyi_results) <- horizon_names
  
  # Combines Nemenyi summary tables from ALL horizons into one table
  not_different_summary <- dplyr::bind_rows(lapply(nemenyi_results, `[[`, "Summary"))
  # Combines Nemenyi rank summary tables from ALL horizons into one table
  rank_summary <- dplyr::bind_rows(lapply(nemenyi_results, `[[`, "Rank_Summary"))
  # Combines the time-by-model rank tables from ALL horizons
  rank_long <- dplyr::bind_rows(lapply(nemenyi_results, `[[`, "Rank_Long"))
  # Combines the rank distribution tables from ALL horizons
  rank_distribution <- dplyr::bind_rows(lapply(nemenyi_results, `[[`, "Rank_Distribution"))
  
  # Filtering Top Performers
  not_different_long <- rank_summary |>
    # Keep models that are statistically not significantly different than the best model
    dplyr::filter(Not_Significantly_Different_From_Best) |>
    # keeps selected columns for the final long table
    dplyr::select(Horizon, Model, Mean_Rank, Best_Model, Rank_Difference_From_Best)
  
  # creates a TRUE/FALSE matrix showing which models are statistically not significantly different from the best model for each horizon
  # not_different_long contains only models that are not significantly different from the best model
  not_different_matrix <- not_different_long |>
    # Keep horizon and model column
    dplyr::select(Horizon, Model) |>
    # Create a new column and set all value = TRUE 
    dplyr::mutate(Not_Different_From_Best = TRUE) |>
    tidyr::pivot_wider(
      # Each model has its own column 
      names_from = Model,
      # models that are not significantly different from the best get TRUE
      values_from = Not_Different_From_Best,
      # fills missing combinations with FALSE
      values_fill = FALSE
    )
  
  # Consolidated Output
  list(
    # returns the detailed Nemenyi result for each horizon
    Results = nemenyi_results,
    # returns the compact summary table for all horizons
    Not_Different_Summary = not_different_summary,
    # returns the long-format table of models that are not significantly different from the best
    Not_Different_Long = not_different_long,
    # returns a wide TRUE/FALSE matrix
    Not_Different_Matrix = not_different_matrix,
    # returns the full detailed rank table for all models and all horizons
    Rank_Summary = rank_summary,
    # returns one row per time-model-horizon rank
    Rank_Long = rank_long,
    # returns how often each model receives each rank
    Rank_Distribution = rank_distribution
  )
}

# Converts numbers into text strings with an explicit sign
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
  text |>
    str_replace_all("Oracle_GJRGARCH_Perturbed", "Perturbed") %>%
    str_replace_all("Oracle_GJRGARCH", "Oracle")
}
