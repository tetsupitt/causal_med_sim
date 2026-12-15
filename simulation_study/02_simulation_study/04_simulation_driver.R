# -----------------------------------------------------------------------------
# Script: 04_simulation_driver.R
# Purpose: This script defines the `run_sim()` function, which drives the
#          simulation by generating data, estimating mediation effects, and
#          calculating performance metrics across multiple iterations.
# Inputs: Number of iterations, sample size, parameters for data generation
# Outputs: Data frame with performance metrics across iterations
# -----------------------------------------------------------------------------

# Define the simulation driver function
run_sim <- function(
  iterations, # Number of simulation iterations
  n = 1000, # Sample size for each iteration
  true_means_full = true_means_all, # True means for covariates
  sigma_matrix = cov_matrix, # Covariance matrix for covariates
  m_type = "continuous", # Mediator type (binary or continuous)
  y_type = "continuous", # Outcome type (binary or continuous)
  nie = 0.1, # Natural Indirect Effect (NIE)
  nde = 0.2, # Natural Direct Effect (NDE)
  scenario = "A", # Scenario type (A, B, C, or D)
  betas = med_coefs, # Coefficients for the mediator model
  thetas = outcome_coefs, # Coefficients for the outcome model
  seed = NULL # Seed for reproducibility
) {
  # Set seed if provided
  if (!is.null(seed)) set.seed(seed)


  # Define the true parameters for NDE and NIE
  true_params <- data.frame(
    param = c("Natural Direct Effect", "Natural Indirect Effect"),
    true_param = c(nde, nie)
  )


  # Run the simulation for the specified number of iterations
  results <-
    purrr::map_dfr(1:iterations, ~ {
      # Generate data for each iteration
      dat <- generate_dat(
        n = n,
        true_means_full = true_means_full,
        sigma_matrix = sigma_matrix,
        m_type = m_type,
        y_type = y_type,
        nie = nie,
        nde = nde,
        scenario = scenario,
        betas = betas,
        thetas = thetas
      )

      # Estimate mediation effects using various methods
      estimate_med(
        dat = dat,
        m_type = m_type,
        y_type = y_type
      )
    }) %>%
    dplyr::bind_rows()

  # Merge results with true parameters and calculate performance metrics
  results %>%
    merge(true_params) %>%
    calc_performance()
}
