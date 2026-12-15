# -----------------------------------------------------------------------------
# Script: 02_data_gen_prep.R
# Purpose: This script prepares the data by loading relevant coefficients,
#          calculating covariance matrices, defining true means for variables,
#          and preparing data for subsequent simulation steps.
# -----------------------------------------------------------------------------

# Load necessary libraries
library(tidyverse)

# Load mediator and outcome coefficients
load("simulation_study/dgm_params/dgm_coefs.RData")
betas <- med_coefs
thetas <- outcome_coefs

# Load and prepare the Riverside data
data("Riverside", package = "rmpw")

# Select and rename relevant columns in the Riverside dataset
Riverside <- Riverside |>
  dplyr::select(-emp_prior) |>
  rename(
    x_a = pqtrunc50,
    x_b = pqtrunc51,
    x_c = pqtrunc52,
    x_d = pqtrunc53,
    x_e = pqtrunc30,
    x_f = hispanic,
    x_g = pqtrunc49,
    x_h = nevmar,
    x_i = AFDC3660,
    x_j = pqtrunc25,
    x_k = nohsdip,
    x_l = AFDC0_Y1
  )

# Specify continuous variables for analysis
continuous_vars <- c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")

# Keep only the continuous variables
Riverside <- Riverside %>%
  dplyr::select(all_of(continuous_vars))

# Estimate covariance matrix for the continuous variables
cov_matrix <- cov(Riverside, use = "complete.obs")

# Save the covariance matrix for future use
save(cov_matrix, file = "simulation_study/dgm_params/cov_matrix.RData")

# Specify true continuous variables (subset)
continuous_vars <- c("x_a", "x_b", "x_c", "x_d")

# Prepare the covariance data frame for specific variables
cov_matrix <- cov_matrix[continuous_vars, continuous_vars]

covariances <- as_tibble(cov_matrix) %>%
  mutate(var_1 = continuous_vars) %>%
  gather(var_2, cov, x_a:x_d)

# Define a function to extract covariances between two variables
get_mean_int <- function(var_a, var_b) {
  covariances %>%
    filter(var_1 == var_a, var_2 == var_b) %>%
    pull(cov)
}

# Calculate covariances for interaction terms
x_a_b <- get_mean_int("x_a", "x_b")
x_c_d <- get_mean_int("x_c", "x_d")

# Define true means for continuous and dichotomized variables
true_means_all <- c(
  x_a = 0, # Standardized continuous variables
  x_b = 0,
  x_c = 0,
  x_d = 0,
  x_e = 0.5, # Mean of dichotomized variable
  x_g = 0.5,
  x_j = 0.5
)

# Add interaction and quadratic terms to true means
true_means_all <- c(
  true_means_all,
  x_a_b = x_a_b,
  x_c_d = x_c_d,
  x_a_2 = 1,
  x_b_2 = 1,
  x_c_2 = 1,
  x_d_2 = 1, # Quadratic terms
  x_a_trt = 0,
  x_b_trt = 0,
  x_c_trt = 0,
  x_d_trt = 0 # Treatment interaction terms
)

# Save the true means to an RData file
save(true_means_all, file = "simulation_study/dgm_params/true_means_all.RData")
