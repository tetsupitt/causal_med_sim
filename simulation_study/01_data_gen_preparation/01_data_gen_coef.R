# -----------------------------------------------------------------------------
# Script: 01_data_gen_coef.R
# Purpose: This script prepares the 'Riverside' dataset, transforms key variables,
#          and fits regression models to generate coefficients for use in the
#          simulation.
# -----------------------------------------------------------------------------

# Load required libraries
library(tidyverse)
library(rmpw)

# Load the 'Riverside" data
data("Riverside")

# Set seed for reproducibility
set.seed(123) # Ensures consistent results across runs

# Select and rename relevant columns in the Riverside dataset
Riverside <- Riverside |>
  dplyr::select(-emp_prior) |>
  rename(
    x_a = pqtrunc50,
    x_b = pqtrunc51,
    x_c = pqtrunc52,
    x_d = pqtrunc53,
    x_e = pqtrunc30, # Binary variable (to be dichotomized)
    x_f = hispanic,
    x_g = pqtrunc49, # To be dichotomized
    x_h = nevmar,
    x_i = AFDC3660,
    x_j = pqtrunc25, # To be dichotomized
    x_k = nohsdip,
    x_l = AFDC0_Y1
  )

# Specify continuous and binary variables
continuous_vars <- c("x_a", "x_b", "x_c", "x_d", "trunc_dep12sm2")
binary_vars <- c("x_e", "x_g", "x_j", "emp", "treat")

# Keep only relevant variables for simulation
Riverside <- Riverside %>%
  keep(names(.) %in% c(continuous_vars, binary_vars))

# Dichotomize selected continuous covariates using median splits
Riverside <- Riverside %>%
  mutate(
    x_e = if_else(x_e > median(x_e, na.rm = TRUE), 1, 0),
    x_g = if_else(x_g > median(x_g, na.rm = TRUE), 1, 0),
    x_j = if_else(x_j > median(x_j, na.rm = TRUE), 1, 0)
  )

# Standardize continuous variables
Riverside <- Riverside |>
  mutate(across(all_of(continuous_vars), ~ scale(.) %>% as.vector()))

# Fit logistic regression model for the binary mediator
binary_mediator_model <- glm(
  emp ~ . + treat,
  data = Riverside |> dplyr::select(-trunc_dep12sm2),
  family = binomial()
)
binary_mediator_coefs <- round(coef(binary_mediator_model), 2)

# Fit linear regression model for the continuous outcome
continuous_outcome_model <- glm(
  trunc_dep12sm2 ~ . + treat,
  data = Riverside |> dplyr::select(-emp)
)
continuous_outcome_coefs <- round(coef(continuous_outcome_model), 2)

# Simulate a continuous mediator using predictors and coefficients
X <- cbind(1, as.matrix(Riverside |> dplyr::select(-emp, -trunc_dep12sm2)))
continuous_mediator <- X %*% as.numeric(binary_mediator_coefs) + rnorm(nrow(X))
Riverside <- Riverside |> mutate(continuous_mediator = as.vector(continuous_mediator))

# Fit linear regression model for the simulated continuous mediator
continuous_mediator_model <- glm(
  continuous_mediator ~ . + treat,
  data = Riverside |> dplyr::select(-trunc_dep12sm2, -emp)
)
continuous_mediator_coefs <- round(coef(continuous_mediator_model), 2)

# Dichotomize the continuous outcome based on a threshold of 0
binary_outcome <- ifelse(Riverside$trunc_dep12sm2 > 0, 1, 0)
Riverside <- Riverside |> mutate(binary_outcome = as.vector(binary_outcome))

# Fit logistic regression model for the binary outcome
binary_outcome_model <- glm(
  binary_outcome ~ . + treat,
  data = Riverside |> dplyr::select(-emp, -trunc_dep12sm2, -continuous_mediator),
  family = binomial()
)
binary_outcome_coefs <- round(coef(binary_outcome_model), 2)

# Save model coefficients to an RDS file for later use
final_coefficients <- list(
  binary_mediator_model = binary_mediator_coefs,
  continuous_outcome_model = continuous_outcome_coefs,
  continuous_mediator_model = continuous_mediator_coefs,
  binary_outcome_model = binary_outcome_coefs
)
saveRDS(final_coefficients, file = "simulation_study/dgm_params/sim_model_coefficients.rds")

# Load coefficients and extract relevant beta and theta parameters
sim_coefs <- readRDS("simulation_study/dgm_params/sim_model_coefficients.rds")

betas <- sim_coefs$continuous_mediator_model
beta_0 <- as.numeric(betas[1])
beta_2 <- as.matrix(betas[3:9], ncol = 1)

thetas <- sim_coefs$continuous_outcome_model
theta_0 <- as.numeric(thetas[1])
theta_4 <- as.matrix(thetas[3:9], ncol = 1)

# Save beta and theta parameters to an RData file for use in data generation
med_coefs <- list(beta_0 = beta_0, beta_2 = beta_2)
outcome_coefs <- list(theta_0 = theta_0, theta_4 = theta_4)

save(med_coefs, outcome_coefs, file = "simulation_study/dgm_params/dgm_coefs.RData")
