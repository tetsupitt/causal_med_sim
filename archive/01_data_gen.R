# Load necessary libraries
library(tidyverse)
library(MASS)
library(rmpw)

# Load coefficients
coeffs <- readRDS("sim_model_coefficients.rds")

# Define coefficients and intercepts for the mediator model (binary_mediator_model)
alpha_0 <- as.numeric(coeffs$binary_mediator_model["(Intercept)"])
alpha_1 <- as.numeric(coeffs$binary_mediator_model["x_a"])
alpha_2 <- as.numeric(coeffs$binary_mediator_model["x_b"])
alpha_3 <- as.numeric(coeffs$binary_mediator_model["x_c"])
alpha_4 <- as.numeric(coeffs$binary_mediator_model["x_d"])
alpha_5 <- as.numeric(coeffs$binary_mediator_model["x_e"])
alpha_6 <- as.numeric(coeffs$binary_mediator_model["x_f"])
alpha_7 <- as.numeric(coeffs$binary_mediator_model["x_g"])
alpha_8 <- as.numeric(coeffs$binary_mediator_model["x_h"])
alpha_9 <- as.numeric(coeffs$binary_mediator_model["x_i"])
alpha_10 <- as.numeric(coeffs$binary_mediator_model["x_j"])
alpha_11 <- as.numeric(coeffs$binary_mediator_model["x_k"])
alpha_12 <- as.numeric(coeffs$binary_mediator_model["x_l"])

# Define coefficients and intercepts for the continuous mediator model (continuous_mediator_model)
beta_0 <- as.numeric(coeffs$continuous_mediator_model["(Intercept)"])
beta_1 <- as.numeric(coeffs$continuous_mediator_model["x_a"])
beta_2 <- as.numeric(coeffs$continuous_mediator_model["x_b"])
beta_3 <- as.numeric(coeffs$continuous_mediator_model["x_c"])
beta_4 <- as.numeric(coeffs$continuous_mediator_model["x_d"])
beta_5 <- as.numeric(coeffs$continuous_mediator_model["x_e"])
beta_6 <- as.numeric(coeffs$continuous_mediator_model["x_f"])
beta_7 <- as.numeric(coeffs$continuous_mediator_model["x_g"])
beta_8 <- as.numeric(coeffs$continuous_mediator_model["x_h"])
beta_9 <- as.numeric(coeffs$continuous_mediator_model["x_i"])
beta_10 <- as.numeric(coeffs$continuous_mediator_model["x_j"])
beta_11 <- as.numeric(coeffs$continuous_mediator_model["x_k"])
beta_12 <- as.numeric(coeffs$continuous_mediator_model["x_l"])

# Define coefficients and intercepts for the binary outcome model (binary_outcome_model)
gamma_0 <- as.numeric(coeffs$binary_outcome_model["(Intercept)"])
gamma_1 <- as.numeric(coeffs$binary_outcome_model["x_a"])
gamma_2 <- as.numeric(coeffs$binary_outcome_model["x_b"])
gamma_3 <- as.numeric(coeffs$binary_outcome_model["x_c"])
gamma_4 <- as.numeric(coeffs$binary_outcome_model["x_d"])
gamma_5 <- as.numeric(coeffs$binary_outcome_model["x_e"])
gamma_6 <- as.numeric(coeffs$binary_outcome_model["x_f"])
gamma_7 <- as.numeric(coeffs$binary_outcome_model["x_g"])
gamma_8 <- as.numeric(coeffs$binary_outcome_model["x_h"])
gamma_9 <- as.numeric(coeffs$binary_outcome_model["x_i"])
gamma_10 <- as.numeric(coeffs$binary_outcome_model["x_j"])
gamma_11 <- as.numeric(coeffs$binary_outcome_model["x_k"])
gamma_12 <- as.numeric(coeffs$binary_outcome_model["x_l"])

# Define coefficients and intercepts for the continuous outcome model (continuous_outcome_model)
delta_0 <- as.numeric(coeffs$continuous_outcome_model["(Intercept)"])
delta_1 <- as.numeric(coeffs$continuous_outcome_model["x_a"])
delta_2 <- as.numeric(coeffs$continuous_outcome_model["x_b"])
delta_3 <- as.numeric(coeffs$continuous_outcome_model["x_c"])
delta_4 <- as.numeric(coeffs$continuous_outcome_model["x_d"])
delta_5 <- as.numeric(coeffs$continuous_outcome_model["x_e"])
delta_6 <- as.numeric(coeffs$continuous_outcome_model["x_f"])
delta_7 <- as.numeric(coeffs$continuous_outcome_model["x_g"])
delta_8 <- as.numeric(coeffs$continuous_outcome_model["x_h"])
delta_9 <- as.numeric(coeffs$continuous_outcome_model["x_i"])
delta_10 <- as.numeric(coeffs$continuous_outcome_model["x_j"])
delta_11 <- as.numeric(coeffs$continuous_outcome_model["x_k"])
delta_12 <- as.numeric(coeffs$continuous_outcome_model["x_l"])

generate_dat <- function(
  n = 1000, # Sample size
  m_type, # type of mediator - "binary" or "continuous"
  y_type, # type of outcome - "binary" or "continuous"
  TxM_interaction = TRUE, # Include treatment x mediator interaction
  functional_form_dev = "linear", # Specify the functional form: linear or with interactions/quadratic terms
  total_effect = 0.5, # Total treatment effect: no effect = 0, small = 0.2, medium = 0.5, large = 0.8
  TxM_effect = 0.1, # Treatment x Mediator interaction effect
  NIE,
  NDE
) {
  
  
  # MJ- can take out the Riverside data part outside of the function and just input the column means covariance matrix 
  # and the binary probabilities straight to this function
  
  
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

  # Specify continuous and binary variables
  continuous_vars <- c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")
  binary_vars <- c("x_f", "x_h", "x_i", "x_k", "x_l")

  # Standardize only the continuous variables
  Riverside <- Riverside %>%
    mutate(across(all_of(continuous_vars), ~ scale(.) %>% as.vector()))

  # Estimate means and covariance matrix for continuous variables
  means_continuous <- rep(0, length(continuous_vars))
  cov_matrix_continuous <- cov(Riverside[, continuous_vars], use = "complete.obs")

  # Estimate probabilities for binary variables
  prob_binary <- colMeans(Riverside[, binary_vars], na.rm = TRUE)

  # Generate continuous covariates using the estimated means and covariance matrix
  continuous_covariates <- mvrnorm(n, mu = means_continuous, Sigma = cov_matrix_continuous)
  colnames(continuous_covariates) <- continuous_vars

  # Dichotomize the continuous covariates using quantiles based on the binary variable probabilities
  x_f <- ifelse(continuous_covariates[, "x_a"] > qnorm(1 - prob_binary["x_f"]), 1, 0)
  x_h <- ifelse(continuous_covariates[, "x_b"] > qnorm(1 - prob_binary["x_h"]), 1, 0)
  x_i <- ifelse(continuous_covariates[, "x_c"] > qnorm(1 - prob_binary["x_i"]), 1, 0)
  x_k <- ifelse(continuous_covariates[, "x_d"] > qnorm(1 - prob_binary["x_k"]), 1, 0)
  x_l <- ifelse(continuous_covariates[, "x_e"] > qnorm(1 - prob_binary["x_l"]), 1, 0)

  # Combine all covariates into a data frame
  dat <- data.frame(continuous_covariates, x_f, x_h, x_i, x_k, x_l)

  # Generate binary treatment variable
  dat$trt <- rbinom(n, 1, 0.5)

  # Define error terms
  e_i_mediator <- rnorm(n, 0, 0.6)
  e_i_outcome <- rnorm(n, 0, 0.6)

  # Generate mediator based on m_type
  if (m_type == "continuous") {
    dat$M <- beta_0 + total_effect * dat$trt +
      beta_1 * dat$x_a + beta_2 * dat$x_b + beta_3 * dat$x_c + beta_4 * dat$x_d +
      beta_5 * dat$x_e + beta_6 * dat$x_f + beta_7 * dat$x_g + beta_8 * dat$x_h +
      beta_9 * dat$x_i + beta_10 * dat$x_j + beta_11 * dat$x_k + beta_12 * dat$x_l +
      e_i_mediator

    if (functional_form_dev != "linear") {
      # Add non-linear functional forms if applicable
      if (functional_form_dev == "2_TxC_interactions_2_quadratic") {
        dat$M <- dat$M + beta_1 * dat$trt * dat$x_a + beta_2 * dat$trt * dat$x_b + beta_3 * I(dat$x_c^2) + beta_4 * I(dat$x_d^2)
      } else if (functional_form_dev == "2_CxC_interactions_2_quadratic") {
        # changing here so quadratic is all continuous covariates
        dat$M <- dat$M + beta_1 * dat$x_a * dat$x_b + beta_2 * dat$x_c * dat$x_d + beta_3 * I(dat$x_e^2) + beta_4 * I(dat$x_g^2)
      } else if (functional_form_dev == "4_TxC_interactions_4_quadratic") {
        # changing here so quadratic is all continuous covariates
        dat$M <- dat$M + beta_1 * dat$trt * dat$x_a + beta_2 * dat$trt * dat$x_b + beta_3 * dat$trt * dat$x_c + beta_4 * dat$trt * dat$x_d +
          beta_5 * I(dat$x_e^2) + beta_6 * I(dat$x_g^2) + beta_7 * I(dat$x_j^2) + beta_8 * I(dat$x_a^2)
      }
    }
  } else if (m_type == "binary") {
    logit_M <- alpha_0 + total_effect * dat$trt +
      alpha_1 * dat$x_a + alpha_2 * dat$x_b + alpha_3 * dat$x_c + alpha_4 * dat$x_d +
      alpha_5 * dat$x_e + alpha_6 * dat$x_f + alpha_7 * dat$x_g + alpha_8 * dat$x_h +
      alpha_9 * dat$x_i + alpha_10 * dat$x_j + alpha_11 * dat$x_k + alpha_12 * dat$x_l

    if (functional_form_dev != "linear") {
      # Add non-linear functional forms if applicable
      if (functional_form_dev == "2_TxC_interactions_2_quadratic") {
        logit_M <- logit_M + alpha_1 * dat$trt * dat$x_a + alpha_2 * dat$trt * dat$x_b + alpha_3 * I(dat$x_c^2) + alpha_4 * I(dat$x_d^2)
      } else if (functional_form_dev == "2_CxC_interactions_2_quadratic") {
        logit_M <- logit_M + alpha_1 * dat$x_a * dat$x_b + alpha_2 * dat$x_c * dat$x_d + alpha_3 * I(dat$x_e^2) + alpha_4 * I(dat$x_g^2)
      } else if (functional_form_dev == "4_TxC_interactions_4_quadratic") {
        logit_M <- logit_M + alpha_1 * dat$trt * dat$x_a + alpha_2 * dat$trt * dat$x_b + alpha_3 * dat$trt * dat$x_c + alpha_4 * dat$trt * dat$x_d +
          alpha_5 * I(dat$x_e^2) + alpha_6 * I(dat$x_g^2) + alpha_7 * I(dat$x_j^2) + alpha_8 * I(dat$x_a^2)
      }
    }

    dat$M <- rbinom(n, 1, plogis(logit_M))
  }

  # Generate outcome based on y_type
  if (y_type == "continuous") {
    # MJ - double check with Xu if this is right in terms of adding NDE and NIE here
    dat$Y <- delta_0 + NDE * dat$trt + NIE * dat$M +
      delta_1 * dat$x_a + delta_2 * dat$x_b + delta_3 * dat$x_c + delta_4 * dat$x_d +
      delta_5 * dat$x_e + delta_6 * dat$x_f + delta_7 * dat$x_g + delta_8 * dat$x_h +
      delta_9 * dat$x_i + delta_10 * dat$x_j + delta_11 * dat$x_k + delta_12 * dat$x_l + e_i_outcome

    if (TxM_interaction) {
      dat$Y <- dat$Y + TxM_effect * dat$trt * dat$M
    }

    if (functional_form_dev != "linear") {
      # Add non-linear functional forms if applicable
      if (functional_form_dev == "2_TxC_interactions_2_quadratic") {
        dat$Y <- dat$Y + delta_1 * dat$trt * dat$x_a + delta_2 * dat$trt * dat$x_b + delta_3 * I(dat$x_c^2) + delta_4 * I(dat$x_d^2)
      } else if (functional_form_dev == "2_CxC_interactions_2_quadratic") {
        dat$Y <- dat$Y + delta_1 * dat$x_a * dat$x_b + delta_2 * dat$x_c * dat$x_d + delta_3 * I(dat$x_e^2) + delta_4 * I(dat$x_g^2)
      } else if (functional_form_dev == "4_TxC_interactions_4_quadratic") {
        dat$Y <- dat$Y + delta_1 * dat$trt * dat$x_a + delta_2 * dat$trt * dat$x_b + delta_3 * dat$trt * dat$x_c + delta_4 * dat$trt * dat$x_d +
          delta_5 * I(dat$x_e^2) + delta_6 * I(dat$x_g^2) + delta_7 * I(dat$x_j^2) + delta_8 * I(dat$x_a^2)
      }
    }
  } else if (y_type == "binary") {
    logit_Y <- gamma_0 + NDE * dat$trt + NIE * dat$M +
      gamma_1 * dat$x_a + gamma_2 * dat$x_b + gamma_3 * dat$x_c + gamma_4 * dat$x_d +
      gamma_5 * dat$x_e + gamma_6 * dat$x_f + gamma_7 * dat$x_g + gamma_8 * dat$x_h +
      gamma_9 * dat$x_i + gamma_10 * dat$x_j + gamma_11 * dat$x_k + gamma_12 * dat$x_l

    if (TxM_interaction) {
      logit_Y <- logit_Y + TxM_effect * dat$trt * dat$M
    }

    if (functional_form_dev != "linear") {
      # Add non-linear functional forms if applicable
      if (functional_form_dev == "2_TxC_interactions_2_quadratic") {
        logit_Y <- logit_Y + gamma_1 * dat$trt * dat$x_a + gamma_2 * dat$trt * dat$x_b + gamma_3 * I(dat$x_c^2) + gamma_4 * I(dat$x_d^2)
      } else if (functional_form_dev == "2_CxC_interactions_2_quadratic") {
        logit_Y <- logit_Y + gamma_1 * dat$x_a * dat$x_b + gamma_2 * dat$x_c * dat$x_d + gamma_3 * I(dat$x_e^2) + gamma_4 * I(dat$x_g^2)
      } else if (functional_form_dev == "4_TxC_interactions_4_quadratic") {
        logit_Y <- logit_Y + gamma_1 * dat$trt * dat$x_a + gamma_2 * dat$trt * dat$x_b + gamma_3 * dat$trt * dat$x_c + gamma_4 * dat$trt * dat$x_d +
          gamma_5 * I(dat$x_e^2) + gamma_6 * I(dat$x_g^2) + gamma_7 * I(dat$x_j^2) + gamma_8 * I(dat$x_a^2)
      }
    }

    dat$Y <- rbinom(n, 1, plogis(logit_Y))
  }

  return(dat)
}
