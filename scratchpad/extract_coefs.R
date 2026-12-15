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

all_beta <- c(beta_1, beta_2, beta_3, beta_4, beta_5, beta_6, beta_7, beta_8, beta_9, beta_10, beta_11, beta_12)

beta_2 <- matrix(all_beta, ncol = 1)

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

all_theta <- c(delta_1, delta_2, delta_3, delta_4, delta_5, delta_6, delta_7, delta_8, delta_9, delta_10, delta_11, delta_12)

theta_4 <- matrix(all_theta, ncol = 1)
theta_0 <- delta_0

save(beta_0, beta_2, theta_0, theta_4, file = "data/coefs.RData")

# continuous mediator and continuous outcome ------------------------------

# no treatment by med interaction


