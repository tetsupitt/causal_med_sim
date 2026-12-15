library(MASS)
library(tidyverse)

load("simulation_study/dgm_params/dgm_coefs.RData")
load("simulation_study/dgm_params/cov_matrix.RData")
load("simulation_study/dgm_params/true_means_all.RData")


true_means_full = true_means_all # True means for all covariates
n = 1000 # Sample size
sigma_matrix = cov_matrix # Covariance matrix for covariates
m_type = "continuous" # Mediator type (only continuous for now)
y_type = "continuous" # Outcome type (only continuous for now)
nie = .1 # Predefined NIE
nde = .2# Predefined NDE
scenario = "A" # Scenario type (A B B_m B_o C C_m C_o D D_m or D_o)
betas = med_coefs # Coefficients for the mediator model
thetas = outcome_coefs



else if (scenario == "D_m") {
  # Full complexity in the mediator model, main effects in the outcome model
  theta_2 <- as.numeric((3 * nie) / (4 * (beta_1 + (t(beta_3) %*% true_means_2))))
  theta_3 <- (1 / 3) * theta_2
  theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means_m)) - (t(theta_5) %*% true_means_2))
  E_beta3_c <- as.numeric(t(beta_3) %*% true_means_2) # Save for testing
  E_beta2_c <- as.numeric(t(beta_2) %*% true_means_m) # Save for testing
  
  # Generate mediator and outcome
  M <- beta_0 + beta_1 * trt + design_matrix %*% beta_2 + design_matrix_2 %*% beta_3 + rnorm(n)
  Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix_o %*% theta_4 + design_matrix_2 %*% theta_5 + rnorm(n)
  
  full_design_matrix <- cbind(design_matrix, design_matrix_2, design_matrix_o)
  
  # Remove duplicate columns
  full_design_matrix <- full_design_matrix[, !duplicated(colnames(full_design_matrix))]
}


else if (scenario == "D_o") {
  # Main effects in the mediator model, full complexity in the outcome model
  theta_2 <- as.numeric((3 * nie) / (4 * (beta_1 + (t(beta_3) %*% true_means_2))))
  theta_3 <- (1 / 3) * theta_2
  theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means_m)) - (t(theta_5) %*% true_means_2))
  E_beta3_c <- as.numeric(t(beta_3) %*% true_means_2) # Save for testing
  E_beta2_c <- as.numeric(t(beta_2) %*% true_means_m) # Save for testing
  
  # Generate mediator and outcome
  M <- beta_0 + beta_1 * trt + design_matrix_m %*% beta_2 + design_matrix_2 %*% beta_3 + rnorm(n) #
  Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix %*% theta_4 + design_matrix_2 %*% theta_5 + rnorm(n)
  
  full_design_matrix <- cbind(design_matrix, design_matrix_2, design_matrix_m)
  
  # Remove duplicate columns
  full_design_matrix <- full_design_matrix[, !duplicated(colnames(full_design_matrix))]
}