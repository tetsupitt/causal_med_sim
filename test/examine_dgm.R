library(MASS)
library(tidyverse)

load("simulation_study/dgm_params/dgm_coefs.RData")
load("simulation_study/dgm_params/cov_matrix.RData")
load("simulation_study/dgm_params/true_means_all.RData")


true_means_full <- true_means_all
true_means_full


nie <- .1
nde <- .4 

n <- 100000
sigma_matrix <- cov_matrix

betas <- med_coefs
thetas <- outcome_coefs


# Predefined coefficients
beta_1 <- 0.1 # Coefficient for treatment in the mediator model
beta_0 <- betas$beta_0 # Intercept for mediator model
beta_2 <- betas$beta_2 # Coefficients for covariates in mediator model

theta_0 <- thetas$theta_0 # Intercept for outcome model
theta_4 <- thetas$theta_4


true_means <- true_means_full[1:7]



theta_2 <- (3 * nie) / (4 * beta_1)
theta_3 <- (1 / 3) * theta_2^2
theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means)))
E_beta2_c <- as.numeric(t(beta_2) %*% true_means) # AG: saving to test the function
# Generate mediator and outcome
M <- beta_0 + beta_1 * trt + design_matrix %*% beta_2 + rnorm(n)
Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix %*% theta_4 + rnorm(n)