# -----------------------------------------------------------------------------
# Script: 01_data_generation.R
# Purpose: This script generates simulated datasets for continuous mediators
#          and outcomes under various scenarios (A, B, B_m, B_o, C, C_m, C_o, D, D_m or D_o). It supports
#          interaction terms, quadratic terms, and treatment interactions.
# -----------------------------------------------------------------------------

# Load necessary data
load("simulation_study/dgm_params/dgm_coefs.RData")
load("simulation_study/dgm_params/cov_matrix.RData")
load("simulation_study/dgm_params/true_means_all.RData")

# Define the function to generate data for continuous mediator and outcome
generate_dat <- function(
  true_means_full = true_means_all, # True means for all covariates
  n, # Sample size
  sigma_matrix = cov_matrix, # Covariance matrix for covariates
  m_type = "continuous", # Mediator type (only continuous for now)
  y_type = "continuous", # Outcome type (only continuous for now)
  nie, # Predefined NIE
  nde, # Predefined NDE
  scenario = "A", # Scenario type (A, B, B_m, B_o, C, C_m, C_o, D, D_m or D_o)
  betas = med_coefs, # Coefficients for the mediator model
  thetas = outcome_coefs # Coefficients for the outcome model
) {
  # Generate continuous covariates using the estimated means and covariance matrix
  continuous_covariates <- mvrnorm(n, mu = rep(0, 7), Sigma = sigma_matrix)
  colnames(continuous_covariates) <- colnames(cov_matrix)

  # Dichotomize the selected continuous covariates using median splits
  x_e <- ifelse(continuous_covariates[, "x_e"] > median(continuous_covariates[, "x_e"]), 1, 0)
  x_g <- ifelse(continuous_covariates[, "x_g"] > median(continuous_covariates[, "x_g"]), 1, 0)
  x_j <- ifelse(continuous_covariates[, "x_j"] > median(continuous_covariates[, "x_j"]), 1, 0)

  # Combine all covariates into a data frame
  dat <- as.data.frame(continuous_covariates[, 1:4]) %>%
    mutate(x_e = x_e, x_g = x_g, x_j = x_j)
  colnames(dat) <- c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")

  # Convert data to matrix
  design_matrix <- as.matrix(dat)

  # Generate binary treatment variable
  trt <- as.numeric(rbinom(n, 1, 0.5))

  # Continuous mediator and continuous outcome ------------------------------

  if (m_type == "continuous" & y_type == "continuous") {
    # Predefined coefficients
    beta_1 <- 0.05 # AG: Coefficient for treatment in the mediator model, reduced this from 0.1
    beta_0 <- betas$beta_0 # Intercept for mediator model
    beta_2 <- betas$beta_2 # Coefficients for covariates in mediator model

    theta_0 <- thetas$theta_0 # Intercept for outcome model
    theta_4 <- thetas$theta_4 # Coefficients for covariates in outcome model

    if (scenario == "A") { # only main effects

      true_means <- true_means_full[1:7]
      
    } else if (scenario == "B") { # 2 CxC interactions and 2 quadratic terms

      true_means <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_b", "x_c_d", "x_c_2", "x_d_2")]

      # Adjust beta and theta coefficients for interactions and quadratic terms
      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[1:4, 1]))
      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[1:4, 1]))

      # Add interaction and quadratic terms to the design matrix
      design_matrix <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_b = x_a * x_b,
          x_c_d = x_c * x_d,
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()
      
    } else if (scenario == "B_m") {
      
      true_means_m <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_b", "x_c_d", "x_c_2", "x_d_2")]
      true_means_o <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")]

      # Adjust beta and theta coefficients for interactions and quadratic terms
      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[1:4, 1]))
      theta_4 <- as.matrix(c(thetas$theta_4))

      design_matrix_m <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_b = x_a * x_b,
          x_c_d = x_c * x_d,
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()

      design_matrix <- as.matrix(dat)
      design_matrix_o <- design_matrix
      
    } else if (scenario == "B_o") {
      
      true_means_m <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")]
      true_means_o <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_b", "x_c_d", "x_c_2", "x_d_2")]

      # Adjust beta and theta coefficients for interactions and quadratic terms
      beta_2 <- as.matrix(c(betas$beta_2))
      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[1:4, 1]))

      design_matrix_o <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_b = x_a * x_b,
          x_c_d = x_c * x_d,
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()

      design_matrix <- as.matrix(dat)
      design_matrix_m <- design_matrix
      
    } else if (scenario == "C") {
      # Full complexity in both mediator and outcome models
      true_means <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_c_2", "x_d_2")]
      true_means_2 <- true_means_full[c("x_a_trt", "x_b_trt")]

      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[3:4, 1])) # Include quadratic terms
      beta_3 <- as.matrix(betas$beta_2[1:2, 1]) # TxC interaction terms
      beta_3[] <- -0.2 # AG: Increase txc coefficients as per Xu's recommendation

      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[3:4, 1])) # Include quadratic terms
      theta_5 <- as.matrix(thetas$theta_4[1:2, 1]) # AG: TxC interaction terms, didnt increase these since they are already above 0.1 in abs terms

      # Modify design matrices for mediator and outcome models
      design_matrix <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()

      design_matrix_2 <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_trt = x_a * trt,
          x_b_trt = x_b * trt
        ) %>%
        dplyr::select(x_a_trt, x_b_trt) %>%
        as.matrix()
      
    } else if (scenario == "C_m") { # 2 txc interactions and 2 quadratic terms\

      true_means_m <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_c_2", "x_d_2")]
      true_means_2_m <- true_means_full[c("x_a_trt", "x_b_trt")] # MJ  should this be true means m 2 ?
      
      true_means_o <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")]
      

      # Adjust beta and theta coefficients for interaction terms
      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[3:4, 1]))
      beta_3 <- as.matrix(betas$beta_2[1:2, 1]) # Coefs for txc terms
      beta_3[] <- -0.2 # AG: Sets all values in beta_3 to -0.2 so we increase them based on Xu's recomendation

      theta_4 <- as.matrix(c(thetas$theta_4)) # Main effects for outcome
      theta_5 <- matrix(0, nrow = 2, ncol = 1) # No txc interactions for outcome

      # Modify design matrices for mediator andżoutcome models
      design_matrix_m <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()

      design_matrix_2_m <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_trt = x_a * trt,
          x_b_trt = x_b * trt
        ) %>%
        dplyr::select(x_a_trt, x_b_trt) %>%
        as.matrix()

      design_matrix_o <- as.matrix(dat)
      
      
    } else if (scenario == "C_o") {
      
      # Complexity only in the outcome model
      true_means_o <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_c_2", "x_d_2")]
      true_means_2_o <- true_means_full[c("x_a_trt", "x_b_trt")] # MJ - same here the true means 2 is for the outcome
      
      true_means_m <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")]

      beta_2 <- betas$beta_2 # Main effects only for mediator
      beta_3 <- matrix(0, nrow = 2, ncol = 1) # No txc interactions for mediator # MJ do we need these?

      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[3:4, 1])) # Include quadratic terms for outcome
      theta_5 <- as.matrix(thetas$theta_4[1:2, 1]) # AG: TxC interaction terms, didnt increase these since they are already above 0.1 in abs terms

      # Modify design matrices for mediator and outcome models
      design_matrix_o <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()

      design_matrix_2_o <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_trt = x_a * trt,
          x_b_trt = x_b * trt
        ) %>%
        dplyr::select(x_a_trt, x_b_trt) %>%
        as.matrix()

      design_matrix_m <- as.matrix(dat)
      
    } else if (scenario == "D") { # 4 txc interactions and 4 quadratic terms

      true_means <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_2", "x_b_2", "x_c_2", "x_d_2")]
      true_means_2 <- true_means_full[c("x_a_trt", "x_b_trt", "x_c_trt", "x_d_trt")]

      # Adjust beta and theta coefficients for interactions and quadratic terms
      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[1:4, 1]))
      beta_3 <- as.matrix(betas$beta_2[1:4, 1]) # Coefs for txc terms
      beta_3[1:3] <- -0.2 # AG:Sets first 3 values in beta_3 to -0.2, since last term already above 0.1 in abs terms
      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[1:4, 1]))
      theta_5 <- as.matrix(thetas$theta_4[1:4, 1]) # Coefs for txc terms
      theta_5[c(1, 3)] <- -0.2 # AG: Sets first and third values in theta_5 to -0.2, since rest of the terms already above 0.1 in abs terms

      # Add quadratic and interaction terms
      design_matrix <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_2 = x_a^2,
          x_b_2 = x_b^2,
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()

      # Add txc interactions
      design_matrix_2 <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_trt = x_a * trt,
          x_b_trt = x_b * trt,
          x_c_trt = x_c * trt,
          x_d_trt = x_d * trt
        ) %>%
        dplyr::select(ends_with("_trt")) %>%
        as.matrix()
      
    } else if (scenario == "D_m") {
      
      # Complexity only in mediator model
      true_means_o <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")]
      true_means_m <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_2", "x_b_2", "x_c_2", "x_d_2")]
      true_means_2_m <- true_means_full[c("x_a_trt", "x_b_trt", "x_c_trt", "x_d_trt")]

      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[1:4, 1])) # Include quadratic terms
      beta_3 <- as.matrix(betas$beta_2[1:4, 1]) # TxC interaction terms
      beta_3[1:3] <- -0.2 # AG:Sets first 3 values in beta_3 to -0.2, since last term already above 0.1 in abs terms

      theta_4 <- as.matrix(c(thetas$theta_4)) # Main effects only for outcome
      theta_5 <- matrix(0, nrow = 4, ncol = 1) # No TxC interaction terms for outcome

      # Add quadratic and interaction terms
      design_matrix_m <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_2 = x_a^2,
          x_b_2 = x_b^2,
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()

      # Add txc interactions
      design_matrix_2_m <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_trt = x_a * trt,
          x_b_trt = x_b * trt,
          x_c_trt = x_c * trt,
          x_d_trt = x_d * trt
        ) %>%
        dplyr::select(ends_with("_trt")) %>%
        as.matrix()

      design_matrix_o <- as.matrix(dat)
      
    } else if (scenario == "D_o") {
      
      # Complexity only in outcome model
      true_means_o <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_2", "x_b_2", "x_c_2", "x_d_2")]
      true_means_2_o <- true_means_full[c("x_a_trt", "x_b_trt", "x_c_trt", "x_d_trt")]
      
      true_means_m <- true_means_full[c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j")]

      beta_2 <- as.matrix(c(betas$beta_2)) # Main effects only for mediator
      beta_3 <- matrix(0, nrow = 4, ncol = 1) # No TxC interaction terms for mediator

      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[1:4, 1])) # Include quadratic terms
      theta_5 <- as.matrix(thetas$theta_4[1:4, 1]) # TxC interaction terms
      theta_5[c(1, 3)] <- -0.2 # AG: Sets first and third values in theta_5 to -0.2, since rest of the terms already above 0.1 in abs terms

      # Add quadratic and interaction terms
      design_matrix_o <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_2 = x_a^2,
          x_b_2 = x_b^2,
          x_c_2 = x_c^2,
          x_d_2 = x_d^2
        ) %>%
        as.matrix()

      # Add txc interactions
      design_matrix_2_o <- design_matrix %>%
        as_tibble() %>%
        mutate(
          x_a_trt = x_a * trt,
          x_b_trt = x_b * trt,
          x_c_trt = x_c * trt,
          x_d_trt = x_d * trt
        ) %>%
        dplyr::select(ends_with("_trt")) %>%
        as.matrix()

      design_matrix_m <- as.matrix(dat)
      
    }

    # Scenario A/B: No txc interaction
    if (scenario %in% c("A", "B")) {
      
      theta_2 <- (3 * nie) / (4 * beta_1)
      theta_3 <- (1 / 3) * theta_2
      theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means)))
      E_beta2_c <- as.numeric(t(beta_2) %*% true_means) # AG: saving to test the function
      # Generate mediator and outcome
      M <- beta_0 + beta_1 * trt + design_matrix %*% beta_2 + rnorm(n)
      Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix %*% theta_4 + rnorm(n)

      full_design_matrix <- design_matrix
      
    } else if (scenario == "B_m") {
      
      # Scenario B_m: Interactions and quadratic terms only in the mediator model
      theta_2 <- (3 * nie) / (4 * beta_1)
      theta_3 <- (1 / 3) * theta_2
      theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means_m)))
      E_beta2_c <- as.numeric(t(beta_2) %*% true_means_m) # Save for testing

      # Generate mediator and outcome
      M <- beta_0 + beta_1 * trt + design_matrix_m %*% beta_2 + rnorm(n)
      Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix_o %*% theta_4 + rnorm(n)

      # MJ - i took out the removing of the duplicates and just used the m one
      full_design_matrix <- design_matrix_m
      
    
    } else if (scenario == "B_o") {
      
      # Scenario B_o: Interactions and quadratic terms only in the outcome model
      theta_2 <- (3 * nie) / (4 * beta_1)
      theta_3 <- (1 / 3) * theta_2
      theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means_m)))
      E_beta2_c <- as.numeric(t(beta_2) %*% true_means_m) # Save for testing

      # Generate mediator and outcome
      M <- beta_0 + beta_1 * trt + design_matrix_m %*% beta_2 + rnorm(n)
      Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix_o %*% theta_4 + rnorm(n)

      full_design_matrix <- design_matrix_o


      # Scenario C/D: With txc interactions
    } else if (scenario %in% c("C", "D")) {
      theta_2 <- as.numeric((3 * nie) / (4 * (beta_1 + (t(beta_3) %*% true_means_2))))
      theta_3 <- (1 / 3) * theta_2
      theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means)) - (t(theta_5) %*% true_means_2))
      E_beta3_c <- as.numeric(t(beta_3) %*% true_means_2) # AG: saving to test the function
      E_beta2_c <- as.numeric(t(beta_2) %*% true_means) # AG: saving to test the function
      E_theta5_c <- as.numeric(t(theta_5) %*% true_means_2) # AG: saving to test the function

      # Generate mediator and outcome with txc interactions
      M <- beta_0 + beta_1 * trt + design_matrix %*% beta_2 + design_matrix_2 %*% beta_3 + rnorm(n)
      Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix %*% theta_4 + design_matrix_2 %*% theta_5 + rnorm(n)

      full_design_matrix <- cbind(design_matrix, design_matrix_2)
      
    } else if (scenario %in% c("C_m", "D_m")) { #MJ can we combine Cm and Dm?
      
      theta_2 <- as.numeric((3 * nie) / (4 * (beta_1 + (t(beta_3) %*% true_means_2_m))))
      theta_3 <- (1 / 3) * theta_2
      theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means_m)) - (t(theta_5) %*% true_means_2_m))
      
      E_beta3_c <- as.numeric(t(beta_3) %*% true_means_2_m) # AG: saving to test the function
      E_beta2_c <- as.numeric(t(beta_2) %*% true_means_m) # AG: saving to test the function
      E_theta5_c <- as.numeric(t(theta_5) %*% true_means_2_m) # AG: saving to test the function

      # Full complexity for mediator, main effects for outcome
      M <- beta_0 + beta_1 * trt + design_matrix_m %*% beta_2 + design_matrix_2_m %*% beta_3 + rnorm(n)
      Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix_o %*% theta_4 + rnorm(n)
      # MJ I think the theta 5 is 0 here but can we just drop it so we are not using the design matrix 2 from moderator model here and just using design_matrix_o

      full_design_matrix <- cbind(design_matrix_m, design_matrix_2_m)

     
    } else if (scenario %in% c("C_o", "D_o")) {
      
      theta_2 <- as.numeric((3 * nie) / (4 * (beta_1 + (t(beta_3) %*% true_means_2_o))))
      theta_3 <- (1 / 3) * theta_2
      theta_1 <- as.numeric(nde - theta_3 * (beta_0 + (t(beta_2) %*% true_means_m)) - (t(theta_5) %*% true_means_2_o))
      E_beta3_c <- as.numeric(t(beta_3) %*% true_means_2_o) # AG: saving to test the function
      E_beta2_c <- as.numeric(t(beta_2) %*% true_means_m) # AG: saving to test the function
      E_theta5_c <- as.numeric(t(theta_5) %*% true_means_2_o) # AG: saving to test the function

      # Main effects for mediator, full complexity for outcome
      M <- beta_0 + beta_1 * trt + design_matrix_m %*% beta_2 + rnorm(n)
      Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix_o %*% theta_4 + design_matrix_2_o %*% theta_5 + rnorm(n)

      full_design_matrix <- cbind(design_matrix_o, design_matrix_2_o)

    }  

    # Final dataset creation
    dat <- full_design_matrix %>%
      as_tibble() %>%
      mutate(
        trt = trt,
        M = M[, 1],
        Y = Y[, 1]
      )

    dat$treatment <- as.factor(as.character(dat$trt))
  }

  return(dat)
}

# sigma_matrix <- cov_matrix
# betas <- med_coefs
# thetas <- outcome_coefs
# true_means_full <- true_means_all
# n <- 10000
# nie <- 0.04
# nde <- 0.16
#
# # NDE calculation no interactions
# nde_test <- theta_1 + theta_3 * (beta_0 + E_beta2_c)
# # NIE calculation no interactions
# nie_test <- (theta_2 + theta_3) * beta_1
#
# # NDE calculation with interactions
# nde_test <- theta_1 + theta_3 * (beta_0 + E_beta2_c) + E_theta5_c
# # NIE calculation with interactions
# nie_test <- (theta_2 + theta_3) * (beta_1 + E_beta3_c)
