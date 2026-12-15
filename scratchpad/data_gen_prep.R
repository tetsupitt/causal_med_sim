library(tidyverse)
library(rmpw)

load("data/dgm_coefs.RData")

# i saved the beta like this to use with the equations
betas
thetas

betas$beta_2 <- betas$beta_2[1:7, ] # don't need to do this once the betas are correct
thetas$theta_4 <- thetas$theta_4[1:7, ]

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
    x_f = pqtrunc49,
    x_g = pqtrunc25,
  )

# Specify continuous and binary variables
continuous_vars <- c("x_a", "x_b", "x_c", "x_d", "x_e", "x_f", "x_g")
continuous_to_standardize <- c("x_a", "x_b", "x_c", "x_d")
continuous_to_dichotomize <- c("x_e", "x_f", "x_g")

# Standardize only the continuous variables
# MJ: why not standardize all of them?
Riverside <- Riverside %>%
  mutate(across(all_of(continuous_to_standardize), ~ scale(.) %>% as.vector()))

# Estimate means and covariance matrix for continuous variables
means_continuous <- rep(0, length(continuous_vars))
names(means_continuous) <- continuous_vars
sigma_matrix <- cov(Riverside[, continuous_vars], use = "complete.obs")

n <- 100000
nie <- .2
nde <- .1


# notes
# need to re-run the coef script so that the coefficients are correct


generate_dat <- function(n,
                         means_continuous,
                         sigma_matrix,
                         prob_binary = c(.5, .5, .5),
                         m_type,
                         y_type,
                         nie,
                         nde,
                         scenario, 
                         betas = betas,
                         thetas = thetas) {
  # Generate continuous covariates using the estimated means and covariance matrix
  continuous_covariates <- mvrnorm(n, mu = means_continuous, Sigma = sigma_matrix)
  colnames(continuous_covariates) <- continuous_vars

  # Dichotomize the selected continuous covariates using median splits
  x_e <- ifelse(continuous_covariates[, "x_e"] > median(continuous_covariates[, "x_e"]), 1, 0)
  x_f <- ifelse(continuous_covariates[, "x_f"] > median(continuous_covariates[, "x_f"]), 1, 0)
  x_g <- ifelse(continuous_covariates[, "x_g"] > median(continuous_covariates[, "x_g"]), 1, 0)

  # Combine all covariates into a data fram3
  dat <-  as.data.frame(continuous_covariates[, 1:4]) %>%
    mutate(x_e = x_e,
           x_f = x_f,
           x_g = x_g)

  names(dat) <- c("x_a", "x_b", "x_c", "x_d", "x_e", "x_f", "x_g")
  design_matrix <- as.matrix(dat)

  # Generate binary treatment variable
  trt <- as.numeric(rbinom(n, 1, 0.5))

  true_means <- c(means_continuous[1:4], prob_binary)

  # Continuous mediator and continuous outcome ------------------------------

  if (m_type == "continuous" & y_type == "continous") {
    
    # pre determined 
    
    beta_1 <- .1
    
    beta_0 <- betas$beta_0
    beta_2 <- betas$beta_2 # this will need to change based on scenario
    
    
    theta_0 <- thetas$theta_0
    theta_4 <- thetas$theta_4
    
    if(scenario == "B"){ # 2 CxC interactions...
      
      true_means <- c(true_means) # add the rest of the means for interactions
      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[1:4, 1])) # add the other coefs for beta_2
      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[1:4, 1])) # add the other coefs
      
      design_matrix <- design_matrix %>% # add the interaction terms and squared 
        as_tibble() %>%
        mutate(x_a_b = x_a * x_b,
               x_c_d = x_c * x_d,
               x_c_2 = x_c^2,
               x_d_2 = x_d^2) %>%
        as.matrix()
        
        
    } else if(scenario == "C"){ # 2 txc interactions and 2 quadratic
      
      # double check betas and thetas and 
      
      true_means <- true_means  # true means for the main and quadratic terms
      true_means_2 <- true_means # change this to true means of the txc interactions
      
      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[1:2, 1])) # coefs for main and quadratic terms
      beta_3 <-  as.matrix(betas$beta_2[1:2, 1])  # coefs for txc terms
      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[1:2, 1])) # coefs for main and quadratic terms
      theta_5 <- as.matrix(thetas$theta_4[1:2, 1])  # coefs for txc terms
      
      design_matrix <- design_matrix %>% # add the main effects and quadratic
        as_tibble() %>%
        mutate(x_c_2 = x_c^2,
               x_d_2 = x_d^2) %>%
        as.matrix()
      
      design_matrix_2 <- design_matrix %>% # add the t x c interactions
        as_tibble() %>%
        mutate(x_a_trt = x_a * trt,
               x_b_trt = x_b * trt) %>%
        dplyr::select(x_a_trt, x_b_trt) %>%
        as.matrix()
      
    } else if(scenario == "D"){ # 4 txc interactions and 4 quad
      
      true_means <- true_means # true means for the main and quadratic terms
      true_means_2 <- true_means # change this to true means of the txc interactions
      
      
      beta_2 <- as.matrix(c(betas$beta_2, betas$beta_2[1:4, 1])) # coefs for main and quadratic terms
      beta_3 <-  as.matrix(betas$beta_2[1:4, 1]) # coefs for txc terms
      theta_4 <- as.matrix(c(thetas$theta_4, thetas$theta_4[1:4, 1])) # coefs for main and quadratic terms
      theta_5 <- as.matrix(thetas$theta_4[1:4, 1])  # coefs for txc terms
      
      design_matrix <- design_matrix %>%. # add the main effects and quadratic
        as_tibble() %>%
        mutate(x_a_2 = x_a^2,
               x_b_2 = x_b^2,
               x_c_2 = x_c^2,
               x_d_2 = x_d^2) %>%
        as.matrix()
      
      design_matrix_2 <- design_matrix %>% # add the txc interactions
        as_tibble() %>%
        mutate(x_a_trt = x_a * trt,
               x_b_trt = x_b * trt,
               x_c_trt = x_c * trt,
               x_d_trt = x_d * trt) %>%
        select(ends_with("_trt")) %>%
        as.matrix()
      
      
    }
    
    
    if(scenario %in% c("A", "B")){ # no txc intercation
    
      theta_2 <- (3 * nie) / (4 * beta_1)
      theta_3 <- 1 / (3 * theta_2^2)
      theta_1 <- as.numeric(nde - theta_3 * (beta_0 + t(beta_2) %*% true_means))
  
  
      M <- beta_0 + beta_1 * trt + design_matrix %*% beta_2 + rnorm(n)
      Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix %*% theta_4 + rnorm(n)
    
    } else if(scenario %in% c("C", "D")){ # txc interactions
      
      theta_2 <- (3 * nie) / (4 * beta_1 + t(beta_3) %*% true_means_2)
      theta_3 <- 1 / (3 * theta_2 ^2 )
      theta_1 <- as.numeric(nde - theta_3 * (beta_0 + t(beta_2) %*% true_means) - (t(theta_5) %*% true_means_2))
      
      M <- beta_0 + beta_1 * trt + design_matrix %*% beta_2 + design_matrix_2 %*% beta_3 + rnorm(n)
      Y <- theta_0 + theta_1 * trt + theta_2 * M + theta_3 * trt * M + design_matrix %*% theta_4 + design_matrix_2 %*% theta_5 + rnorm(n)
      
    }

    dat <- design_matrix %>%
      as_tibble() %>%
      mutate(
        trt = trt,
        M = M[, 1],
        Y = Y[, 1]
      )
  }

  return(dat)
}
