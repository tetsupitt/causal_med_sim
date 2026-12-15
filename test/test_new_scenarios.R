library(tidyverse)
library(mvtnorm)
library(rmpw)
library(tictoc)

source("simulation_study/02_simulation_study/01_data_generation_new.R")
source("simulation_study/02_simulation_study/02_estimation_methods.R")
load("simulation_study/dgm_params/dgm_coefs.RData")
load("simulation_study/dgm_params/sigma_matrix.RData")
load("simulation_study/dgm_params/true_means_all.RData")


check_data_B_m <- generate_dat(n = 1000,
                               true_means_full = true_means_all,
                               sigma_matrix = cov_matrix,
                               m_type = "continuous",
                               y_type = "continuous",
                               nie = .64,
                               nde = .16,
                               scenario = "B_m",
                               betas = med_coefs,
                               thetas = outcome_coefs)

head(check_data_B_m)


check_data_B_o <- generate_dat(n = 1000,
                               true_means_full = true_means_all,
                               sigma_matrix = cov_matrix,
                               m_type = "continuous",
                               y_type = "continuous",
                               nie = .64,
                               nde = .16,
                               scenario = "B_o",
                               betas = med_coefs,
                               thetas = outcome_coefs)

head(check_data_B_o)



check_data_C_m <- generate_dat(n = 1000,
                               true_means_full = true_means_all,
                               sigma_matrix = cov_matrix,
                               m_type = "continuous",
                               y_type = "continuous",
                               nie = .64,
                               nde = .16,
                               scenario = "C_m",
                               betas = med_coefs,
                               thetas = outcome_coefs)

head(check_data_C_m)


check_data_C_o <- generate_dat(n = 1000,
                               true_means_full = true_means_all,
                               sigma_matrix = cov_matrix,
                               m_type = "continuous",
                               y_type = "continuous",
                               nie = .64,
                               nde = .16,
                               scenario = "C_o",
                               betas = med_coefs,
                               thetas = outcome_coefs)

head(check_data_C_o)





check_data_D_m <- generate_dat(n = 1000,
                               true_means_full = true_means_all,
                               sigma_matrix = cov_matrix,
                               m_type = "continuous",
                               y_type = "continuous",
                               nie = .64,
                               nde = .16,
                               scenario = "D_m",
                               betas = med_coefs,
                               thetas = outcome_coefs)

head(check_data_D_m)



check_data_D_o <- generate_dat(n = 1000,
                               true_means_full = true_means_all,
                               sigma_matrix = cov_matrix,
                               m_type = "continuous",
                               y_type = "continuous",
                               nie = .64,
                               nde = .16,
                               scenario = "D_o",
                               betas = med_coefs,
                               thetas = outcome_coefs)

head(check_data_D_o)
