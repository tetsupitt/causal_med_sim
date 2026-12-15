library(tidyverse)
library(mvtnorm)
library(rmpw)
library(tictoc)

source("simulation_study/02_simulation_study/01_data_generation.R")
source("simulation_study/02_simulation_study/02_estimation_methods.R")
source("simulation_study/02_simulation_study/03_performance_criteria.R")
source("simulation_study/02_simulation_study/04_simulation_driver.R")
load("simulation_study/dgm_params/dgm_coefs.RData")
load("simulation_study/dgm_params/sigma_matrix.RData")
load("simulation_study/dgm_params/true_means_all.RData")

tic()
check <- run_sim(iterations = 10, 
                 n = 500,
                 true_means_full = true_means_all,
                 sigma_matrix = cov_matrix,
                 m_type = "continuous",
                 y_type = "continuous",
                 nie = .1,
                 nde = .2,
                 scenario = "A",
                 betas = med_coefs,
                 thetas = outcome_coefs,
                 seed = 20240813)
toc()


check
