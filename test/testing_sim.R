library(tidyverse)

source("simulation_study/02_simulation_study/01_data_generation.R")
source("simulation_study/02_simulation_study/02_estimation_methods.R")
source("simulation_study/02_simulation_study/03_performance_criteria.R")
source("simulation_study/02_simulation_study/04_simulation_driver.R")


load("simulation_study/dgm_params/dgm_coefs.RData")
load("simulation_study/dgm_params/sigma_matrix.RData")
load("simulation_study/dgm_params/true_means_all.RData")



library(tictoc)
library(purrr)

system.time(
  results <-
    params[5, ] %>%
    mutate(res = pmap(., .f = run_sim)) %>%
    unnest(cols = res)
)



check_data_A <- generate_dat(n = 700,
                             true_means_full = true_means_all,
                             sigma_matrix = cov_matrix,
                             m_type = "continuous",
                             y_type = "continuous",
                             nie = 0,
                             nde = 0,
                             scenario = "A",
                             betas = med_coefs,
                             thetas = outcome_coefs)
