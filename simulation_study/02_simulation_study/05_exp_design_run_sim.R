# -----------------------------------------------------------------------------
# Script: 05_exp_design_run_sim.R
# Purpose: This is the main script to run the entire simulation study. It
#          defines the experimental design, generates parameter combinations,
#          and runs the simulations either serially or in parallel. This script
#          integrates all the supporting files and saves the final results.
# -----------------------------------------------------------------------------

# Load necessary libraries
library(tidyverse)
library(rmpw)
# library(styler)
library(mvtnorm)
library(tictoc)
library(simhelpers)
library(future)
library(furrr)
library(mediation)
# Set default code style for {styler} functions (optional)
# grkstyle::use_grk_style()

# set working directory
# setwd("/home/tey15/causal_med_sim")

# Load required scripts
source("simulation_study/02_simulation_study/01_data_generation_new.R") # testing new data gen function
source("simulation_study/02_simulation_study/02_estimation_methods.R")
source("simulation_study/02_simulation_study/03_performance_criteria.R")
source("simulation_study/02_simulation_study/04_simulation_driver.R")

# Load parameter data
load("simulation_study/dgm_params/dgm_coefs.RData")
load("simulation_study/dgm_params/sigma_matrix.RData")
load("simulation_study/dgm_params/true_means_all.RData")

# -------------------------------------
# Experimental Design Setup
# -------------------------------------
set.seed(20241016) # Ensure reproducibility

# Define simulation design factors
design_factors <- list(
  n = c(1000), # Sample sizes AG: changed to just 1,000 and removed 500 since we had added so many scenario conditions
  m_type = c("continuous"), # Mediator types
  y_type = c("continuous"), # Outcome types
  nie = c(0, .04, .16, .10, .40, .64), # Natural Indirect Effect (NIE)
  nde = c(0, .04, .16, .1, .40, .64), # Natural Direct Effect (NDE)
  scenario = c("A", "B", "B_m", "B_o", "C", "C_m", "C_o", "D", "D_m", "D_o") # Scenarios with varying complexity
)

# Generate all combinations of design factors
params_all <- do.call(expand_grid, design_factors) %>%
  mutate(
    iterations = 1000, # Adjust iterations as needed (e.g., 1000 for full run, 10 for testing on server)
    seed = round(runif(1) * 2^30) + 1:n()
  )

# Filter out invalid parameter combinations
params <- params_all %>%
  mutate(total_effect = nie + nde) %>%
  filter(total_effect %in% c(0, .2, .5, .8)) %>%
  filter(!(nie > 0 & nie == nde)) %>%
  dplyr::select(-total_effect)

# Check parameter combinations
lengths(design_factors)
nrow(params)
head(params)

# --------------------------------------------------------
# Run simulations in serial - purrr workflow
# --------------------------------------------------------

# system.time(
#   results <- params %>%
#     mutate(res = pmap(., .f = run_sim)) %>%
#     unnest(cols = res)
# )

# --------------------------------------------------------
# Run Simulations in Parallel  - future + furrr workflow
# --------------------------------------------------------

plan(multisession, workers = I(45)) # Use multiple sessions for parallel execution
tic() # Start timer

# Run simulations in parallel using future_pmap()
results <- params %>%
  mutate(res = future_pmap(., .f = run_sim)) %>%
  unnest(cols = res)

toc() # Stop timer

# --------------------------------------------------------
# Save Results and Session Information
# --------------------------------------------------------

# Store session info and save the results
session_info <- sessionInfo()
run_date <- date()

save(
  params,
  results,
  session_info,
  run_date,
  file = "simulation_study/test_results/simulation_results_batch_all_conditions_Pitt1000_updated_run.Rdata"
)
