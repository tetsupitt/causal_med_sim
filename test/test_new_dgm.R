library(tidyverse)
library(mvtnorm)
library(rmpw)
library(tictoc)

source("simulation_study/02_simulation_study/01_data_generation.R")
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

# scenario A --------------------------------------------------------------



check_data_A <- generate_dat(n = 100000,
                             true_means_full = true_means_all,
                             sigma_matrix = cov_matrix,
                             m_type = "continuous",
                             y_type = "continuous",
                             nie = .64,
                             nde = .16,
                             scenario = "A",
                             betas = med_coefs,
                             thetas = outcome_coefs)


head(check_data_A)
check_data_A$treatment <- as.factor(as.character(check_data_A$trt))

map(check_data_A, ~mean(.))

# tic()
# check_est <- estimate_med(dat = check_data_A)
# toc()


library(CMAverse)

reg_res <- cmest(
  data = check_data_A,
  model = "rb", # regression based
  outcome = "Y",
  exposure = "trt",
  mediator = "M",
  basec = c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j"),
  EMint = TRUE, # exposure mediator interaction yes
  mreg = list("linear"),
  yreg = "linear",
  astar = 0, # control value for exposure
  a = 1, # active value for exposure
  mval = list(1), # value for each mediator at which the variable is control - does it matter if it is continuous
  estimation = "paramfunc",
  inference = "bootstrap"
)

reg_res_clean <- data.frame(
  estimate = reg_res$effect.pe[c("pnde", "tnie")],
  se = reg_res$effect.se[c("pnde", "tnie")],
  ci_low = reg_res$effect.ci.low[c("pnde", "tnie")],
  ci_high = reg_res$effect.ci.high[c("pnde", "tnie")],
  pval = reg_res$effect.pval[c("pnde", "tnie")],
  param = c("Natural Direct Effect", "Natural Indirect Effect"),
  method = rep("Regression", 2))

# nie and nde are close!
reg_res_clean



# scenario B --------------------------------------------------------------



check_data_B <- generate_dat(n = 100000,
                             true_means_full = true_means_all,
                             sigma_matrix = cov_matrix,
                             m_type = "continuous",
                             y_type = "continuous",
                             nie = .1,
                             nde = .2,
                             scenario = "B",
                             betas = med_coefs,
                             thetas = outcome_coefs)


head(check_data_B)
map(check_data_B, ~mean(.))


reg_res <- cmest(
  data = check_data_B,
  model = "rb", # regression based
  outcome = "Y",
  exposure = "trt",
  mediator = "M",
  basec = c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_b", "x_c_d", "x_c_2", "x_d_2"),
  EMint = TRUE, # exposure mediator interaction yes
  mreg = list("linear"),
  yreg = "linear",
  astar = 0, # control value for exposure
  a = 1, # active value for exposure
  mval = list(1), # value for each mediator at which the variable is control - does it matter if it is continuous
  estimation = "paramfunc",
  inference = "bootstrap"
)

reg_res_clean <- data.frame(
  estimate = reg_res$effect.pe[c("pnde", "tnie")],
  se = reg_res$effect.se[c("pnde", "tnie")],
  ci_low = reg_res$effect.ci.low[c("pnde", "tnie")],
  ci_high = reg_res$effect.ci.high[c("pnde", "tnie")],
  pval = reg_res$effect.pval[c("pnde", "tnie")],
  param = c("Natural Direct Effect", "Natural Indirect Effect"),
  method = rep("Regression", 2))

# nie and nde are close!
reg_res_clean


# scenario C --------------------------------------------------------------




check_data_C <- generate_dat(n = 100000,
                             true_means_full = true_means_all,
                             sigma_matrix = cov_matrix,
                             m_type = "continuous",
                             y_type = "continuous",
                             nie = .1,
                             nde = .2,
                             scenario = "C",
                             betas = med_coefs,
                             thetas = outcome_coefs)

head(check_data_C)

reg_res <- cmest(
  data = check_data_C,
  model = "rb", # regression based
  outcome = "Y",
  exposure = "trt",
  mediator = "M",
  basec = c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_trt", "x_b_trt", "x_c_2", "x_d_2"),
  EMint = TRUE, # exposure mediator interaction yes
  mreg = list("linear"),
  yreg = "linear",
  astar = 0, # control value for exposure
  a = 1, # active value for exposure
  mval = list(1), # value for each mediator at which the variable is control - does it matter if it is continuous
  estimation = "paramfunc",
  inference = "bootstrap"
)

reg_res_clean <- data.frame(
  estimate = reg_res$effect.pe[c("pnde", "tnie")],
  se = reg_res$effect.se[c("pnde", "tnie")],
  ci_low = reg_res$effect.ci.low[c("pnde", "tnie")],
  ci_high = reg_res$effect.ci.high[c("pnde", "tnie")],
  pval = reg_res$effect.pval[c("pnde", "tnie")],
  param = c("Natural Direct Effect", "Natural Indirect Effect"),
  method = rep("Regression", 2))


reg_res_clean


# scenario D --------------------------------------------------------------


check_data_D <- generate_dat(n = 100000,
                             true_means_full = true_means_all,
                             sigma_matrix = cov_matrix,
                             m_type = "continuous",
                             y_type = "continuous",
                             nie = .1,
                             nde = .2,
                             scenario = "D",
                             betas = med_coefs,
                             thetas = outcome_coefs)


head(check_data_D)


reg_res <- cmest(
  data = check_data_D,
  model = "rb", # regression based
  outcome = "Y",
  exposure = "trt",
  mediator = "M",
  basec = c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j", "x_a_trt", "x_b_trt", "x_c_trt", "x_d_trt", "x_a_2", "x_b_2", "x_c_2", "x_d_2"),
  EMint = TRUE, # exposure mediator interaction yes
  mreg = list("linear"),
  yreg = "linear",
  astar = 0, # control value for exposure
  a = 1, # active value for exposure
  mval = list(1), # value for each mediator at which the variable is control - does it matter if it is continuous
  estimation = "paramfunc",
  inference = "bootstrap"
)

reg_res_clean <- data.frame(
  estimate = reg_res$effect.pe[c("pnde", "tnie")],
  se = reg_res$effect.se[c("pnde", "tnie")],
  ci_low = reg_res$effect.ci.low[c("pnde", "tnie")],
  ci_high = reg_res$effect.ci.high[c("pnde", "tnie")],
  pval = reg_res$effect.pval[c("pnde", "tnie")],
  param = c("Natural Direct Effect", "Natural Indirect Effect"),
  method = rep("Regression", 2))


reg_res_clean


# check the 0 0 scenario --------------------------------------------------

check_data_A <- generate_dat(n = 100000,
                             true_means_full = true_means_all,
                             sigma_matrix = cov_matrix,
                             m_type = "continuous",
                             y_type = "continuous",
                             nie = 0,
                             nde = 0,
                             scenario = "A",
                             betas = med_coefs,
                             thetas = outcome_coefs)
