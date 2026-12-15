library(tidyverse)

source("01_data_gen.R")
source("02_estimation_methods.R")
source("03_performance_criteria.R")
source("04_simulation_driver.R")


check <- run_sim(iterations = 2, 
                 n = 500,
                 m_type = "binary",
                 y_type = "continuous",
                 TxM_interaction = TRUE,
                 functional_form_dev = "2_TxC_interactions_2_quadratic",
                 total_effect = .5,
                 TxM_effect = .1,
                 mostly_NDE = TRUE,
                 mostly_NIE = FALSE,
                 seed = 20240813)

check


data <- generate_dat(n = 100000,
                     m_type = "binary",
                     y_type = "continuous",
                     TxM_interaction = FALSE,
                     functional_form_dev = "linear",
                     total_effect = .5,
                     TxM_effect = .1,
                     mostly_NDE = TRUE,
                     mostly_NIE = FALSE,
                     NIE = 0.4,
                     NDE = 0.1)


data %>%
  ggplot(aes(x = Y)) + 
  geom_density()

# trying to see if the dgm is correct

trad_res <- cmest(data = data,
                  model = "rb", # regression based
                  outcome = "Y", 
                  exposure = "trt", 
                  mediator = "M", 
                  basec = c("x_a", "x_b", "x_c", "x_d", "x_e", "x_f", "x_g", "x_h", "x_i", "x_j", "x_k", "x_l"), 
                  EMint = FALSE, # no exposure mediator interaction 
                  mreg = list("logistic"), 
                  yreg = "linear", 
                  astar = 0, # control value for exposure 
                  a = 1, # active value for exposure 
                  mval = list(1), # value for each mediator at which the variable is control - does it matter if it is continuous
                  estimation = "paramfunc", 
                  inference = "bootstrap") 


trad_res$effect.pe[c("pnde", "tnie")]



l_y <- lm(Y ~ trt + x_a + x_b + x_c + x_d + x_e + x_f + x_g + x_h + x_i + x_j + x_k + x_l, data = data)
l_y
l_m <- lm(M ~ trt + x_a + x_b + x_c + x_d + x_e + x_f + x_g + x_h + x_i + x_j + x_k + x_l, data = data)
l_m
l_y_m <- lm(Y ~ trt + M + x_a + x_b + x_c + x_d + x_e + x_f + x_g + x_h + x_i + x_j + x_k + x_l, data = data) # direct effect is coef on treatment 
l_y_m

# indirect is treatment from second X mediator from third

delta <- coef(l_y)["trt"]
alpha <- coef(l_m)["trt"]
theta <- coef(l_y_m)["trt"]
beta <- coef(l_y_m)["M"]

# indirect effect not 
alpha * beta
delta - theta

# direct effect - correct
theta
