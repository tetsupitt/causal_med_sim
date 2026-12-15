library(tidyverse)

load("test/test_dat.RData")
source("02_estimation_methods.R")
source("03_performance_criteria.R")

table(dat$Y)

dat_bin_bin <- dat %>%
  mutate(Y = ifelse(Y > 0, 1, 0))

table(dat_bin_bin$Y)

dat_cont_cont <- dat %>%
  mutate(M = rnorm(nrow(.)))

dat_bin_cont <- dat

dat_cont_bin <- dat %>%
  mutate(M = dat_cont_cont$M,
         Y = dat_bin_bin$Y)

save(dat_bin_cont, dat_bin_bin, dat_cont_cont, dat_cont_bin, file = "test/all_test_data.RData")

check_res <- estimate_med(dat = dat, 
                          m_type = "binary",
                          y_type = "continuous")


check_res <- check_res %>%
  mutate(true_param = 0)
res <- calc_performance(check_res)

res$param

estimate_med(dat = dat_bin_cont, 
             m_type = "binary",
             y_type = "continuous",
             seed = 123)


estimate_med(dat = dat_bin_bin, 
             m_type = "binary",
             y_type = "binary",
             seed = 123)
