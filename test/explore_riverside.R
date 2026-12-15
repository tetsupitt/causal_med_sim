library(tidyverse)
library(rmpw)

set.seed(01112024)
data("Riverside")

glimpse(Riverside)

example_dat <- Riverside %>%
  dplyr::select(-c(trunc_dep12sm2, emp, treat, emp_prior))


X_dat <- example_dat
glimpse(X_dat)


save(X_dat, file = "clean_data/X_dat.RData")

# create treatment variable assuming simple random sample 

example_dat <- 
  example_dat %>%
  mutate(trt = rbinom(n = nrow(.), size = 1, prob = 0.5))

table(example_dat$trt)

propensity_x <- c("emp_prior",
                 "pqtrunc50", "pqtrunc51", "pqtrunc52", "pqtrunc53", "pqtrunc30",
                 "hispanic", "pqtrunc49", "nevmar")

outcome_x <- c("emp_prior",
              "pqtrunc50", "pqtrunc51", "pqtrunc52", "pqtrunc53", "pqtrunc30",
              "hispanic", "pqtrunc49", "nevmar")


# generate the mediator and the outcome 

# can we write out the mediator and outcome
# and should we generate potential outcomes? estimate 

# rmpw analyses example ---------------------------------------------------



rmpw(data = Riverside, treatment = "treat", mediator = "emp",
     outcome = "trunc_dep12sm2", propensity_x = c("emp_prior",
                                                  "pqtrunc50", "pqtrunc51", "pqtrunc52", "pqtrunc53", "pqtrunc30",
                                                  "hispanic", "pqtrunc49", "nevmar"), outcome_x = c("emp_prior",
                                                                                                    "pqtrunc50", "pqtrunc51", "pqtrunc52", "pqtrunc53", "pqtrunc30",
                                                                                                    "hispanic", "pqtrunc49", "nevmar"), decomposition = 0)
