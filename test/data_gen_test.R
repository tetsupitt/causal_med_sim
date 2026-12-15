library(tidyverse)

source("01_data_gen.R")

# Test the data-generating model - How can you verify that it is correct?

n <- 500

m_coefs <- matrix(c(.1, 0.8, -0.25, 0.6, -0.4, -0.8, .2, .3, .4, .5, .2, .3, .4, .5))
m_formula <- as.formula("Y ~ trt +  X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12")

# just placeholder values for now wil change the coefs and all for the actual sim
y_coefs <- matrix(c(.01, 0.8, 0.4, -0.25, 0.6, -0.4, -0.8, .2, .3, .4, .5, .2, .3, .4, .5))
y_formula <- as.formula("Y ~ trt + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12")


set.seed(16012024)

example_dat <- generate_dat(n = 500,
                            m_type = "binary",
                            m_coefs = matrix(c(.01, 0.8, -0.25, 0.6, -0.4, -0.8, .2, .3, .4, .5, .2, .3, .4, .5)),
                            m_formula = as.formula("Y ~ trt + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12"),
                            y_type = "continous",
                            y_coefs =  matrix(c(.01, 0.8, 0.4, -0.25, 0.6, -0.4, -0.8, .2, .3, .4, .5, .2, .3, .4, .5)),
                            y_formula = as.formula("Y ~ trt + M + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12"))

dat <- example_dat 
save(dat, file = "test/dat.RData")

glimpse(example_dat)

table(example_dat$trt)
table(example_dat$M)

example_dat %>%
  group_by(trt, M) %>%
  count()

ggplot(example_dat %>% mutate(trt = as.character(trt)), aes(x = Y, fill = trt)) +
  geom_density(alpha = .2) +
  theme_bw()


# different scenarios -----------------------------------------------------


# Scenario A - linear no interactions
m_formula <- Y ~ trt + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12
y_formula <- Y ~ trt + M + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12


# Scenario B - all covariates linear and there is treatment by mediator interaction 
m_formula <- Y ~ trt + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12
y_formula <- Y ~ trt + M + trt:M + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12


# Scenario C - high functional form deviance treatment by covariate interactions and quadratic for X1 to X5
m_formula <- Y ~ trt * (X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12) + I(X_1^2) + I(X_2^2) + I(X_3^2) + I(X_4^2) + I(X_5^2)
y_formula <- Y ~ trt * (M + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12) + I(X_1^2) + I(X_2^2) + I(X_3^2) + I(X_4^2) + I(X_5^2)




m_X <- model.matrix(m_formula, example_dat)
y_X <- model.matrix(y_formula, example_dat)

