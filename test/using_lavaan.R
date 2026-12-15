
library(lavaan)

load("test/dat.RData")

model <- ' # Outcome Model: y is predicted by x and m
             Y ~ c*trt + b*M + X_1 + X_2 + X_3
           # Mediator Model: m is predicted by x
             M ~ a*trt + X_1 + X_2 + X_3
           
           # Define parameters  
           # indirect effect (a*b)
             ab := a*b
           # total effect
             total := c + (a*b)
         '
system.time(fit <- sem(model, data = dat, se = "bootstrap", bootstrap = 399))
summary(fit)
parameterestimates(fit)

l_y <- lm(Y ~ trt, data = dat)
l_y
l_m <- lm(M ~ trt, data = dat)
l_m
l_y_m <- lm(Y ~ trt + M, data = dat) # direct effect is coef on treatment 
l_y_m

# indirect is treatment from second X mediator from third

delta <- coef(l_y)["trt"]
alpha <- coef(l_m)["trt"]
theta <- coef(l_y_m)["trt"]
beta <- coef(l_y_m)["M"]

alpha * beta
delta - theta


fit_reg <- function(dat){
  
  
  l_y <- lm(Y ~ trt, data = dat)
  l_m <- lm(M ~ trt, data = dat)
  l_y_m <- lm(Y ~ trt + M, data = dat)
  
  delta <- coef(l_y)["trt"]
  alpha <- coef(l_m)["trt"]
  theta <- coef(l_y_m)["trt"]
  beta <- coef(l_y_m)["M"]
  
  alpha * beta
  
}


R <- 399
boots <- map_dbl(1:R, ~ {
  
  new_dat <- dat %>%
    sample_frac(size = 1, replace = TRUE)
  
  fit_reg(new_dat)
  
})
boots

sd(boots)

quantile(boots, c(.025, .975))
