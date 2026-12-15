library(medflex)
library(rmpw)
library(tidyverse)

# Running medflex with Riverside data -------------------------------------

data(Riverside)
medFit <- glm(emp ~ factor(treat) + emp_prior + pqtrunc50+pqtrunc51+pqtrunc52+pqtrunc53+pqtrunc30+hispanic+pqtrunc49+nevmar+AFDC3660+pqtrunc25+nohsdip, family = binomial("logit"), data = Riverside)
expData <-neWeight(medFit)
w<-weights(expData)

neMod <- neModel(trunc_dep12sm2 ~ treat0*treat1  +  emp_prior + pqtrunc50+pqtrunc51+pqtrunc52+pqtrunc53+pqtrunc30+hispanic+pqtrunc49+nevmar+AFDC3660+pqtrunc25+nohsdip, 
                 family = gaussian(), expData = expData)

rmpw_res2 <- summary(neEffdecomp(neMod))
rmpw_res2



# Running medflex with example generated data for simulation --------------



load("test/dat.RData")

glimpse(dat)


glimpse(dat)
m_type <- "binary"
y_type <- "continuous"

dat <- dat %>%
  mutate(treatment = as.factor(as.character(trt)))

if(m_type == "binary"){
  
  l_m <- glm(M ~ treatment + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12 , data = dat, family = binomial("logit"))
  
} else if(m_type == "continous"){
  
  l_m <- lm(M ~ treatment + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12 , data = dat)
  
}

summary(l_m)

exp_data <- neWeight(l_m)
w <- weights(exp_data)

head(exp_data)



# if y is binary swap out gaussian with binomail()?
if(y_type == "continuous"){
  
 ne_mod <- neModel(Y ~ treatment0 * treatment1 + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12, family = gaussian(), expData = exp_data, se = "robust")
 
} else if(y_type == "binary"){
  
  ne_mod <- neModel(Y ~ treatment0 * treatment1 + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12, family = binomial(), expData = exp_data)
  
  
}

summary(ne_mod)

# this is not working? 
neEffdecomp(ne_mod)
rmpw_res <- summary(neEffdecomp(ne_mod))

rmpw_res_clean <- data.frame(estimate = c(rmpw_res$test$coefficients["pure direct effect"], rmpw_res$test$coefficients["total indirect effect"]),
                            se = c(rmpw_res$test$sigma["pure direct effect"], rmpw_res$test$sigma["total indirect effect"]),
                            param = c("Natural Direct Effect", "Natural Indirect Effect"),
                            method = rep("RMPW", 2)) %>%
  mutate(ci_low = estimate - qnorm(0.975) * se,
         ci_high = estimate + qnorm(0.975) * se)


# check -------------------------------------------------------------------
load("test/dat.RData")

names(dat)


names(dat) <- c("pqtrunc50", "pqtrunc51", "pqtrunc52", "pqtrunc53", "pqtrunc30", "hispanic", "pqtrunc49", "nevmar", "AFDC3660", "pqtrunc25", "nohsdip", "AFDC0_Y1", 
                "Y", "trt", "M")

dat <- dat %>%
  mutate(treatment = as.factor(as.character(trt)))


# nEffdecomp works without the covariates
l_m <- glm(M ~ treatment , data = dat, family = binomial("logit"))
exp_data <- neWeight(l_m)
ne_mod <- neModel(Y ~ treatment0 * treatment1, family = gaussian(), expData = exp_data, se = "boot")
ne_mod

neEffdecomp(ne_mod)
rmpw_res <- summary(neEffdecomp(ne_mod))

l_m <- glm(M ~ treatment + pqtrunc50 + pqtrunc51 + pqtrunc52 + pqtrunc53 + pqtrunc30 + hispanic + pqtrunc49 + nevmar + AFDC3660 + pqtrunc25 + nohsdip, data = dat, family = binomial("logit"))
exp_data <- neWeight(l_m)
ne_mod <- neModel(Y ~ treatment0 * treatment1 + pqtrunc50 + pqtrunc51 + pqtrunc52 + pqtrunc53 + pqtrunc30 + hispanic + pqtrunc49 + nevmar + AFDC3660 + pqtrunc25 + nohsdip, family = gaussian(), expData = exp_data, se = "boot")
ne_mod
model <- ne_mod
neEffdecomp(ne_mod)
rmpw_res <- summary(neEffdecomp(ne_mod))

names(dat)


names(dat) <- c("x_a",  "x_b",  "x_c",  "x_d",  "x_e", "x_f",  "x_g",  "x_h",  "x_i",  "x_j", "x_k", "x_l", "Y", "trt", "M", "treatment")


l_m <- glm(M ~ treatment + x_a + x_b + x_c + x_d + x_e + x_f + x_g + x_h + x_i + x_j + x_k + x_l, data = dat, family = binomial("logit"))
exp_data <- neWeight(l_m)
ne_mod <- neModel(Y ~ treatment0 * treatment1 + x_a + x_b + x_c + x_d + x_e + x_f + x_g + x_h + x_i + x_j + x_k + x_l, family = gaussian(), expData = exp_data, se = "boot")
ne_mod

model <- ne_mod
neEffdecomp(ne_mod)
rmpw_res <- summary(neEffdecomp(ne_mod))
