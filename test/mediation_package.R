library(mediation)

if(m_type == "binary"){

  med_fit <- glm(M ~ X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12,
                 family = "binomial",
                 data = example_dat)
  
} else if(m_type == "continuous"){
  
  med_fit <- lm(M ~ X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12,
                data = example_dat)
  
}

out_fit <- lm(Y ~ trt + M + X_1 + X_2 + X_3 + X_4 + X_5 + X_6 + X_7 + X_8 + X_9 + X_10 + X_11 + X_12,
              data = example_dat)


med_out <- mediate(med_fit,
                   out_fit, 
                   treat = "trt",
                   mediator = "M",
                   sims = 50)
