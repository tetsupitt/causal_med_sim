

estimate_med_rmpw <- function(
    dat,
    m_type = "continuous",
    y_type = "continuous",
    seed = NULL
) {

  dat <<- dat
  dat$treatment <- as.factor(as.character(dat$trt))
  
  if (m_type == "binary") {
    l_m <- glm(M ~ treatment + x_a + x_b + x_c + x_d + x_e + x_g + x_j, data = dat, family = binomial("logit"))
  } else if (m_type == "continuous") {
    l_m <- glm(M ~ treatment + x_a + x_b + x_c + x_d + x_e + x_g + x_j, data = dat)
  }
  
  
  exp_data <- medflex::neWeight(l_m)
  w <- weights(exp_data)
  
  # the function will run up to here but has trouble finding dat in the following code?
  
  if (y_type == "continuous") {
    ne_mod <- medflex::neModel(Y ~ treatment0 * treatment1 + x_a + x_b + x_c + x_d + x_e + x_g + x_j, family = gaussian(), expData = exp_data)
  } else if (y_type == "binary") {
    ne_mod <- medflex::neModel(Y ~ treatment0 * treatment1 + x_a + x_b + x_c + x_d + x_e + x_g + x_j, family = binomial(), expData = exp_data)
  }


  rmpw_res <- summary(neEffdecomp(ne_mod))

  rmpw_res_clean_1 <- data.frame(
    estimate = c(rmpw_res$test$coefficients["pure direct effect"], rmpw_res$test$coefficients["total indirect effect"]),
    se = c(rmpw_res$test$sigma["pure direct effect"], rmpw_res$test$sigma["total indirect effect"]),
    param = c("Natural Direct Effect", "Natural Indirect Effect"),
    method = rep("RMPW medflex", 2),
    pval = c(rmpw_res$test$pvalues["pure direct effect"], rmpw_res$test$pvalues["total indirect effect"])
  ) %>%
    mutate(
      ci_low = estimate - qnorm(0.975) * se,
      ci_high = estimate + qnorm(0.975) * se
    )
  
  return(rmpw_res_clean_1)

}


estimate_med_rmpw(dat = check_data_B)
estimate_med_rmpw(dat = check_data_A)
