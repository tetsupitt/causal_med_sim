# alternative to use medflex?

rmpw_res <- rmpw(data = dat,
                 treatment = "trt",
                 mediator = "M",
                 outcome = "Y",
                 propensity_x = c("X_1", "X_2", "X_3", "X_4", "X_5", "X_6", "X_7", "X_8", "X_9", "X_10", "X_11", "X_12"),
                 outcome_x = c("X_1", "X_2", "X_3", "X_4", "X_5", "X_6", "X_7", "X_8", "X_9", "X_10", "X_11", "X_12"),
                 decomposition = 1) 

rmpw_res_clean <- rmpw_res %>%
  dplyr::select(-5) %>%
  rownames_to_column("param") %>%
  filter(param %in% c("Natural Direct Effect", "Natural Indirect Effect")) %>%
  dplyr::select(estimate = Estimate, se = Std.Error, param) %>%
  mutate_at(vars(estimate, se), as.numeric) %>%
  mutate(ci_low = estimate - qnorm(0.975) * se,
         ci_high = estimate + qnorm(0.975) * se,
         method = "RMPW")