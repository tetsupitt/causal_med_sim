library(rmpw)


check <- rmpw(data = example_dat,
              treatment = "trt",
              mediator = "M",
              outcome = "Y",
              propensity_x = c("X_1", "X_2", "X_3", "X_4", "X_5", "X_6", "X_7", "X_8", "X_9", "X_10", "X_11", "X_12"),
              outcome_x = c("X_1", "X_2", "X_3", "X_4", "X_5", "X_6", "X_7", "X_8", "X_9", "X_10", "X_11", "X_12"),
              decomposition = 0)


check
