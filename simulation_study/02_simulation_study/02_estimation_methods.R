# -----------------------------------------------------------------------------
# Script: 02_estimation_methods.R
# Purpose: This script defines the `estimate_med()` function, which performs
#          multiple mediation analyses using various estimation methods
#          (traditional path analysis, regression, simulation, RMPW, and imputation).
# -----------------------------------------------------------------------------

# Define the estimation function
estimate_med <- function(
  dat, # Input dataset
  m_type = "continuous", # Mediator type (binary or continuous)
  y_type = "continuous", # Outcome type (binary or continuous)
  seed = NULL # Optional seed for reproducibilityseed = NULL  # Optional seed for reproducibility
) {
  require(dplyr)
  require(CMAverse)
  require(rmpw)
  require(mediation)
  require(medflex)

  if (!is.null(seed)) set.seed(seed)

  # doing this so that medflex for rmpw works
  # not sure of a better solution
  dat <<- dat

  # traditional -------------------------------------------------------------

  # Model type determination for mediator and outcome
  m_model <- ifelse(m_type == "binary", "logistic", "linear")
  y_model <- ifelse(y_type == "binary", "loglinear", "linear")

  trad_res <- cmest(
    data = dat,
    model = "rb", # regression based
    outcome = "Y",
    exposure = "trt",
    mediator = "M",
    EMint = FALSE, # no exposure mediator interaction
    mreg = list(m_model),
    yreg = y_model,
    astar = 0, # control value for exposure
    a = 1, # active value for exposure
    mval = list(1), # mediator value control
    estimation = "paramfunc",
    inference = "bootstrap"
  )

  if (y_type == "continuous") {
    trad_res_clean <- data.frame(
      estimate = trad_res$effect.pe[c("pnde", "tnie")],
      se = trad_res$effect.se[c("pnde", "tnie")],
      ci_low = trad_res$effect.ci.low[c("pnde", "tnie")],
      ci_high = trad_res$effect.ci.high[c("pnde", "tnie")],
      pval = trad_res$effect.pval[c("pnde", "tnie")],
      param = c("Natural Direct Effect", "Natural Indirect Effect"),
      method = rep("Traditional path analysis", 2)
    )
  } else if (y_type == "binary") {
    trad_res_clean <- data.frame(
      estimate = trad_res$effect.pe[c("Rpnde", "Rtnie")],
      se = trad_res$effect.se[c("Rpnde", "Rtnie")],
      ci_low = trad_res$effect.ci.low[c("Rpnde", "Rtnie")],
      ci_high = trad_res$effect.ci.high[c("Rpnde", "Rtnie")],
      pval = trad_res$effect.pval[c("Rpnde", "Rtnie")],
      param = c("Natural Direct Effect", "Natural Indirect Effect"),
      method = rep("Traditional path analysis", 2)
    )
  }


  # Regression --------------------------------------------------------------

  reg_res <- cmest(
    data = dat,
    model = "rb", # regression based
    outcome = "Y",
    exposure = "trt",
    mediator = "M",
    basec = c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j"),
    EMint = TRUE, # exposure mediator interaction yes
    mreg = list(m_model),
    yreg = y_model,
    astar = 0, # control value for exposure
    a = 1, # active value for exposure
    mval = list(1), # mediator value control
    estimation = "paramfunc",
    inference = "bootstrap"
  )

  if (y_type == "continuous") {
    reg_res_clean <- data.frame(
      estimate = reg_res$effect.pe[c("pnde", "tnie")],
      se = reg_res$effect.se[c("pnde", "tnie")],
      ci_low = reg_res$effect.ci.low[c("pnde", "tnie")],
      ci_high = reg_res$effect.ci.high[c("pnde", "tnie")],
      pval = reg_res$effect.pval[c("pnde", "tnie")],
      param = c("Natural Direct Effect", "Natural Indirect Effect"),
      method = rep("Regression", 2)
    )
  } else if (y_type == "binary") {
    reg_res_clean <- data.frame(
      estimate = reg_res$effect.pe[c("Rpnde", "Rtnie")],
      se = reg_res$effect.se[c("Rpnde", "Rtnie")],
      ci_low = reg_res$effect.ci.low[c("Rpnde", "Rtnie")],
      ci_high = reg_res$effect.ci.high[c("Rpnde", "Rtnie")],
      pval = reg_res$effect.pval[c("Rpnde", "Rtnie")],
      param = c("Natural Direct Effect", "Natural Indirect Effect"),
      method = rep("Regression", 2)
    )
  }

  # Simulation based --------------------------------------------------------

  if (m_type == "binary") {
    l_m <- glm(M ~ trt + x_a + x_b + x_c + x_d + x_e + x_g + x_j, data = dat, family = binomial("logit"))
  } else if (m_type == "continuous") {
    l_m <- lm(M ~ trt + x_a + x_b + x_c + x_d + x_e + x_g + x_j, data = dat)
  }


  if (y_type == "binary") {
    l_y <- glm(Y ~ trt * M + x_a + x_b + x_c + x_d + x_e + x_g + x_j, data = dat, family = binomial("logit"))
  } else if (y_type == "continuous") {
    l_y <- lm(Y ~ trt * M + x_a + x_b + x_c + x_d + x_e + x_g + x_j, data = dat)
  }

  med <- mediate(l_m, l_y, treat = "trt", mediator = "M")
  med_boot <- mediate(l_m, l_y, treat = "trt", mediator = "M", boot = TRUE)


  sim_res_clean <- data.frame(
    estimate = c(med$z0, med$d1),
    ci_low = c(med$z0.ci[1], med$d1.ci[1]),
    ci_high = c(med$z0.ci[2], med$d1.ci[2]),
    pval = c(med$z0.p, med$d1.p),
    param = c("Natural Direct Effect", "Natural Indirect Effect"),
    method = rep("Simulation Monte Carlo", 2)
  )

  sim_res_clean_boot <- data.frame(
    estimate = c(med_boot$z0, med_boot$d1),
    ci_low = c(med_boot$z0.ci[1], med_boot$d1.ci[1]),
    ci_high = c(med_boot$z0.ci[2], med_boot$d1.ci[2]),
    pval = c(med_boot$z0.p, med_boot$d1.p),
    param = c("Natural Direct Effect", "Natural Indirect Effect"),
    method = rep("Simulation Bootstrap", 2)
  )

  # RMPW --------------------------------------------------------------------

  dat$treatment <- as.factor(as.character(dat$trt))

  if (m_type == "binary") {
    l_m <- glm(M ~ treatment + x_a + x_b + x_c + x_d + x_e + x_g + x_j, data = dat, family = binomial("logit"))
  } else if (m_type == "continuous") {
    l_m <- glm(M ~ treatment + x_a + x_b + x_c + x_d + x_e + x_g + x_j, data = dat)
  }


  exp_data <- neWeight(l_m)
  w <- weights(exp_data)

  if (y_type == "continuous") {
    ne_mod <- neModel(Y ~ treatment0 * treatment1 + x_a + x_b + x_c + x_d + x_e + x_g + x_j, family = gaussian(), expData = exp_data)
  } else if (y_type == "binary") {
    ne_mod <- neModel(Y ~ treatment0 * treatment1 + x_a + x_b + x_c + x_d + x_e + x_g + x_j, family = binomial(), expData = exp_data)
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


  if (m_type == "binary" & y_type == "continuous") {
    rmpw_res_2 <- rmpw(
      data = dat,
      treatment = "trt",
      mediator = "M",
      outcome = "Y",
      propensity_x = c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j"),
      outcome_x = c("x_a", "x_b", "x_c", "x_d", "x_e", "x_g", "x_j"),
      decomposition = 1
    )

    rmpw_res_clean_2 <- rmpw_res_2 %>%
      dplyr::select(-5) %>%
      rownames_to_column("param") %>%
      filter(param %in% c("Natural Direct Effect", "Natural Indirect Effect")) %>%
      dplyr::select(estimate = Estimate, se = Std.Error, param) %>%
      mutate_at(vars(estimate, se), as.numeric) %>%
      mutate(
        ci_low = estimate - qnorm(0.975) * se,
        ci_high = estimate + qnorm(0.975) * se,
        method = "RMPW rmpw"
      )
  }

  # Imputation --------------------------------------------------------------

  if (y_type == "continuous") {
    imp_data <- neImpute(Y ~ factor(treatment) * M + x_a + x_b + x_c + x_d + x_e + x_g + x_j, family = gaussian, data = dat)

    ne_imp_mod <- neModel(Y ~ treatment0 * treatment1 + x_a + x_b + x_c + x_d + x_e + x_g + x_j, family = gaussian, expData = imp_data, se = "robust")
  } else if (y_type == "binary") {
    imp_data <- neImpute(Y ~ factor(treatment) * M + x_a + x_b + x_c + x_d + x_e + x_g + x_j, family = binomial(), data = dat)

    ne_imp_mod <- neModel(Y ~ treatment0 * treatment1 + x_a + x_b + x_c + x_d + x_e + x_g + x_j, family = binomial(), expData = imp_data, se = "robust")
  }

  imp_res <- summary(neEffdecomp(ne_imp_mod))

  imp_res_clean <- data.frame(
    estimate = c(imp_res$test$coefficients["pure direct effect"], imp_res$test$coefficients["total indirect effect"]),
    se = c(imp_res$test$sigma["pure direct effect"], imp_res$test$sigma["total indirect effect"]),
    param = c("Natural Direct Effect", "Natural Indirect Effect"),
    method = rep("Imputation", 2),
    pval = c(imp_res$test$pvalues["pure direct effect"], imp_res$test$pvalues["total indirect effect"])
  ) %>%
    mutate(
      ci_low = estimate - qnorm(0.975) * se,
      ci_high = estimate + qnorm(0.975) * se
    )

  # --- Combine Results ------------------------------------------------------


  if (m_type == "binary" & y_type == "continuous") {
    results <- bind_rows(
      trad_res_clean,
      reg_res_clean,
      sim_res_clean,
      sim_res_clean_boot,
      rmpw_res_clean_1,
      rmpw_res_clean_2,
      imp_res_clean
    ) %>%
      dplyr::select(method, param, everything())
    rownames(results) <- NULL
  } else {
    results <- bind_rows(
      trad_res_clean,
      reg_res_clean,
      sim_res_clean,
      sim_res_clean_boot,
      rmpw_res_clean_1,
      imp_res_clean
    ) %>%
      dplyr::select(method, param, everything())
    rownames(results) <- NULL
  }

  return(results)
}
