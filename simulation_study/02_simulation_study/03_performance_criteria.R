# -----------------------------------------------------------------------------
# Script: 03_performance_criteria.R
# Purpose: This script defines the `calc_performance()` function, which evaluates
#          the performance of estimation methods by calculating bias, variance,
#          RMSE, confidence interval coverage, and rejection rates.
# -----------------------------------------------------------------------------

# Define the performance calculation function
calc_performance <- function(dat) {
  require(simhelpers)

  # Absolute metrics: Bias, Variance, and RMSE
  abs <-
    dat %>%
    group_by(method, param) %>%
    group_modify(~ calc_absolute(
      .x,
      estimates = estimate,
      true_param = true_param,
      criteria = c("bias", "variance", "rmse")
    )) %>%
    ungroup()

  # Confidence interval metrics: Coverage and Width
  ci_cov <-
    dat %>%
    group_by(method, param) %>%
    group_modify(~ calc_coverage(
      .x,
      lower_bound = ci_low,
      upper_bound = ci_high,
      true_param = true_param,
      criteria = c("coverage", "width")
    )) %>%
    ungroup()

  # Rejection rates based on p-values
  rej <-
    dat %>%
    group_by(method, param) %>%
    group_modify(~ calc_rejection(.x, p_values = pval))

  # Combine all performance metrics into a single data frame
  results <- left_join(abs, ci_cov) %>%
    left_join(rej)

  return(results)
}
