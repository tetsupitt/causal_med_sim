library(ggplot2)
library(dplyr)

load("simulation_study/test_results/simulation_results_batch_all_conditions_Pitt1000_updated_run.Rdata")



# Filter the data for only rows where n = 1000
simulation_results_filtered <- results %>%
  filter(n == 1000)

# Calculate relative bias for NIE and NDE
simulation_results_filtered <- simulation_results_filtered %>%
  mutate(
    relative_bias = case_when(
      param == "Natural Indirect Effect" & nie != 0 ~ (bias / nie),
      param == "Natural Indirect Effect" & nie == 0 ~ abs(bias),
      param == "Natural Direct Effect" & nde != 0 ~ (bias / nde),
      param == "Natural Direct Effect" & nde == 0 ~ abs(bias),
      TRUE ~ NA_real_
    )
  )

simulation_results_filtered <- simulation_results_filtered %>%
  filter(scenario %in% c("A", "D_m", "D_o")) %>%
  mutate(
    scenario = case_when(
      scenario == "A" ~ "Correct",
      scenario == "D_m" ~ "M Model Miss.",
      scenario == "D_o" ~ "Y Model Miss.",
      TRUE ~ scenario  
    )
  )


plot_bias_by_param <- function(data, param_value) {
  plot <- data %>%
    filter(param == param_value) %>%
    ggplot(aes(x = scenario, y = relative_bias, fill = method)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.7), color = "black", width = 0.6) +  # Bars grouped by method
    labs(
      title = paste("Mean Relative Bias -", param_value),
      x = NULL,  # Remove x-axis title
      y = "Mean Relative Bias",
      fill = "Method"  # Legend title
    ) +
    facet_wrap(~ paste("NIE =", nie, ", NDE =", nde), ncol = 3, labeller = label_wrap_gen(multi_line = TRUE)) +  # Separate facets for NIE/NDE
    geom_hline(yintercept = 0.1, linetype = "dashed", color = "black", size = 0.6) +  # Line at 0.1
    geom_hline(yintercept = -0.1, linetype = "dashed", color = "black", size = 0.6) +  # Line at -0.1
    theme_minimal(base_size = 14) +  # Minimalist theme
    theme(
      panel.grid.major.x = element_blank(),  # Remove vertical grid lines
      panel.grid.major.y = element_line(color = "gray85", size = 0.5),  # Light horizontal grid lines
      panel.grid.minor = element_blank(),  # No minor grid lines
      panel.background = element_rect(fill = "white", color = NA),  # Ensure white background
      plot.background = element_rect(fill = "white", color = NA),  # Ensure white plot background
      axis.text.x = element_text(angle = 45, hjust = 1, size = 12),  # Rotate x-axis labels
      axis.text.y = element_text(size = 12),  # Adjust y-axis label size
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  # Center and bold title
      strip.text = element_text(size = 12, face = "bold"),  # Bold facet labels
      legend.position = "bottom",  # Move legend to the bottom
      legend.title = element_text(size = 14),  # Adjust legend title size
      legend.text = element_text(size = 12)  # Adjust legend text size
    ) +
    scale_fill_brewer(palette = "Set1")  # Use a color palette for distinct method colors
  
  # Save the plot as a .png file
  filename <- paste0("simulation_study/results_explore/Relative_Mean_Bias_", param_value, ".png")
  ggsave(filename = filename, plot = plot, width = 12, height = 8, dpi = 300)
}

# Generate separate plots for NIE and NDE
for (param in unique(simulation_results_filtered$param)) {
  plot_bias_by_param(simulation_results_filtered, param)
}
