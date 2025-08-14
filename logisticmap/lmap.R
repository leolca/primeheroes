# Load the ggplot2 library for plotting
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
library(ggplot2)

# --- Parameters for the Logistic Map ---
# Define the distinct 'r' values to plot
r_values_to_plot <- c(2.5, 3, 3.56995, 3.82843, 3.9)
x0 <- 0.5      # Initial population proportion
num_iterations <- 100 # Number of iterations to observe the behavior
num_attractor_points <- 20 # Number of last iterations to show in the vertical scatter

# --- Function to calculate logistic map iterations for a given r ---
calculate_logistic_map <- function(r_val, x_initial, iterations) {
  x_vals <- numeric(iterations + 1)
  x_vals[1] <- x_initial

  for (n in 1:iterations) {
    x_vals[n+1] <- r_val * x_vals[n] * (1 - x_vals[n])
  }
  return(x_vals)
}

# --- Initialize an empty data frame to store all plot data ---
all_plot_data <- data.frame()

# --- Loop through each 'r' value and generate data ---
for (current_r in r_values_to_plot) {
  # Calculate the x values for the current 'r'
  current_x_values <- calculate_logistic_map(current_r, x0, num_iterations)

  # Create a temporary data frame for the current 'r'
  temp_data <- data.frame(
    Iteration = 0:num_iterations,
    X_n = current_x_values,
    R_Value = as.factor(current_r) # Convert r to a factor for distinct colors in ggplot
  )

  # Append the temporary data to the main data frame
  all_plot_data <- rbind(all_plot_data, temp_data)
}

# --- Prepare data for the vertical scatter plot ---
# Take the last 'num_attractor_points' for each R_Value
attractor_plot_data <- all_plot_data[all_plot_data$Iteration > (num_iterations - num_attractor_points), ]
# Assign a fixed x-coordinate for these points to create a vertical line
attractor_plot_data$Iteration_Scatter <- num_iterations + 5 # Plot slightly beyond the main lines

# --- Plot the behavior for multiple 'r' values using ggplot2 ---
# Explicitly print the ggplot object to ensure the plot is displayed
plt <- ggplot(all_plot_data, aes(x = Iteration, y = X_n, color = R_Value)) +
    geom_line(size = 0.8) + # Line plot, color by R_Value
    # Add the vertical scatter plot
    geom_point(data = attractor_plot_data, aes(x = Iteration_Scatter, y = X_n, color = R_Value),
               size = 1.5, alpha = 0.7) +
    labs(
      title = "Logistic Map Behavior for Different 'r' Values",
      subtitle = paste0("x0 = ", x0),
      x = "Iteration (n)",
      y = expression(x[n]), # Use expression for subscript in y-axis label
      color = "R Value" # Legend title for colors
    ) +
    theme_minimal() + # Minimal theme for a clean look
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 10),
      legend.position = "none", # Hide legend since facets clearly indicate R_Value
      panel.grid.major = element_line(color = "grey90"),
      panel.grid.minor = element_line(color = "grey95"),
      strip.text = element_text(size = 12, face = "bold") # Style facet labels
    ) +
    ylim(0, 1) + # Set y-axis limits from 0 to 1 as x_n is a proportion
    # Adjust x-axis limits to accommodate the vertical scatter
    xlim(0, num_iterations + 10) +
    facet_wrap(~ R_Value, ncol = 1, scales = "fixed") # Create separate plots, one above the other

ggsave("lmap.pdf", plot = plt, width = 12, height = 6)
