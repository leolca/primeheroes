# Load the ggplot2 library for plotting
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
library(ggplot2)

# --- Parameters for the Bifurcation Diagram ---
x0 <- 0.5                     # Initial population proportion
num_transient_iterations <- 1000 # Number of initial iterations to discard (transient behavior)
num_attractor_iterations <- 100  # Number of subsequent iterations to plot (attractor)
r_min <- 0                    # Minimum value for r
r_max <- 4                    # Maximum value for r
r_step <- 0.005               # Step size for r values (smaller step = smoother diagram)

# --- Generate a sequence of r values ---
r_values <- seq(r_min, r_max, by = r_step)

# --- Initialize an empty data frame to store all plot data ---
bifurcation_data <- data.frame()

# --- Loop through each 'r' value to generate attractor data ---
for (current_r in r_values) {
  x_current <- x0 # Reset x for each new r value

  # Run transient iterations to let the system settle
  for (n in 1:num_transient_iterations) {
    x_current <- current_r * x_current * (1 - x_current)
  }

  # Collect attractor iterations
  attractor_x_values <- numeric(num_attractor_iterations)
  for (n in 1:num_attractor_iterations) {
    x_current <- current_r * x_current * (1 - x_current)
    attractor_x_values[n] <- x_current
  }

  # Create a temporary data frame for the current 'r' and its attractor values
  temp_data <- data.frame(
    R_Value = current_r,
    X_n = attractor_x_values
  )

  # Append the temporary data to the main bifurcation data frame
  bifurcation_data <- rbind(bifurcation_data, temp_data)
}

# --- Plot the Bifurcation Diagram using ggplot2 ---
plt <- ggplot(bifurcation_data, aes(x = R_Value, y = X_n)) +
    geom_point(size = 0.1, alpha = 0.5, color = "darkblue") + # Small points with transparency
    labs(
      title = "Feigenbaum Diagram (Bifurcation Diagram) of the Logistic Map",
      subtitle = paste0("x0 = ", x0, ", Transient Iterations = ", num_transient_iterations,
                        ", Attractor Iterations = ", num_attractor_iterations),
      x = expression(r), # Use expression for 'r' in x-axis label
      y = expression(x[n]) # Use expression for subscript in y-axis label
    ) +
    theme_minimal() + # Minimal theme for a clean look
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 10),
      panel.grid.major = element_line(color = "grey90"),
      panel.grid.minor = element_line(color = "grey95")
    ) +
    ylim(0, 1) # Set y-axis limits from 0 to 1 as x_n is a proportion

ggsave("bifurcation.pdf", plot = plt, width = 8, height = 6)
