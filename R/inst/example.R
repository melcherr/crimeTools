# Example usage of plot_likert()
# This file demonstrates creating Likert bar charts using the crimeTools package

library(crimeTools)

# Create example data with a simple Likert-style variable
set.seed(123)
example_data <- data.frame(
  question = "How satisfied are you?",
  response = c(
    4:1, 4:1, 4:1,  # Strong agreement
    rep(3, 5),      # Neutral responses
    1:5              # Mixed responses
  ),
  weights = rep(10, 20)
)

# Add some missing values (NA responses)
example_data$response[1:3] <- NA

# Example 1: Basic usage with default parameters
cat("Example 1: Basic Likert bar chart\n")
p1 <- plot_likert(question = ~response, data = example_data,
                   title = "Satisfaction Levels",
                   xlab = "Response", ylab = "",
                   reverse_coding = FALSE)
print(p1)

# Example 2: With text labels inside bars (no percentage legend)
cat("\nExample 2: Text inside bars\n")
p2 <- plot_likert(question = ~response, data = example_data,
                   text_position = "inside",
                   reverse_coding = FALSE)
print(p2)

# Example 3: With custom colors and title
cat("\nExample 3: Custom styling\n")
p3 <- plot_likert(question = ~response, data = example_data,
                   title = "Survey Results",
                   subtitle = "N=17 responses",
                   bar_color = c("#2196F3", "#4CAF50", "#FFC107", "#FF9800", "#f44336"),
                   labels = c("Very Satisfied", "Satisfied", "Neutral", "Dissatisfied", "Very Dissatisfied"),
                   xlab = "Response Level", ylab = "")
print(p3)

# Example 4: With missing value indicator (graph style)
cat("\nExample 4: With missing values displayed\n")
p4 <- plot_likert(question = ~response, data = example_data,
                   title = "Satisfaction Survey",
                   na_plot = "graph",
                   na_label = "Did not respond",
                   valid_label = "Responded",
                   reverse_coding = FALSE)
print(p4)

# Example 5: Text outside bars (colored legend)
cat("\nExample 5: Text outside with colored legend\n")
p5 <- plot_likert(question = ~response, data = example_data,
                   text_position = "outside_colored",
                   reverse_coding = FALSE,
                   caption_size = 10, caption_face = "bold")
print(p5)

# Example 6: Reverse-coded data (strong agreement on left)
cat("\nExample 6: Reverse-coded with percentage legend\n")
p6 <- plot_likert(question = ~response, data = example_data,
                   reverse_coding = TRUE,
                   caption = "Stronger agreement ← Neutral ← Strong disagreement",
                   legend = "caption",
                   reverse_text_order = TRUE)
print(p6)
