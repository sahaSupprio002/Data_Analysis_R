# Load data
mental_health <- read.csv("C:/Users/amits/Downloads/mental_health.csv")

# Spearman's correlation test
spearman_result <- cor.test(
  x = mental_health$exercise_frequency,
  y = mental_health$sleep_hours,
  method = "spearman",
  exact = FALSE  # Avoid exact p-value computation for large datasets
)

# Extract rho (Spearman's rank correlation) and p-value
rho <- spearman_result$estimate
p_value <- spearman_result$p.value

# Print results
cat("Spearman's rho =", round(rho, 3), "\n")
cat("p-value =", format.pval(p_value, digits = 3), "\n")

# Interpretation
if (abs(rho) >= 0.7) {
  strength <- "strong"
} else if (abs(rho) >= 0.4) {
  strength <- "moderate"
} else if (abs(rho) >= 0.2) {
  strength <- "weak"
} else {
  strength <- "very weak or negligible"
}

direction <- ifelse(rho > 0, "positive", "negative")

cat("\nInterpretation:\n")
cat("- The correlation is", strength, "and", direction, "(rho =", round(rho, 3), ")\n")
cat("- p-value indicates", ifelse(p_value < 0.05, "statistically significant", "not statistically significant"), "evidence against the null hypothesis (no monotonic relationship).\n")

# Scatterplot with trend line
plot(
  x = mental_health$exercise_frequency,
  y = mental_health$sleep_hours,
  main = "Exercise Frequency vs. Sleep Hours (Spearman's rho)",
  xlab = "Exercise Frequency (per week)",
  ylab = "Sleep Hours (per night)",
  pch = 19,
  col = "darkgreen"
)
# Add a smoothed trend line (loess)
lines(lowess(mental_health$exercise_frequency, mental_health$sleep_hours), col = "red", lwd = 2)
text(
  x = max(mental_health$exercise_frequency) * 0.7,
  y = max(mental_health$sleep_hours) * 0.9,
  labels = paste0("rho = ", round(rho, 3), "\np = ", format.pval(p_value, digits = 3)),
  col = "red"
)
