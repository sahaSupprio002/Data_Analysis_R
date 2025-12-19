# Load data
mental_health <- read.csv("C:/Users/amits/Downloads/mental_health.csv")

# Pearson's correlation test
pearson_result <- cor.test(
  x = mental_health$study_hours_per_day,
  y = mental_health$exam_score,
  method = "pearson"
)

# Extract key values
r_value <- pearson_result$estimate  # Pearson's r
p_value <- pearson_result$p.value   # p-value

# Print results
cat("Pearson's r =", round(r_value, 3), "\n")
cat("p-value =", format.pval(p_value, digits = 3), "\n")

# Interpret the r-value
if (abs(r_value) >= 0.7) {
  strength <- "strong"
} else if (abs(r_value) >= 0.4) {
  strength <- "moderate"
} else if (abs(r_value) >= 0.2) {
  strength <- "weak"
} else {
  strength <- "very weak or negligible"
}

direction <- ifelse(r_value > 0, "positive", "negative")

cat("\nInterpretation:\n")
cat("- The correlation is", strength, "and", direction, "(r =", round(r_value, 3), ")\n")
cat("- p-value indicates", ifelse(p_value < 0.05, "statistically significant", "not statistically significant"), "evidence against the null hypothesis (no correlation).\n")

# Scatterplot with regression line
plot(
  x = mental_health$study_hours_per_day,
  y = mental_health$exam_score,
  main = "Study Hours vs. Exam Score (Pearson's r)",
  xlab = "Study Hours per Day",
  ylab = "Exam Score",
  pch = 19,
  col = "darkblue"
)
abline(lm(exam_score ~ study_hours_per_day, data = mental_health), col = "red")
text(
  x = max(mental_health$study_hours_per_day) * 0.1,
  y = max(mental_health$exam_score) * 0.9,
  labels = paste0("r = ", round(r_value, 3), "\np = ", format.pval(p_value, digits = 3)),
  col = "red"
)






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






# Convert binary variable to numeric (Yes=1, No=0)
mental_health$participation_numeric <- ifelse(mental_health$extracurricular_participation == "Yes", 1, 0)

# Run Kendall’s Tau
kendall_result <- cor.test(
  x = mental_health$participation_numeric,
  y = mental_health$exam_score,
  method = "kendall",
  exact = FALSE  # Avoid issues with ties
)

# Print results
print(kendall_result)


library(ggplot2)
ggplot(mental_health, aes(x = extracurricular_participation, y = exam_score)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Exam Scores by Extracurricular Participation",
       x = "Participation",
       y = "Exam Score") +
  theme_minimal()





# Create contingency table
contingency_table <- table(mental_health$part_time_job, mental_health$diet_quality)
print(contingency_table)


chi_test <- chisq.test(contingency_table)
print(chi_test)