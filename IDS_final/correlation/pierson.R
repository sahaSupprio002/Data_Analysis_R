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