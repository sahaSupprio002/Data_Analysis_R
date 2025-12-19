# Load data
mental_health <- read.csv("C:/Users/amits/Downloads/mental_health.csv")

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