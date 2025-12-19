# Load data
mental_health <- read.csv("C:/Users/amits/Downloads/mental_health.csv")

# Create contingency table
contingency_table <- table(mental_health$part_time_job, mental_health$diet_quality)
print(contingency_table)


chi_test <- chisq.test(contingency_table)
print(chi_test)