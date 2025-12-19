library(moments)
library(ggplot2)
library(tidyr)
library(dplyr)


setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")
data <- read.csv("C:/Users/amits/Downloads/mental_health.csv")




numeric_data <- data[, sapply(data, is.numeric)]

num_vars <- ncol(numeric_data)
rows <- ceiling(sqrt(num_vars))
cols <- ceiling(num_vars / rows)

par(mfrow = c(rows, cols), mar = c(4, 4, 2, 1))

for (colname in names(numeric_data)) {
  hist(numeric_data[[colname]],
       main = paste("Histogram of", colname),
       xlab = colname,
       col = "skyblue",
       border = "white")
}






numeric_data <- data[, sapply(data, is.numeric)]

num_vars <- ncol(numeric_data)
rows <- ceiling(sqrt(num_vars))
cols <- ceiling(num_vars / rows)

par(mfrow = c(rows, cols), mar = c(4, 4, 2, 1))

for (colname in names(numeric_data)) {
  values <- na.omit(numeric_data[[colname]])
  
  if (length(unique(values)) > 1) {
    hist(values,
         main = paste("Histogram of", colname),
         xlab = colname,
         col = "skyblue",
         border = "white",
         probability = TRUE)
    
    lines(density(values),
          col = "red",
          lwd = 2)
  }
}



plot(density(data$netflix_hours, na.rm = TRUE), 
     main = "sleep_hours Distribution with Skewness", xlab = "BMI", col = "black", lwd = 2)

plot(density(data$exam_score, na.rm = TRUE), 
     main = "sleep_hours Distribution with Skewness", xlab = "BMI", col = "black", lwd = 2)

numeric_data <- data[, sapply(data, is.numeric)]

skew_values <- sapply(numeric_data, function(x) skewness(x, na.rm = TRUE))
skew_df <- data.frame(
  Variable = names(skew_values),
  Skewness = skew_values
)

ggplot(skew_df, aes(x = reorder(Variable, -Skewness), y = Skewness, fill = Skewness > 0)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("steelblue", "red")) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Skewness of Numeric Variables",
       x = "Variables", y = "Skewness") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")






categorical_data <- data[, !sapply(data, is.numeric)]
categorical_data$student_id <- NULL  

long_cat <- pivot_longer(categorical_data,
                         cols = everything(),
                         names_to = "Variable",
                         values_to = "Category")

ggplot(long_cat, aes(x = Category)) +
  geom_bar(fill = "steelblue") +
  facet_wrap(~ Variable, scales = "free_x") +
  labs(title = "Bar Plots of Categorical Variables",
       x = "Category", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))







numeric_data <- data[, sapply(data, is.numeric)]

long_data <- pivot_longer(as.data.frame(numeric_data),
                          cols = everything(),
                          names_to = "Variable",
                          values_to = "Value")

ggplot(long_data, aes(x = Variable, y = Value)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 16, color = "black", fill = "azure3") +
  facet_wrap(~ Variable, scales = "free") +
  labs(title = "Individual Boxplots of Numeric Variables",
       x = NULL, y = "Value") +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold"),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank())









ggplot(data, aes(x = gender, y = mental_health_rating, fill = gender)) +
  geom_violin(trim = FALSE) +
  geom_boxplot(width = 0.1, fill = "white") +
  labs(title = "Mental Health Rating by Gender",
       x = "Gender",
       y = "Mental Health Rating") +
  theme_minimal()


ggplot(data, aes(x = diet_quality, y = exam_score, fill = diet_quality)) +
  geom_violin(trim = FALSE) +
  geom_boxplot(width = 0.1, fill = "white") +
  labs(title = "Exam Score by Diet Quality",
       x = "Diet Quality",
       y = "Exam Score") +
  theme_minimal()







ggplot(data, aes(x = sleep_hours, y = exam_score)) +
  geom_point(color = "black", size = 3, alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = FALSE) +
  labs(title = "Relationship Between Sleep Hours and Exam Score",
       x = "Sleep Hours", y = "Exam Score") +
  theme_minimal()



ggplot(data, aes(x = social_media_hours, y = mental_health_rating)) +
  geom_point(color = "black", size = 3, alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = FALSE) +
  labs(title = "Relationship Between Sleep Hours and Exam Score",
       x = "Sleep Hours", y = "Exam Score") +
  theme_minimal()



ggplot(data, aes(x = study_hours_per_day, y = exam_score)) +
  geom_point(color = "black", size = 3, alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = FALSE) +
  labs(title = "Relationship Between Sleep Hours and Exam Score",
       x = "Sleep Hours", y = "Exam Score") +
  theme_minimal()



plot_data <- data %>%
  select(study_hours_per_day, exam_score, mental_health_rating, sleep_hours)

long_data <- pivot_longer(plot_data, 
                          cols = c(exam_score, mental_health_rating, sleep_hours),
                          names_to = "Metric", 
                          values_to = "Value")

ggplot(long_data, aes(x = study_hours_per_day, y = Value, color = Metric)) +
  geom_point(alpha = 0.6, size = 3) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
  labs(title = "Study Hours vs Various Metrics",
       x = "Study Hours Per Day",
       y = "Value",
       color = "Metric") +
  theme_minimal()



numeric_data <- data[, sapply(data, is.numeric)]

panel.black <- function(x, y) {
  usr <- par("usr"); on.exit(par(usr))
  par(usr = usr)
  points(x, y, pch = 21, bg = "black", col = "black")
}

png("scatter_matrix_black.png", width = 1400, height = 1400)
pairs(numeric_data,
      lower.panel = panel.black,
      upper.panel = panel.black,
      main = "Scatter Matrix with Black Dots")
dev.off()









