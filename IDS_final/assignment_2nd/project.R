library(ggplot2)

# Load the dataset
data <- read.csv("C:/Users/amits/Downloads/mental_health.csv")

# Violin plot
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


library(ggplot2)

# Set working directory and load dataset
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")

# Scatter plot: sleep_hours vs exam_score
ggplot(data, aes(x = sleep_hours, y = exam_score)) +
  geom_point(color = "black", size = 3, alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = FALSE) +
  labs(title = "Relationship Between Sleep Hours and Exam Score",
       x = "Sleep Hours", y = "Exam Score") +
  theme_minimal()


# Set working directory and load dataset
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")

# Scatter plot: sleep_hours vs exam_score
ggplot(data, aes(x = social_media_hours, y = mental_health_rating)) +
  geom_point(color = "black", size = 3, alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = FALSE) +
  labs(title = "Relationship Between Sleep Hours and Exam Score",
       x = "Sleep Hours", y = "Exam Score") +
  theme_minimal()


# Set working directory and load dataset
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")

# Scatter plot: sleep_hours vs exam_score
ggplot(data, aes(x = study_hours_per_day, y = exam_score)) +
  geom_point(color = "black", size = 3, alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = FALSE) +
  labs(title = "Relationship Between Sleep Hours and Exam Score",
       x = "Sleep Hours", y = "Exam Score") +
  theme_minimal()





# 1. Set working directory
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")


# 3. Select numeric columns
numeric_data <- data[, sapply(data, is.numeric)]

# 4. Choose a categorical column for coloring (e.g., gender)
group <- as.factor(data$gender)

# 5. Define panel function to color points by group
panel.col <- function(x, y) {
  usr <- par("usr"); on.exit(par(usr))
  par(usr = usr)
  colors <- c("red", "blue", "green", "purple", "orange")
  col_vec <- colors[group]
  points(x, y, pch = 21, bg = col_vec, col = "black")
}

# 6. Save scatter matrix with both upper and lower triangles colored
png("scatter_matrix_colored.png", width = 1400, height = 1400)
pairs(numeric_data,
      lower.panel = panel.col,
      upper.panel = panel.col,  # <--- Now the upper triangle is also colored
      main = "Scatter Matrix Colored by Gender")
dev.off()





