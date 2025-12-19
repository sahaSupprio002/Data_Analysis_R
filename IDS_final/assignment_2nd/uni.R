#histogram

# 1. Set working directory
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")

# 2. Load dataset
data <- read.csv("C:/Users/amits/Downloads/mental_health.csv")

# 3. Select numeric columns
numeric_data <- data[, sapply(data, is.numeric)]

# 4. Set up layout for multiple histograms
num_vars <- ncol(numeric_data)
rows <- ceiling(sqrt(num_vars))
cols <- ceiling(num_vars / rows)

# 5. Plot histograms in RStudio Plots panel
par(mfrow = c(rows, cols), mar = c(4, 4, 2, 1))  # Layout and margins

for (colname in names(numeric_data)) {
  hist(numeric_data[[colname]],
       main = paste("Histogram of", colname),
       xlab = colname,
       col = "skyblue",
       border = "white")
}




#line_histogram

# 1. Set working directory
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")

# 3. Select numeric columns
numeric_data <- data[, sapply(data, is.numeric)]

# 4. Set up layout for multiple histograms
num_vars <- ncol(numeric_data)
rows <- ceiling(sqrt(num_vars))
cols <- ceiling(num_vars / rows)

# 5. Plot histograms with density lines
par(mfrow = c(rows, cols), mar = c(4, 4, 2, 1))  # Layout and margins

for (colname in names(numeric_data)) {
  values <- na.omit(numeric_data[[colname]])  # Remove NAs if any
  
  # Only plot if more than 1 unique value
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



#squness
library(moments)
library(ggplot2)

# 2. Load dataset
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")

# 3. Select numeric columns
numeric_data <- data[, sapply(data, is.numeric)]

# 4. Compute skewness
skew_values <- sapply(numeric_data, function(x) skewness(x, na.rm = TRUE))
skew_df <- data.frame(
  Variable = names(skew_values),
  Skewness = skew_values
)

# 5. Plot using ggplot2 (no margin errors!)
ggplot(skew_df, aes(x = reorder(Variable, -Skewness), y = Skewness, fill = Skewness > 0)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("steelblue", "red")) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Skewness of Numeric Variables",
       x = "Variables", y = "Skewness") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")




library(ggplot2)
library(tidyr)
library(dplyr)

# 1. Set working directory and load data
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")

# 2. Select categorical columns and remove 'student_id'
categorical_data <- data[, !sapply(data, is.numeric)]
categorical_data$student_id <- NULL  # Remove student_id column

# 3. Convert to long format
long_cat <- pivot_longer(categorical_data,
                         cols = everything(),
                         names_to = "Variable",
                         values_to = "Category")

# 4. Plot bar graphs for each categorical variable
ggplot(long_cat, aes(x = Category)) +
  geom_bar(fill = "steelblue") +
  facet_wrap(~ Variable, scales = "free_x") +
  labs(title = "Bar Plots of Categorical Variables",
       x = "Category", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))






library(ggplot2)
library(tidyr)

# 1. Set working directory and load data
setwd("C:/Users/amits/Desktop/IDS_final_assignment/assignment_2nd")

# 2. Select numeric columns
numeric_data <- data[, sapply(data, is.numeric)]

# 3. Reshape data for ggplot2
long_data <- pivot_longer(as.data.frame(numeric_data),
                          cols = everything(),
                          names_to = "Variable",
                          values_to = "Value")

# 4. Plot simplified boxplots (no fill, black border, visible outliers)
ggplot(long_data, aes(x = Variable, y = Value)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 16, color = "black", fill = "azure3") +
  facet_wrap(~ Variable, scales = "free") +
  labs(title = "Individual Boxplots of Numeric Variables",
       x = NULL, y = "Value") +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold"),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
