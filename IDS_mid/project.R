options(max.print = 10000)
mydataFrame<-read.csv("C:/Users/amits/Desktop/Data_science_assignment/Dataset.csv",header=TRUE,sep=",")
print(mydataFrame)

get_mode <- function(v) {
  uniqv <- na.omit(unique(v))
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

mydataFrame[which(mydataFrame$gender == ""), 2] <- get_mode(mydataFrame$gender)

mydataFrame[which(mydataFrame$glucose == ""), 6] <- get_mode(mydataFrame$glucose)

df<-mydataFrame[c(1,3,4,5)]

Q1<-quantile(df$age, 0.25, na.rm = TRUE)
Q3<-quantile(df$age, 0.75, na.rm = TRUE)
IQR_value <- IQR(df$age, na.rm = TRUE)
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
outlier_indices <- which(mydataFrame$age < lower_bound | mydataFrame$age > upper_bound)
remove_out <- subset(mydataFrame, mydataFrame$age > lower_bound & mydataFrame$age < upper_bound)
boxplot(df$age, remove_out$age, main="Boxplot for outliers in age")
mean_age<-round(mean(remove_out$age, na.rm=TRUE))
mydataFrame[outlier_indices,1]<-mean_age
mydataFrame[is.na(mydataFrame$age),"age"]<-mean_age

Q1<-quantile(df$impluse, 0.25, na.rm = TRUE)
Q3<-quantile(df$impluse, 0.75, na.rm = TRUE)
IQR_value <- IQR(df$impluse, na.rm = TRUE)
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
outlier_indices <- which(mydataFrame$impluse < lower_bound | mydataFrame$impluse > upper_bound)
remove_out <- subset(mydataFrame, mydataFrame$impluse > lower_bound & mydataFrame$impluse < upper_bound)
boxplot(df$impluse, remove_out$impluse, main="Boxplot for outliers in impluse")
mean_impluse<-round(mean(remove_out$impluse, na.rm=TRUE))
mydataFrame[outlier_indices,3]<-mean_impluse
mydataFrame[is.na(mydataFrame$impluse),"impluse"]<-mean_impluse

Q1<-quantile(df$pressurehight, 0.25, na.rm = TRUE)
Q3<-quantile(df$pressurehight, 0.75, na.rm = TRUE)
IQR_value <- IQR(df$pressurehight, na.rm = TRUE)
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
outlier_indices <- which(mydataFrame$pressurehight < lower_bound | mydataFrame$pressurehight > upper_bound)
remove_out <- subset(mydataFrame, mydataFrame$pressurehight > lower_bound & mydataFrame$pressurehight < upper_bound)
boxplot(df$pressurehight, remove_out$pressurehight, main="Boxplot for outliers in pressurehight")
mean_pressurehight<-round(mean(remove_out$pressurehight, na.rm=TRUE))
mydataFrame[outlier_indices,4]<-mean_pressurehight
mydataFrame[is.na(mydataFrame$pressurehight),"pressurehight"]<-mean_pressurehight

Q1<-quantile(df$pressurelow, 0.25, na.rm = TRUE)
Q3<-quantile(df$pressurelow, 0.75, na.rm = TRUE)
IQR_value <- IQR(df$pressurelow, na.rm = TRUE)
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
outlier_indices <- which(mydataFrame$pressurelow < lower_bound | mydataFrame$pressurelow > upper_bound)
remove_out <- subset(mydataFrame, mydataFrame$pressurelow > lower_bound & mydataFrame$pressurelow < upper_bound)
boxplot(df$pressurelow, remove_out$pressurelow, main="Boxplot for outliers in pressurelow")
mean_pressurelow<-round(mean(remove_out$pressurelow, na.rm=TRUE))
mydataFrame[outlier_indices,5]<-mean_pressurelow
mydataFrame[is.na(mydataFrame$pressurelow),"pressurelow"]<-mean_pressurelow


colSums(is.na(mydataFrame))

# outlier has removed


male_sub <- subset(mydataFrame, mydataFrame$gender == "male")
male_df <- male_sub[c(2,1)]
mean_male <- mean(male_df$age)
median_male <- median(male_df$age)
mod_male <- get_mode(male_df$age)

female_sub <- subset(mydataFrame, mydataFrame$gender == "female")
female_df <- female_sub[c(2,1)]
mean_female <- mean(female_df$age)
median_female <- median(female_df$age)
mod_female <- get_mode(female_df$age)

new_mat <- matrix(c(mean_male, median_male, mod_male, mean_female, median_female, mod_female),
                  nrow = 2, ncol = 3, byrow = TRUE)
rownames(new_mat) <- c("Male", "Female")
colnames(new_mat) <- c("Mean", "Median", "Mode")
print(new_mat)

#The mean age for females (55.48) is slightly higher than for males (54.20), 
#indicating that females in the dataset are older on average.

#The median age is the same for both genders (55), 
#suggesting that the middle value of the age distribution is identical across male and female groups.

#The mode age (most frequent age) differs: it's 55 for females and 45 for males. 
#This indicates that age 55 occurs most often among females, while 45 is the most frequent age among males.

high_sub <- subset(mydataFrame, mydataFrame$glucose == "High")
high_df <- high_sub[c(6,1)]
mean_High <- mean(high_df$age)
median_High <- median(high_df$age)
mod_High <- get_mode(high_df$age)

low_sub <- subset(mydataFrame, mydataFrame$glucose == "Low")
low_df <- low_sub[c(6,1)]
mean_Low <- mean(low_df$age)
median_Low <- median(low_df$age)
mod_Low <- get_mode(low_df$age)

new_mat <- matrix(c(mean_High, median_High, mod_High, mean_Low, median_Low, mod_Low),
                  nrow = 2, ncol = 3, byrow = TRUE)
rownames(new_mat) <- c("High", "Low")
colnames(new_mat) <- c("Mean", "Median", "Mode")
print(new_mat)

#The mean age of individuals with low glucose levels (57.71) is higher than those with 
#high glucose levels (53.67), indicating that people with low glucose in this dataset 
#tend to be older on average.

#Similarly, the median age is higher for the low glucose group (58) compared to the high 
#glucose group (55), reinforcing the idea that low glucose is more common among older 
#individuals in this dataset.

#Interestingly, the mode age is 55 for the high glucose group and 45 for the low glucose group. 
#This means that while the average and median are higher for low glucose, the most frequently 
#occurring age is actually younger.

male_sub_2 <- subset(mydataFrame, mydataFrame$gender == "male")
male_df_2 <- male_sub_2[c(2,1)]
male_range <- round(max(male_df_2$age) - min(male_df_2$age))
male_var <- round(var(male_df_2$age))
male_sd <- round(sd(male_df_2$age))
male_IQR <- round(IQR(male_df_2$age))

female_sub_2 <- subset(mydataFrame, mydataFrame$gender == "female")
female_df_2 <- female_sub_2[c(2,1)]
female_range <- round(max(female_df_2$age) - min(female_df_2$age))
female_var <- round(var(female_df_2$age))
female_sd <- round(sd(female_df_2$age))
fmale_IQR <- round(IQR(female_df_2$age))

mat_com <- matrix(c(male_range, male_var, male_sd, male_IQR, female_range, female_var, female_sd, fmale_IQR),
                  nrow = 2, ncol = 4, byrow = TRUE)
rownames(mat_com) <- c("Male", "Female")
colnames(mat_com) <- c("Range", "IQR", "Variance", "Standard Deviation")
print(mat_com)

#Range: Females have a wider age range (71 years) compared to males (60 years), 
#indicating a broader spread from youngest to oldest.

#IQR (Interquartile Range): The IQR for females (234) is significantly higher 
#than that of males (137), suggesting that the middle 50% of females' ages is more widely spread.

#Variance: The age variance is higher for females (15) than for males (12), indicating 
#that females’ ages deviate more from the mean.

#Standard Deviation: Similarly, females have a higher standard deviation (19) 
#than males (16), confirming a greater overall spread in age.