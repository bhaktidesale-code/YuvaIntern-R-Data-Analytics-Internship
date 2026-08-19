data <- read.csv("Titanic-Dataset.csv")
head(data)
str(data)
summary(data)
colSums(is.na(data))
data$Age[is.na(data$Age)] <- mean(data$Age, na.rm = TRUE)
colSums(is.na(data))
boxplot(data$Age)
hist(data$Age)
mean(data$Age)
numeric_data <- data[sapply(data, is.numeric)]
cor(numeric_data)
data$Sex <- as.factor(data$Sex)
data$Embarked <- as.factor(data$Embarked)
str(data)


# Normalize Fare column
data$Fare_Normalized <- (data$Fare - min(data$Fare)) /
  (max(data$Fare) - min(data$Fare))

head(data$Fare_Normalized)



# Save cleaned dataset
write.csv(data, "Titanic_Cleaned.csv", row.names = FALSE)
print("Week 1 Task Completed Successfully!")