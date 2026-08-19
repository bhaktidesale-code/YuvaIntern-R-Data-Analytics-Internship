# ============================================================
# YUVAINTERN - WEEK 3
# Statistical Analysis and Predictive Modeling using R
# Titanic Survival Prediction
# ============================================================


# ============================================================
# 1. LOAD AND PREPARE DATA
# ============================================================

setwd("C:/Users/sheet/OneDrive/Desktop/R_Internship")

data <- read.csv("Titanic-Dataset.csv")

# Handle missing Age values
data$Age[is.na(data$Age)] <- mean(data$Age, na.rm = TRUE)

# Handle missing Embarked values
data$Embarked[data$Embarked == ""] <- NA

# Remove rows with missing Embarked values
data <- data[!is.na(data$Embarked), ]

# Convert categorical variables into factors
data$Sex <- as.factor(data$Sex)
data$Embarked <- as.factor(data$Embarked)

# Convert target variable into factor
data$Survived <- as.factor(data$Survived)

# Check structure
str(data)

# Check missing values
colSums(is.na(data))



# ============================================================
# 2. EXPLORATORY STATISTICAL ANALYSIS
# ============================================================

# Age statistics
mean(data$Age)
median(data$Age)
sd(data$Age)

# Fare statistics
mean(data$Fare)
median(data$Fare)
sd(data$Fare)


# ============================================================
# 3. CORRELATION ANALYSIS
# ============================================================

# Select numerical variables
numeric_data <- data[sapply(data, is.numeric)]

# Correlation matrix
cor(numeric_data)

# Correlation between Age and Fare
cor(data$Age, data$Fare)



# ============================================================
# 4. HYPOTHESIS TESTING
# ============================================================

# Create contingency table
gender_table <- table(data$Sex, data$Survived)

gender_table

# Chi-square test
chisq.test(gender_table)




# ============================================================
# 5. NORMALITY TEST
# ============================================================

shapiro.test(data$Age)





# ============================================================
# 6. TRAIN-TEST SPLIT
# ============================================================

set.seed(123)

train_index <- sample(
  1:nrow(data),
  size = 0.8 * nrow(data)
)

train_data <- data[train_index, ]
test_data <- data[-train_index, ]

nrow(train_data)
nrow(test_data)




# ============================================================
# 7. ENSURE FACTOR LEVELS MATCH
# ============================================================

all_embarked_levels <- levels(data$Embarked)

train_data$Embarked <- factor(
  train_data$Embarked,
  levels = all_embarked_levels
)

test_data$Embarked <- factor(
  test_data$Embarked,
  levels = all_embarked_levels
)

levels(train_data$Embarked)
levels(test_data$Embarked)







# ============================================================
# 8. LOGISTIC REGRESSION MODEL
# ============================================================

model <- glm(
  Survived ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked,
  data = train_data,
  family = binomial
)

summary(model)




# ============================================================
# 9. PREDICTION
# ============================================================

probabilities <- predict(
  model,
  newdata = test_data,
  type = "response"
)

head(probabilities)




predictions <- ifelse(
  probabilities >= 0.5,
  1,
  0
)

head(predictions)



# ============================================================
# 10. CONFUSION MATRIX
# ============================================================

actual <- as.numeric(
  as.character(test_data$Survived)
)

confusion_matrix <- table(
  Actual = actual,
  Predicted = predictions
)

confusion_matrix






# ============================================================
# 11. MODEL PERFORMANCE
# ============================================================

true_positive <- sum(
  actual == 1 & predictions == 1
)

true_negative <- sum(
  actual == 0 & predictions == 0
)

false_positive <- sum(
  actual == 0 & predictions == 1
)

false_negative <- sum(
  actual == 1 & predictions == 0
)

accuracy <- (
  true_positive + true_negative
) / length(actual)

precision <- true_positive /
  (true_positive + false_positive)

recall <- true_positive /
  (true_positive + false_negative)

f1_score <- 2 * precision * recall /
  (precision + recall)

accuracy
precision
recall
f1_score



# ============================================================
# 12. 5-FOLD CROSS-VALIDATION
# ============================================================

set.seed(123)

k <- 5

folds <- sample(
  rep(1:k, length.out = nrow(train_data))
)

cv_accuracy <- numeric(k)

for (i in 1:k) {
  
  validation_data <- train_data[folds == i, ]
  training_data <- train_data[folds != i, ]
  
  cv_model <- glm(
    Survived ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked,
    data = training_data,
    family = binomial
  )
  
  cv_prob <- predict(
    cv_model,
    newdata = validation_data,
    type = "response"
  )
  
  cv_pred <- ifelse(
    cv_prob >= 0.5,
    1,
    0
  )
  
  cv_actual <- as.numeric(
    as.character(validation_data$Survived)
  )
  
  cv_accuracy[i] <- mean(
    cv_pred == cv_actual
  )
}

cv_accuracy
mean(cv_accuracy)







# ============================================================
# 13. MODEL DIAGNOSTICS
# ============================================================

par(mfrow = c(2, 2))

plot(model)

par(mfrow = c(1, 1))






# ============================================================
# 14. CONFUSION MATRIX
# ============================================================

confusion_matrix <- table(
  Actual = test_data$Survived,
  Predicted = predictions
)

confusion_matrix





# ============================================================
# 15. MODEL PERFORMANCE METRICS
# ============================================================

TP <- confusion_matrix[2, 2]
TN <- confusion_matrix[1, 1]
FP <- confusion_matrix[1, 2]
FN <- confusion_matrix[2, 1]

accuracy <- (TP + TN) / (TP + TN + FP + FN)

precision <- TP / (TP + FP)

recall <- TP / (TP + FN)

f1_score <- 2 * (precision * recall) / (precision + recall)

accuracy
precision
recall
f1_score