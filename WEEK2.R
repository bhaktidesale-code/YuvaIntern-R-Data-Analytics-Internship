install.packages("ggplot2")

library(ggplot2)

# Load dataset
data <- read.csv("Titanic-Dataset.csv")

head(data)




# Basic preprocessing
data$Age[is.na(data$Age)] <- mean(data$Age, na.rm = TRUE)
data$Sex <- as.factor(data$Sex)
data$Embarked <- as.factor(data$Embarked)



# ============================================
# VISUALIZATION 1
# Passenger Survival Distribution
# ============================================

plot1 <- ggplot(
  data,
  aes(x = factor(Survived,
                 labels = c("Did Not Survive", "Survived")))
) +
  geom_bar() +
  labs(
    title = "Passenger Survival Distribution",
    x = "Survival Status",
    y = "Number of Passengers"
  )

plot1


ggsave(
  "Figure1_Survival_Distribution.png",
  plot = plot1,
  width = 8,
  height = 5,
  dpi = 300
)



# ============================================
# VISUALIZATION 2
# Age Distribution
# ============================================

plot2 <- ggplot(data, aes(x = Age)) +
  geom_histogram(bins = 20) +
  labs(
    title = "Age Distribution of Titanic Passengers",
    x = "Age",
    y = "Number of Passengers"
  )

plot2

ggsave(
  "Figure2_Age_Distribution.png",
  plot = plot2,
  width = 8,
  height = 5,
  dpi = 300
)



# ============================================
# VISUALIZATION 3
# Survival by Gender
# ============================================

plot3 <- ggplot(
  data,
  aes(
    x = Sex,
    fill = factor(
      Survived,
      labels = c("Did Not Survive", "Survived")
    )
  )
) +
  geom_bar(position = "dodge") +
  labs(
    title = "Survival Distribution by Gender",
    x = "Gender",
    y = "Number of Passengers",
    fill = "Survival Status"
  )

plot3

ggsave(
  "Figure3_Survival_by_Gender.png",
  plot = plot3,
  width = 8,
  height = 5,
  dpi = 300
)



# ============================================
# VISUALIZATION 4
# Survival by Passenger Class
# ============================================

plot4 <- ggplot(
  data,
  aes(
    x = factor(Pclass),
    fill = factor(
      Survived,
      labels = c("Did Not Survive", "Survived")
    )
  )
) +
  geom_bar(position = "dodge") +
  labs(
    title = "Survival Distribution by Passenger Class",
    x = "Passenger Class",
    y = "Number of Passengers",
    fill = "Survival Status"
  )

plot4

ggsave(
  "Figure4_Survival_by_Class.png",
  plot = plot4,
  width = 8,
  height = 5,
  dpi = 300
)



# ============================================
# VISUALIZATION 5
# Age vs Fare
# ============================================

plot5 <- ggplot(
  data,
  aes(
    x = Age,
    y = Fare
  )
) +
  geom_point(alpha = 0.5) +
  labs(
    title = "Relationship Between Age and Ticket Fare",
    x = "Age",
    y = "Ticket Fare"
  )

plot5


ggsave(
  "Figure5_Age_vs_Fare.png",
  plot = plot5,
  width = 8,
  height = 5,
  dpi = 300
)






# ============================================
# VISUALIZATION 6
# Fare Distribution by Passenger Class
# ============================================

plot6 <- ggplot(
  data,
  aes(
    x = factor(Pclass),
    y = Fare
  )
) +
  geom_boxplot() +
  labs(
    title = "Fare Distribution Across Passenger Classes",
    x = "Passenger Class",
    y = "Ticket Fare"
  )

plot6

ggsave(
  "Figure6_Fare_by_Class.png",
  plot = plot6,
  width = 8,
  height = 5,
  dpi = 300
)


# ============================================
# VISUALIZATION 7
# Passenger Count by Embarkation Port
# ============================================

plot7 <- ggplot(
  data,
  aes(x = Embarked)
) +
  geom_bar() +
  labs(
    title = "Passenger Count by Embarkation Port",
    x = "Embarkation Port",
    y = "Number of Passengers"
  )

plot7



ggsave(
  "Figure7_Embarkation_Port.png",
  plot = plot7,
  width = 8,
  height = 5,
  dpi = 300
)



data$Embarked[data$Embarked == ""] <- NA
embarked_data <- data[!is.na(data$Embarked), ]



# ============================================
# VISUALIZATION 7
# Passenger Count by Embarkation Port
# ============================================

data$Embarked[data$Embarked == ""] <- NA

embarked_data <- data[!is.na(data$Embarked), ]

plot7 <- ggplot(
  embarked_data,
  aes(x = Embarked)
) +
  geom_bar() +
  labs(
    title = "Passenger Count by Embarkation Port",
    x = "Embarkation Port",
    y = "Number of Passengers"
  )

plot7




ggsave(
  "Figure7_Embarkation_Port.png",
  plot = plot7,
  width = 8,
  height = 5,
  dpi = 300
)




# ============================================
# VISUALIZATION 8
# Survival Rate Across Age Groups
# ============================================

data$AgeGroup <- cut(
  data$Age,
  breaks = c(0, 12, 18, 30, 50, 80),
  labels = c(
    "Child",
    "Teenager",
    "Young Adult",
    "Adult",
    "Senior"
  )
)

survival_age <- aggregate(
  Survived ~ AgeGroup,
  data = data,
  FUN = mean
)

survival_age$SurvivalRate <- survival_age$Survived * 100

plot8 <- ggplot(
  survival_age,
  aes(
    x = AgeGroup,
    y = SurvivalRate,
    group = 1
  )
) +
  geom_line() +
  geom_point(size = 3) +
  labs(
    title = "Survival Rate Across Age Groups",
    x = "Age Group",
    y = "Survival Rate (%)"
  )

plot8


ggsave(
  "Figure8_Survival_Rate_by_Age.png",
  plot = plot8,
  width = 8,
  height = 5,
  dpi = 300
)