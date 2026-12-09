
# CPS5004 - Electricity Consumption Analysis

# Load required libraries
library(tidyverse)
library(lubridate)
library(forecast)
library(caret)
library(randomForest)
library(xgboost)
library(car)
library(imputeTS)
library(ggplot2)

# Import the electricity dataset
data <- read.csv(file.choose())

# Display first five rows
head(data, 5)

# Check dataset structure
str(data)

# Check number of rows and columns
dim(data)

# Check missing values
colSums(is.na(data))

# STEP 2: DATA PREPROCESSING

# Convert Timestamp into date and time format
data$Timestamp <- dmy_hm(data$Timestamp)

# Arrange data by date and time
data <- data %>%
  arrange(Timestamp)

# Create additional time variables
data <- data %>%
  mutate(
    Date = as.Date(Timestamp),
    Hour = hour(Timestamp),
    Weekday = wday(Timestamp, week_start = 1),
    Day_Type = if_else(Weekday >= 6, "Weekend", "Weekday"),
    Month = month(Timestamp, label = TRUE),
    Season = case_when(
      month(Timestamp) %in% c(12, 1, 2) ~ "Winter",
      month(Timestamp) %in% c(3, 4, 5) ~ "Spring",
      month(Timestamp) %in% c(6, 7, 8) ~ "Summer",
      TRUE ~ "Autumn"
    )
  )

# Check the updated dataset
head(data, 5)

# Check timestamp format
str(data$Timestamp)

# Check duplicate records
sum(duplicated(data))

# Check the updated dataset size
dim(data)
# STEP 3: OUTLIER DETECTION

# Check summary statistics
summary(data$Global_active_power)

# Create a boxplot to identify outliers
boxplot(data$Global_active_power,
        main = "Outliers in Global Active Power",
        ylab = "Global Active Power")
# Calculate outliers using the IQR method

Q1 <- quantile(data$Global_active_power, 0.25)
Q3 <- quantile(data$Global_active_power, 0.75)

IQR_value <- IQR(data$Global_active_power)

lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value

# Count potential outliers
outliers <- data$Global_active_power[
  data$Global_active_power < lower_limit |
    data$Global_active_power > upper_limit
]

length(outliers)
# Inspect potential outliers
summary(outliers)

# Display the 10 highest outlier values
head(sort(outliers, decreasing = TRUE), 10)
# Check negative electricity consumption values
negative_values <- data[data$Global_active_power < 0, ]

# Count negative values
nrow(negative_values)

# Display negative values
head(negative_values)
# STEP 4: DATA CLEANING

# Correct negative electricity consumption values
data$Global_active_power[data$Global_active_power < 0] <- 0

# Confirm no negative values remain
sum(data$Global_active_power < 0)

# Identify outliers using IQR method
Q1 <- quantile(data$Global_active_power, 0.25)
Q3 <- quantile(data$Global_active_power, 0.75)
IQR_value <- IQR(data$Global_active_power)

lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value

outliers <- data$Global_active_power[
  data$Global_active_power < lower_limit |
    data$Global_active_power > upper_limit
]

# Keep potential genuine outliers
# Save cleaned dataset
write.csv(data,
          "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/cleaned_electricity_data.csv",
          row.names = FALSE)