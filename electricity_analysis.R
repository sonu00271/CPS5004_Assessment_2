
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
# STEP 5: DAILY DATA AGGREGATION
daily_data <- data %>%
  group_by(Date) %>%
  summarise(
    Average_Active_Power = mean(Global_active_power),
    Average_Reactive_Power = mean(Global_reactive_power),
    Average_Voltage = mean(Voltage),
    Average_Intensity = mean(Global_intensity),
    .groups = "drop"
  )
daily_data$Date <- as.Date(daily_data$Date)
# STEP 6: EXPLORATORY DATA ANALYSIS - DAILY CONSUMPTION GRAPH
ggplot(daily_data, aes(x = Date, y = Average_Active_Power)) +
  geom_line() +
  labs(
    title = "Daily Average Electricity Consumption",
    x = "Date",
    y = "Average Active Power"
  ) +
  theme_minimal()
# Save the graph
ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/daily_average_electricity.png",
  width = 10,
  height = 6
)
# STEP 7: HISTOGRAM OF GLOBAL ACTIVE POWER

ggplot(data, aes(x = Global_active_power)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Global Active Power",
    x = "Global Active Power",
    y = "Frequency"
  ) +
  theme_minimal()

# Save histogram
ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/global_active_power_histogram.png",
  width = 10,
  height = 6
)
# STEP 8: SCATTER PLOT - ACTIVE POWER VS VOLTAGE

ggplot(data, aes(x = Voltage, y = Global_active_power)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Global Active Power vs Voltage",
    x = "Voltage",
    y = "Global Active Power"
  ) +
  theme_minimal()

# Save scatter plot
ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/active_power_vs_voltage.png",
  width = 10,
  height = 6
)
# STEP 9: SCATTER PLOT - ACTIVE POWER VS INTENSITY

ggplot(data, aes(x = Global_intensity, y = Global_active_power)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Global Active Power vs Global Intensity",
    x = "Global Intensity",
    y = "Global Active Power"
  ) +
  theme_minimal()

# Save scatter plot
ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/active_power_vs_intensity.png",
  width = 10,
  height = 6
)
# STEP 10: WEEKDAY VS WEEKEND BOXPlot

ggplot(data, aes(x = Day_Type, y = Global_active_power)) +
  geom_boxplot() +
  labs(
    title = "Electricity Consumption: Weekdays vs Weekends",
    x = "Day Type",
    y = "Global Active Power"
  ) +
  theme_minimal()

# Save boxplot
ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/weekday_weekend_boxplot.png",
  width = 10,
  height = 6
)
# STEP 11: DESCRIPTIVE STATISTICS

summary(data)

# Calculate mean values
mean(data$Global_active_power)
mean(data$Global_reactive_power)
mean(data$Voltage)
mean(data$Global_intensity)

# Calculate standard deviations
sd(data$Global_active_power)
sd(data$Global_reactive_power)
sd(data$Voltage)
sd(data$Global_intensity)
# STEP 12: PAIRWISE SCATTER PLOTS

pairs(
  data[, c(
    "Global_active_power",
    "Global_reactive_power",
    "Voltage",
    "Global_intensity"
  )],
  main = "Pairwise Scatter Plots of Electricity Variables"
)

# Save pairwise scatter plot
png(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/pairwise_scatter_plots.png",
  width = 1200,
  height = 1000
)

pairs(data[, c(
  "Global_active_power",
  "Global_reactive_power",
  "Voltage",
  "Global_intensity"
)])

dev.off()
# STEP 13: LINEAR REGRESSION ANALYSIS

regression_model <- lm(
  Global_active_power ~ Voltage + Global_intensity,
  data = data
)

# Display regression results
summary(regression_model)
# STEP 14: ANOVA ANALYSIS

anova_model <- aov(
  Global_active_power ~ Day_Type,
  data = data
)

# Display ANOVA results
summary(anova_model)
head(daily_data)
# STEP 15: PREPARE DATA FOR ARIMA

electricity_ts <- ts(
  daily_data$Average_Active_Power,
  frequency = 7
)

# Display the time series
print(electricity_ts)
# STEP 16: PLOT TIME SERIES

plot(
  electricity_ts,
  main = "Daily Electricity Consumption Over Time",
  xlab = "Time",
  ylab = "Average Active Power",
  col = "blue",
  lwd = 2
)
# STEP 17: BUILD ARIMA MODEL

arima_model <- auto.arima(electricity_ts)

# Display ARIMA model results
summary(arima_model)
# STEP 18: SPLIT DATA INTO TRAINING AND TESTING

train_ts <- ts(
  electricity_ts[1:(length(electricity_ts) - 20)],
  frequency = 7
)

test_values <- tail(electricity_ts, 20)

# Build ARIMA model using training data
arima_test_model <- auto.arima(train_ts)

# Forecast the next 20 days
arima_forecast <- forecast(
  arima_test_model,
  h = 20
)

# Display forecast
print(arima_forecast)
# STEP 19: EVALUATE ARIMA FORECAST

# Calculate RMSE
rmse <- sqrt(mean((test_values - arima_forecast$mean)^2))

# Calculate MAE
mae <- mean(abs(test_values - arima_forecast$mean))

# Calculate R-squared
r_squared <- 1 - sum((test_values - arima_forecast$mean)^2) /
  sum((test_values - mean(test_values))^2)

# Display results
cat("RMSE:", rmse, "\n")
cat("MAE:", mae, "\n")
cat("R-squared:", r_squared, "\n")
# STEP 20: ACTUAL VS PREDICTED VALUES

plot(
  test_values,
  type = "l",
  col = "blue",
  lwd = 2,
  main = "Actual vs Predicted Electricity Consumption",
  xlab = "Test Days",
  ylab = "Average Active Power"
)

lines(
  arima_forecast$mean,
  col = "red",
  lwd = 2
)

legend(
  "topright",
  legend = c("Actual", "Predicted"),
  col = c("blue", "red"),
  lty = 1,
  lwd = 2
)
# STEP 21: PREPARE DATA FOR MACHINE LEARNING

# Check available columns
names(data)

# Check dataset structure
str(data)
# STEP 22: CREATE TRAINING AND TESTING DATA

# Select target and predictor variables
ml_data <- data %>%
  select(
    Global_active_power,
    Global_reactive_power,
    Voltage,
    Global_intensity,
    Sub_metering_1,
    Sub_metering_2,
    Sub_metering_3,
    Hour,
    Weekday,
    Day_Type,
    Month,
    Season
  )

# Convert categorical variables into factors
ml_data$Day_Type <- as.factor(ml_data$Day_Type)
ml_data$Month <- as.factor(ml_data$Month)
ml_data$Season <- as.factor(ml_data$Season)

# Create dummy variables for categorical predictors
ml_matrix <- model.matrix(
  Global_active_power ~ .,
  data = ml_data
)[, -1]

# Separate target variable
ml_target <- ml_data$Global_active_power

# Split data chronologically: 80% training, 20% testing
train_size <- floor(0.8 * nrow(ml_data))

X_train <- ml_matrix[1:train_size, ]
X_test <- ml_matrix[(train_size + 1):nrow(ml_data), ]

y_train <- ml_target[1:train_size]
y_test <- ml_target[(train_size + 1):nrow(ml_data)]

# Check dimensions
dim(X_train)
dim(X_test)
library(tidyverse)
# STEP 23: LINEAR REGRESSION MACHINE LEARNING MODEL

# Convert training and testing data into data frames
X_train_df <- as.data.frame(X_train)
X_test_df <- as.data.frame(X_test)

# Train the Linear Regression model
linear_model <- lm(
  y_train ~ .,
  data = cbind(y_train = y_train, X_train_df)
)

# Make predictions
linear_predictions <- predict(
  linear_model,
  newdata = X_test_df
)

# Calculate evaluation metrics
linear_rmse <- sqrt(mean((y_test - linear_predictions)^2))
linear_mae <- mean(abs(y_test - linear_predictions))
linear_r2 <- 1 - sum((y_test - linear_predictions)^2) /
  sum((y_test - mean(y_test))^2)

# Display results
linear_rmse
linear_mae
linear_r2
# STEP 24: RANDOM FOREST MACHINE LEARNING MODEL

# Load Random Forest package
library(randomForest)

# Train the Random Forest model
set.seed(123)

rf_model <- randomForest(
  x = as.data.frame(X_train),
  y = y_train,
  ntree = 300,
  importance = TRUE
)

# Make predictions
rf_predictions <- predict(
  rf_model,
  newdata = as.data.frame(X_test)
)

# Calculate evaluation metrics
rf_rmse <- sqrt(mean((y_test - rf_predictions)^2))
rf_mae <- mean(abs(y_test - rf_predictions))
rf_r2 <- 1 - sum((y_test - rf_predictions)^2) /
  sum((y_test - mean(y_test))^2)

# Display results
rf_rmse
rf_mae
rf_r2
# STEP 25: GRADIENT BOOSTING MACHINE LEARNING MODEL

# Load XGBoost package
library(xgboost)

# Convert data into XGBoost format
xgb_train <- xgb.DMatrix(
  data = as.matrix(X_train),
  label = y_train
)

xgb_test <- xgb.DMatrix(
  data = as.matrix(X_test),
  label = y_test
)

# Train Gradient Boosting model
set.seed(123)

xgb_model <- xgboost(
  x = as.matrix(X_train),
  y = y_train,
  nrounds = 100,
  objective = "reg:squarederror"
)
# Make predictions
xgb_predictions <- predict(
  xgb_model,
  as.matrix(X_test)
)

# Calculate evaluation metrics
xgb_rmse <- sqrt(mean((y_test - xgb_predictions)^2))
xgb_mae <- mean(abs(y_test - xgb_predictions))
xgb_r2 <- 1 - sum((y_test - xgb_predictions)^2) /
  sum((y_test - mean(y_test))^2)

# Display results
xgb_rmse
xgb_mae
xgb_r2
# STEP 26: COMPARE MACHINE LEARNING MODELS

model_comparison <- data.frame(
  Model = c("Linear Regression", "Random Forest", "Gradient Boosting"),
  RMSE = c(linear_rmse, rf_rmse, xgb_rmse),
  MAE = c(linear_mae, rf_mae, xgb_mae),
  R_squared = c(linear_r2, rf_r2, xgb_r2)
)

print(model_comparison)

# Save comparison results
write.csv(
  model_comparison,
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/model_comparison.csv",
  row.names = FALSE
)
# STEP 27: RANDOM FOREST VARIABLE IMPORTANCE

# Display variable importance
importance(rf_model)

# Plot variable importance
png(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/random_forest_variable_importance.png",
  width = 1000,
  height = 800
)

varImpPlot(
  rf_model,
  main = "Random Forest Variable Importance"
)

dev.off()
# STEP 28: XGBOOST VARIABLE IMPORTANCE

# Calculate variable importance
xgb_importance <- xgb.importance(
  model = xgb_model
)

# Display importance results
print(xgb_importance)

# Save variable importance graph
png(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/xgboost_variable_importance.png",
  width = 1000,
  height = 800
)

xgb.plot.importance(
  xgb_importance,
  main = "XGBoost Variable Importance"
)

dev.off()
# STEP 29: SEASONAL ANOVA ANALYSIS

season_anova <- aov(
  Global_active_power ~ Season,
  data = data
)

# Display ANOVA results
summary(season_anova)
# STEP 30: POST-HOC TUKEY TEST

tukey_result <- TukeyHSD(season_anova)
s
print(tukey_result)
# STEP 32: ARIMA RESIDUAL DIAGNOSTICS
checkresiduals(arima_model)
library(forecast)
checkresiduals(arima_model)