
library(tidyverse)
library(lubridate)
library(forecast)
library(caret)
library(randomForest)
library(xgboost)
library(car)
library(imputeTS)
library(ggplot2)

data <- read.csv(file.choose())

head(data, 5)
str(data)
dim(data)
colSums(is.na(data))

data$Timestamp <- dmy_hm(data$Timestamp)

data <- data %>%
  arrange(Timestamp)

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

head(data, 5)
str(data$Timestamp)
sum(duplicated(data))
dim(data)

summary(data$Global_active_power)

boxplot(
  data$Global_active_power,
  main = "Outliers in Global Active Power",
  ylab = "Global Active Power"
)

Q1 <- quantile(data$Global_active_power, 0.25)
Q3 <- quantile(data$Global_active_power, 0.75)

IQR_value <- IQR(data$Global_active_power)

lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value

outliers <- data$Global_active_power[
  data$Global_active_power < lower_limit |
    data$Global_active_power > upper_limit
]

length(outliers)
summary(outliers)
head(sort(outliers, decreasing = TRUE), 10)

negative_values <- data[data$Global_active_power < 0, ]

nrow(negative_values)
head(negative_values)

data$Global_active_power[data$Global_active_power < 0] <- 0

sum(data$Global_active_power < 0)

Q1 <- quantile(data$Global_active_power, 0.25)
Q3 <- quantile(data$Global_active_power, 0.75)
IQR_value <- IQR(data$Global_active_power)

lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value

outliers <- data$Global_active_power[
  data$Global_active_power < lower_limit |
    data$Global_active_power > upper_limit
]

write.csv(
  data,
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/cleaned_electricity_data.csv",
  row.names = FALSE
)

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

ggplot(daily_data, aes(x = Date, y = Average_Active_Power)) +
  geom_line() +
  labs(
    title = "Daily Average Electricity Consumption",
    x = "Date",
    y = "Average Active Power"
  ) +
  theme_minimal()

ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/daily_average_electricity.png",
  width = 10,
  height = 6
)

ggplot(data, aes(x = Global_active_power)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Global Active Power",
    x = "Global Active Power",
    y = "Frequency"
  ) +
  theme_minimal()

ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/global_active_power_histogram.png",
  width = 10,
  height = 6
)

ggplot(data, aes(x = Voltage, y = Global_active_power)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Global Active Power vs Voltage",
    x = "Voltage",
    y = "Global Active Power"
  ) +
  theme_minimal()

ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/active_power_vs_voltage.png",
  width = 10,
  height = 6
)

ggplot(data, aes(x = Global_intensity, y = Global_active_power)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Global Active Power vs Global Intensity",
    x = "Global Intensity",
    y = "Global Active Power"
  ) +
  theme_minimal()

ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/active_power_vs_intensity.png",
  width = 10,
  height = 6
)

ggplot(data, aes(x = Day_Type, y = Global_active_power)) +
  geom_boxplot() +
  labs(
    title = "Electricity Consumption: Weekdays vs Weekends",
    x = "Day Type",
    y = "Global Active Power"
  ) +
  theme_minimal()

ggsave(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/weekday_weekend_boxplot.png",
  width = 10,
  height = 6
)

summary(data)

mean(data$Global_active_power)
mean(data$Global_reactive_power)
mean(data$Voltage)
mean(data$Global_intensity)

sd(data$Global_active_power)
sd(data$Global_reactive_power)
sd(data$Voltage)
sd(data$Global_intensity)

pairs(
  data[, c(
    "Global_active_power",
    "Global_reactive_power",
    "Voltage",
    "Global_intensity"
  )],
  main = "Pairwise Scatter Plots of Electricity Variables"
)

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

regression_model <- lm(
  Global_active_power ~ Voltage + Global_intensity,
  data = data
)

summary(regression_model)

anova_model <- aov(
  Global_active_power ~ Day_Type,
  data = data
)

summary(anova_model)

head(daily_data)

electricity_ts <- ts(
  daily_data$Average_Active_Power,
  frequency = 7
)

print(electricity_ts)

plot(
  electricity_ts,
  main = "Daily Electricity Consumption Over Time",
  xlab = "Time",
  ylab = "Average Active Power",
  col = "blue",
  lwd = 2
)

arima_model <- auto.arima(electricity_ts)

summary(arima_model)

train_ts <- ts(
  electricity_ts[1:(length(electricity_ts) - 20)],
  frequency = 7
)

test_values <- tail(electricity_ts, 20)

arima_test_model <- auto.arima(train_ts)

arima_forecast <- forecast(
  arima_test_model,
  h = 20
)

print(arima_forecast)

rmse <- sqrt(mean((test_values - arima_forecast$mean)^2))

mae <- mean(abs(test_values - arima_forecast$mean))

r_squared <- 1 - sum((test_values - arima_forecast$mean)^2) /
  sum((test_values - mean(test_values))^2)

cat("RMSE:", rmse, "\n")
cat("MAE:", mae, "\n")
cat("R-squared:", r_squared, "\n")

png(
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/arima_actual_vs_predicted.png",
  width = 1200,
  height = 800
)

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

dev.off()

names(data)
str(data)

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

ml_data$Day_Type <- as.factor(ml_data$Day_Type)
ml_data$Month <- as.factor(ml_data$Month)
ml_data$Season <- as.factor(ml_data$Season)

ml_matrix <- model.matrix(
  Global_active_power ~ .,
  data = ml_data
)[, -1]

ml_target <- ml_data$Global_active_power

train_size <- floor(0.8 * nrow(ml_data))

X_train <- ml_matrix[1:train_size, ]
X_test <- ml_matrix[(train_size + 1):nrow(ml_data), ]

y_train <- ml_target[1:train_size]
y_test <- ml_target[(train_size + 1):nrow(ml_data)]

dim(X_train)
dim(X_test)

X_train_df <- as.data.frame(X_train)
X_test_df <- as.data.frame(X_test)

linear_model <- lm(
  y_train ~ .,
  data = cbind(y_train = y_train, X_train_df)
)

linear_predictions <- predict(
  linear_model,
  newdata = X_test_df
)

linear_rmse <- sqrt(mean((y_test - linear_predictions)^2))
linear_mae <- mean(abs(y_test - linear_predictions))
linear_r2 <- 1 - sum((y_test - linear_predictions)^2) /
  sum((y_test - mean(y_test))^2)

linear_rmse
linear_mae
linear_r2

set.seed(123)

rf_model <- randomForest(
  x = as.data.frame(X_train),
  y = y_train,
  ntree = 300,
  importance = TRUE
)

rf_predictions <- predict(
  rf_model,
  newdata = as.data.frame(X_test)
)

rf_rmse <- sqrt(mean((y_test - rf_predictions)^2))
rf_mae <- mean(abs(y_test - rf_predictions))
rf_r2 <- 1 - sum((y_test - rf_predictions)^2) /
  sum((y_test - mean(y_test))^2)

rf_rmse
rf_mae
rf_r2

xgb_train <- xgb.DMatrix(
  data = as.matrix(X_train),
  label = y_train
)

xgb_test <- xgb.DMatrix(
  data = as.matrix(X_test),
  label = y_test
)

set.seed(123)

xgb_model <- xgboost(
  x = as.matrix(X_train),
  y = y_train,
  nrounds = 100,
  objective = "reg:squarederror"
)

xgb_predictions <- predict(
  xgb_model,
  as.matrix(X_test)
)

xgb_rmse <- sqrt(mean((y_test - xgb_predictions)^2))
xgb_mae <- mean(abs(y_test - xgb_predictions))
xgb_r2 <- 1 - sum((y_test - xgb_predictions)^2) /
  sum((y_test - mean(y_test))^2)

xgb_rmse
xgb_mae
xgb_r2

model_comparison <- data.frame(
  Model = c("Linear Regression", "Random Forest", "Gradient Boosting"),
  RMSE = c(linear_rmse, rf_rmse, xgb_rmse),
  MAE = c(linear_mae, rf_mae, xgb_mae),
  R_squared = c(linear_r2, rf_r2, xgb_r2)
)

print(model_comparison)

write.csv(
  model_comparison,
  "C:/Users/Sonu/OneDrive/Desktop/CPS5004_Assessment_2/model_comparison.csv",
  row.names = FALSE
)

importance(rf_model)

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

xgb_importance <- xgb.importance(
  model = xgb_model
)

print(xgb_importance)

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

season_anova <- aov(
  Global_active_power ~ Season,
  data = data
)

summary(season_anova)

tukey_result <- TukeyHSD(season_anova)

print(tukey_result)

checkresiduals(arima_model)
