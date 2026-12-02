# Linear Regression Analysis of
# sleep efficiency and next day fatigue

library(tidymodels)
library(tidyverse)

shared_data <- readRDS("shared_datasets.rds")

train_data <- shared_data$train_data
validation_data <- shared_data$validation_data
test_data <- shared_data$test_data


# Calculate RMSE using the shared testing dataset

calculate_rmse <- function(model, outcome) {
  
  predictions <- predict(model, newdata = test_data)
  
  rmse_vec(
    truth = test_data[[outcome]],
    estimate = predictions,
    na_rm = FALSE
  )
}


# Calculate RMSE for a mean baseline model

calculate_baseline_rmse <- function(outcome) {
  
  training_mean <- mean(train_data[[outcome]])
  
  rmse_vec(
    truth = test_data[[outcome]],
    estimate = rep(training_mean, nrow(test_data)),
    na_rm = FALSE
  )
}


# Create an R-squared comparison table

create_comparison <- function(models) {
  
  data.frame(
    Model = c(names(models), "Mean Baseline"),
    
    Training_R_Squared = c(
      sapply(models, function(model) {
        summary(model)$r.squared
      }),
      0
    )
  )
}


# Create an R-squared bar plot for individual predictors

create_r_squared_plot <- function(comparison, plot_title) {
  
  comparison %>%
    filter(
      !Model %in% c(
        "Multiple Linear Regression",
        "Mean Baseline"
      )
    ) %>%
    ggplot(
      aes(
        x = reorder(Model, Training_R_Squared),
        y = Training_R_Squared
      )
    ) +
    geom_col(fill = "steelblue") +
    coord_flip() +
    labs(
      title = plot_title,
      x = "Predictor",
      y = "Training R-Squared"
    ) +
    theme_minimal()
}


# Create an actual vs. predicted values plot

create_prediction_plot <- function(
    model,
    outcome,
    plot_title,
    x_label,
    y_label
) {
  
  predictions <- data.frame(
    Actual = test_data[[outcome]],
    Predicted = predict(model, newdata = test_data)
  )
  
  ggplot(
    predictions,
    aes(x = Actual, y = Predicted)
  ) +
    geom_point(
      color = "steelblue",
      alpha = 0.5
    ) +
    geom_abline(
      intercept = 0,
      slope = 1,
      color = "red",
      linetype = "dashed"
    ) +
    coord_equal() +
    labs(
      title = plot_title,
      subtitle = "Actual vs. Predicted Values on Testing Data",
      x = x_label,
      y = y_label
    ) +
    theme_minimal()
}


# Print a formatted R-squared comparison table

print_comparison <- function(comparison, table_title) {
  
  cat("\n", table_title, "\n", sep = "")
  
  print(
    comparison %>%
      mutate(
        Training_R_Squared = round(Training_R_Squared, 5)
      ),
    row.names = FALSE
  )
}


# Simple linear regression models

# Sleep Efficiency
caffeineEfficiencyModel <- lm(
  sleep_efficiency_pct ~ caffeine_intake_mg,
  data = train_data
)

ambientEfficiencyModel <- lm(
  sleep_efficiency_pct ~ ambient_noise_db,
  data = train_data
)

physicalEfficiencyModel <- lm(
  sleep_efficiency_pct ~ physical_activity_min,
  data = train_data
)

screenEfficiencyModel <- lm(
  sleep_efficiency_pct ~ screen_time_before_bed_min,
  data = train_data
)

blueLightEfficiencyModel <- lm(
  sleep_efficiency_pct ~ blue_light_filter_on,
  data = train_data
)


# Next day fatigue

caffeineFatigueModel <- lm(
  next_day_fatigue_score ~ caffeine_intake_mg,
  data = train_data
)

ambientFatigueModel <- lm(
  next_day_fatigue_score ~ ambient_noise_db,
  data = train_data
)

physicalFatigueModel <- lm(
  next_day_fatigue_score ~ physical_activity_min,
  data = train_data
)

screenFatigueModel <- lm(
  next_day_fatigue_score ~ screen_time_before_bed_min,
  data = train_data
)

blueLightFatigueModel <- lm(
  next_day_fatigue_score ~ blue_light_filter_on,
  data = train_data
)


# Multiple linear regression models

# Sleep efficiency using all five predictors

multipleEfficiencyModel <- lm(
  sleep_efficiency_pct ~
    caffeine_intake_mg +
    ambient_noise_db +
    physical_activity_min +
    screen_time_before_bed_min +
    blue_light_filter_on,
  data = train_data
)


# Next-day fatigue using all five predictors

multipleFatigueModel <- lm(
  next_day_fatigue_score ~
    caffeine_intake_mg +
    ambient_noise_db +
    physical_activity_min +
    screen_time_before_bed_min +
    blue_light_filter_on,
  data = train_data
)


# Mean baseline models

# Calculate testing RMSE using the training outcome means

efficiency_baseline_rmse <- calculate_baseline_rmse(
  "sleep_efficiency_pct"
)

fatigue_baseline_rmse <- calculate_baseline_rmse(
  "next_day_fatigue_score"
)


# R-squared evaluation on training data

efficiency_models <- list(
  "Caffeine" = caffeineEfficiencyModel,
  "Ambient Noise" = ambientEfficiencyModel,
  "Physical Activity" = physicalEfficiencyModel,
  "Screen Time" = screenEfficiencyModel,
  "Blue Light Filter" = blueLightEfficiencyModel,
  "Multiple Linear Regression" = multipleEfficiencyModel
)

fatigue_models <- list(
  "Caffeine" = caffeineFatigueModel,
  "Ambient Noise" = ambientFatigueModel,
  "Physical Activity" = physicalFatigueModel,
  "Screen Time" = screenFatigueModel,
  "Blue Light Filter" = blueLightFatigueModel,
  "Multiple Linear Regression" = multipleFatigueModel
)


# Generate R-squared comparison tables

efficiency_comparison <- create_comparison(
  efficiency_models
)

fatigue_comparison <- create_comparison(
  fatigue_models
)


# RMSE on testing data

efficiency_multiple_rmse <- calculate_rmse(
  multipleEfficiencyModel,
  "sleep_efficiency_pct"
)

fatigue_multiple_rmse <- calculate_rmse(
  multipleFatigueModel,
  "next_day_fatigue_score"
)


# Compare multiple linear regression against mean baselines

linear_regression_results <- data.frame(
  
  Model = c(
    "Mean Baseline",
    "Multiple Linear Regression"
  ),
  
  Sleep_Efficiency_RMSE = c(
    efficiency_baseline_rmse,
    efficiency_multiple_rmse
  ),
  
  Next_Day_Fatigue_RMSE = c(
    fatigue_baseline_rmse,
    fatigue_multiple_rmse
  )
)


# Plots

# Individual predictors
efficiency_r_squared_plot <- create_r_squared_plot(
  efficiency_comparison,
  "Individual Predictors of Sleep Efficiency"
)

fatigue_r_squared_plot <- create_r_squared_plot(
  fatigue_comparison,
  "Individual Predictors of Next-Day Fatigue"
)


# Multiple linear regression predictors plots

efficiency_prediction_plot <- create_prediction_plot(
  model = multipleEfficiencyModel,
  outcome = "sleep_efficiency_pct",
  plot_title = "Multiple Linear Regression: Sleep Efficiency",
  x_label = "Actual Sleep Efficiency (%)",
  y_label = "Predicted Sleep Efficiency (%)"
)

fatigue_prediction_plot <- create_prediction_plot(
  model = multipleFatigueModel,
  outcome = "next_day_fatigue_score",
  plot_title = "Multiple Linear Regression: Next-Day Fatigue",
  x_label = "Actual Next-Day Fatigue Score",
  y_label = "Predicted Next-Day Fatigue Score"
)


# Display all plots

print(efficiency_r_squared_plot)
print(fatigue_r_squared_plot)
print(efficiency_prediction_plot)
print(fatigue_prediction_plot)


# Multiple Linear Regression Summaries

cat("\nMultiple Linear Regression: Sleep Efficiency\n")

print(summary(multipleEfficiencyModel))


cat("\nMultiple Linear Regression: Next-Day Fatigue\n")

print(summary(multipleFatigueModel))



# R-Squared Comparison Tables

print_comparison(
  efficiency_comparison,
  "Sleep Efficiency Model Comparison"
)

print_comparison(
  fatigue_comparison,
  "Next-Day Fatigue Model Comparison"
)


# Baseline vs. Multiple Linear Regression RMSE

cat("\nTesting RMSE: Mean Baseline vs. Multiple Linear Regression\n")

print(
  linear_regression_results %>%
    mutate(
      across(where(is.numeric), ~ round(.x, 5))
    ),
  row.names = FALSE
)

