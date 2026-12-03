#loading the packages

library(tidyverse)
library(tidymodels)
library(vip)

#used for ggplot plots
theme_set(theme_gray(base_size = 18))


#loading the dataset

shared_data <- readRDS("shared_datasets.rds")

#setting the split data
train_data <- shared_data$train_data
validation_data <- shared_data$validation_data
test_data <- shared_data$test_data


#creating random forest model

rfModel <- rand_forest(mode = "regression",trees = 500) |>
  set_engine("randomForest",importance = TRUE)


# sleep efficiency recipe with the 5 inputs

sleep_combined_recipe <- recipe(sleep_efficiency_pct ~
    caffeine_intake_mg +
    screen_time_before_bed_min +
    blue_light_filter_on +
    physical_activity_min +
    ambient_noise_db,
  data = train_data) |>
  step_impute_median(all_numeric_predictors()) |>
  step_impute_mode(all_nominal_predictors())

# workflow to combine the model and recipe
sleep_combined_workflow <- workflow() |>
  add_model(rfModel) |>
  add_recipe(sleep_combined_recipe)


# next day fatigue recipe with the 5 inputs

fatigue_combined_recipe <- recipe(next_day_fatigue_score ~
    caffeine_intake_mg +
    screen_time_before_bed_min +
    blue_light_filter_on +
    physical_activity_min +
    ambient_noise_db,
  data = train_data) |>
  step_impute_median(all_numeric_predictors()) |>
  step_impute_mode(all_nominal_predictors())

# workflow to combine the model and recipe
fatigue_combined_workflow <- workflow() |>
  add_model(rfModel) |>
  add_recipe(fatigue_combined_recipe)


# set seed for reproducibility 
set.seed(2026)

#fit the sleep efficiency model
sleep_combined_fit <- fit(
  sleep_combined_workflow,
  data = train_data
)

#fit the fatigue model
fatigue_combined_fit <- fit(
  fatigue_combined_workflow,
  data = train_data
)


# including the validation set

# sleep efficiency
sleep_combined_validation <- augment(sleep_combined_fit,validation_data)

# next day fatigue
fatigue_combined_validation <- augment(fatigue_combined_fit,validation_data)

# validation metrics
sleep_combined_validation_metrics <- sleep_combined_validation |>
  metrics(sleep_efficiency_pct, .pred)

fatigue_combined_validation_metrics <- fatigue_combined_validation |>
  metrics(next_day_fatigue_score, .pred)

# display validation metrics

sleep_combined_validation_metrics
fatigue_combined_validation_metrics


# importance tables

# sleep efficiency

sleep_combined_fit |>
  extract_fit_parsnip() |>
  vi()


# next day fatigue

fatigue_combined_fit |>
  extract_fit_parsnip() |>
  vi()


# importance plots

# sleep efficiency importance

sleep_importance <- sleep_combined_fit |>
  extract_fit_parsnip() |>
  vi() |>
  mutate(
    Variable = recode(
      Variable,
      "screen_time_before_bed_min" = "Screen Time",
      "blue_light_filter_on" = "Blue Light Filter",
      "caffeine_intake_mg" = "Caffeine Intake",
      "ambient_noise_db" = "Ambient Noise",
      "physical_activity_min" = "Physical Activity"
    )
  )

ggplot(
  sleep_importance,
  aes(
    x = reorder(Variable, Importance),
    y = Importance
  )
) +
  geom_col(fill = "#1f77b4") +
  coord_flip() +
  labs(
    title = "Variable Importance for Sleep Efficiency",
    x = "Variables",
    y = "Importance Score"
  ) +
  theme_minimal(base_size = 16)

ggsave(
  "sleep_variable_importance.png",
  width = 8,
  height = 6,
  dpi = 300
)


# fatigue importance

fatigue_importance <- fatigue_combined_fit |>
  extract_fit_parsnip() |>
  vi() |>
  mutate(
    Variable = recode(
      Variable,
      "screen_time_before_bed_min" = "Screen Time",
      "blue_light_filter_on" = "Blue Light Filter",
      "caffeine_intake_mg" = "Caffeine Intake",
      "ambient_noise_db" = "Ambient Noise",
      "physical_activity_min" = "Physical Activity"
    )
  )

ggplot(
  fatigue_importance,
  aes(
    x = reorder(Variable, Importance),
    y = Importance
  )
) +
  geom_col(fill = "#9467bd") +
  coord_flip() +
  labs(
    title = "Variable Importance for Next-Day Fatigue",
    x = "Variables",
    y = "Importance Score"
  ) +
  theme_minimal(base_size = 16)

ggsave(
  "fatigue_variable_importance.png",
  width = 8,
  height = 6,
  dpi = 300
)

#adding the testing set

sleep_combined_testing <- augment(
  sleep_combined_fit,
  test_data
)
head(sleep_combined_testing)

fatigue_combined_testing <- augment(
  fatigue_combined_fit,
  test_data
)
head(fatigue_combined_testing)



# combined sleep efficiency

sleep_combined_metrics <- sleep_combined_testing |>
  metrics( sleep_efficiency_pct, .pred)

# combined fatigue

fatigue_combined_metrics <- fatigue_combined_testing |>
  metrics(next_day_fatigue_score, .pred)


# display all metrics

sleep_combined_metrics
fatigue_combined_metrics


# actual vs predicted

# combined sleep efficiency

ggplot(
  sleep_combined_testing,
  aes(
    x = sleep_efficiency_pct,
    y = .pred
  )
) +
  geom_point(
    color = "#1f77b4",
    alpha = 0.6
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Actual vs. Predicted Sleep Efficiency",
    x = "Actual Sleep Efficiency (%)",
    y = "Predicted Sleep Efficiency (%)"
  ) +
  theme_minimal(base_size = 16)

ggsave(
  "sleep_efficiency_predictions.png",
  width = 8,
  height = 6,
  dpi = 300
)


# combined next-day fatigue

ggplot(
  fatigue_combined_testing,
  aes(
    x = next_day_fatigue_score,
    y = .pred
  )
) +
  geom_point(
    color = "#9467bd",
    alpha = 0.6
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Actual vs. Predicted Next-Day Fatigue",
    x = "Actual Fatigue Score",
    y = "Predicted Fatigue Score"
  ) +
  theme_minimal(base_size = 16)

ggsave(
  "fatigue_predictions.png",
  width = 8,
  height = 6,
  dpi = 300
)
