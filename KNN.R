library(tidyverse)
library(ggplot2)
library(tidymodels)
library(kknn)

# Load shared datasets
shared_data <- readRDS("shared_datasets.rds")
colSums(is.na(shared_data$train_data))

train_data <- shared_data$train_data
validation_data <- shared_data$validation_data
test_data <- shared_data$test_data

# Use existing KNN variable names
train <- train_data
val <- validation_data
test <- test_data
# Predictor variables
predictors <- c(
  "screen_time_before_bed_min",
  "caffeine_intake_mg",
  "physical_activity_min",
  "ambient_noise_db",
  "blue_light_filter_on"
)

# Permutation variable importance function
permutation_importance <- function(model, data, outcome) {
  
  set.seed(2026)
  
  # Calculate original RMSE
  original_preds <- predict(model, new_data = data)$.pred
  
  original_rmse <- rmse_vec(
    truth = data[[outcome]],
    estimate = original_preds
  )
  
  # Calculate importance for each predictor
  importance <- sapply(predictors, function(variable) {
    
    results <- replicate(30, {
      
      shuffled_data <- data
      
      # Shuffle one predictor
      shuffled_data[[variable]] <- sample(data[[variable]])
      
      # Predict with shuffled data
      shuffled_preds <- predict(
        model,
        new_data = shuffled_data
      )$.pred
      
      # Calculate new RMSE
      shuffled_rmse <- rmse_vec(
        truth = data[[outcome]],
        estimate = shuffled_preds
      )
      
      shuffled_rmse - original_rmse
    })
    
    mean(results)
  })
  
  data.frame(
    Variable = predictors,
    Importance = as.numeric(importance)
  ) |>
    arrange(desc(Importance))
}
# create recipe
rec <- recipe(
  sleep_efficiency_pct ~
    screen_time_before_bed_min +
    caffeine_intake_mg +
    physical_activity_min +
    ambient_noise_db +
    blue_light_filter_on,
  data = train
) |>
  step_dummy(all_nominal_predictors()) |>
  step_normalize(all_numeric_predictors())
# choosing best k
val_rmse <- function(k, rec, outcome) {
  
  model <- nearest_neighbor(
    mode = "regression",
    neighbors = k,
    weight_func = "rectangular"
  ) |>
    set_engine("kknn")
  
  fitted <- workflow() |>
    add_recipe(rec) |>
    add_model(model) |>
    fit(data = train)
  
  preds <- augment(fitted, new_data = val)
  
  rmse_vec(
    truth = preds[[outcome]],
    estimate = preds$.pred
  )
}

ks <- c(1,2,3,5,10,15,20,25,30,35,40,45,50,55,60,65,70,75,80,85,90)

errors <- sapply(
  ks, val_rmse,
  rec = rec,
  outcome = "sleep_efficiency_pct"
)

best_k <- ks[which.min(errors)]
sleep_best_k <- best_k
sleep_val_rmse <- min(errors)
best_k
k_results <- data.frame(
  K = ks,
  RMSE = errors
)

ggplot(k_results, aes(x = K, y = RMSE)) +
  geom_line(color = "blue") +
  geom_point(color = "blue", size = 2) +
  geom_vline(
    xintercept = best_k,
    linetype = "dashed",
    color = "pink"
  ) +
  labs(
    title = "Sleep Efficiency: K vs Validation RMSE",
    x = "Number of Neighbors (K)",
    y = "Validation RMSE"
  ) +
  theme_minimal()

ggsave(
  "KNN_Regression/sleep_efficiency_k_selection.png",
  width = 8,
  height = 6,
  dpi = 300
)


# Fit final model and test
final_model <- nearest_neighbor(
  mode = "regression",
  neighbors = best_k,
  weight_func = "rectangular"
) |>
  set_engine("kknn")

final_fit <- workflow() |>
  add_recipe(rec) |>
  add_model(final_model) |>
  fit(data = train)

test_preds <- augment(
  final_fit,
  new_data = test
)

sleep_test_rmse <- rmse(
  test_preds,
  truth = sleep_efficiency_pct,
  estimate = .pred
)$.estimate

ggplot(test_preds,
       aes(x = sleep_efficiency_pct, y = .pred)) +
  geom_point(alpha = 0.5) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "pink"
  ) +
  coord_equal(
    xlim = c(0, 100),
    ylim = c(0, 100),
    expand = FALSE
  ) +
  labs(
    title = "KNN: Actual vs Predicted Sleep Efficiency",
    x = "Actual Sleep Efficiency (%)",
    y = "Predicted Sleep Efficiency (%)"
  ) +
  theme_minimal()

ggsave(
  "KNN_Regression/sleep_efficiency_predictions.png",
  width = 8,
  height = 6,
  dpi = 300
)
# Sleep efficiency variable importance
sleep_importance <- permutation_importance(
  model = final_fit,
  data = test,
  outcome = "sleep_efficiency_pct"
)

print(sleep_importance)

ggplot(sleep_importance,
       aes(x = reorder(Variable, Importance),
           y = Importance)) +
  geom_col(fill = "blue") +
  coord_flip() +
  labs(
    title = "KNN Variable Importance: Sleep Efficiency",
    x = "Predictor",
    y = "Increase in RMSE"
  ) +
  theme_bw()

ggsave(
  "KNN_Regression/sleep_efficiency_importance.png",
  width = 8,
  height = 6,
  dpi = 300,
  bg = "white"
)

write_csv(
  sleep_importance,
  "KNN_Regression/sleep_efficiency_importance.csv"
)
# create recipe
rec <- recipe(
  next_day_fatigue_score ~
    screen_time_before_bed_min +
    caffeine_intake_mg +
    physical_activity_min +
    ambient_noise_db +
    blue_light_filter_on,
  data = train
) |>
  step_dummy(all_nominal_predictors()) |>
  step_normalize(all_numeric_predictors())

ks <- c(1,2,3,5,10,15,20,25,30,35,40,45,50,55,60,65,70,75,80,85,90)

errors <- sapply(
  ks, val_rmse,
  rec = rec,
  outcome = "next_day_fatigue_score"
)

best_k <- ks[which.min(errors)]
fatigue_best_k <- best_k
fatigue_val_rmse <- min(errors)
best_k
k_results <- data.frame(
  K = ks,
  RMSE = errors
)
ggplot(k_results, aes(x = K, y = RMSE)) +
  geom_line(color = "blue") +
  geom_point(color = "blue", size = 2) +
  geom_vline(
    xintercept = best_k,
    linetype = "dashed",
    color = "pink"
  ) +
  labs(
    title = "Next Day Fatigue score: K vs Validation RMSE",
    x = "Number of Neighbors (K)",
    y = "Validation RMSE"
  ) +
  theme_minimal()

ggsave(
  "KNN_Regression/next_day_fatigue_score_k_selection.png",
  width = 8,
  height = 6,
  dpi = 300
)
# Fit final model and test
final_model <- nearest_neighbor(
  mode = "regression",
  neighbors = best_k,
  weight_func = "rectangular"
) |>
  set_engine("kknn")

final_fit <- workflow() |>
  add_recipe(rec) |>
  add_model(final_model) |>
  fit(data = train)

test_preds <- augment(
  final_fit,
  new_data = test
)

fatigue_score_test_rmse <- rmse(
  test_preds,
  truth = next_day_fatigue_score,
  estimate = .pred
)$.estimate
ggplot(test_preds,
       aes(x = next_day_fatigue_score, y = .pred)) +
  geom_point(alpha = 0.5) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "purple"
  ) +
  coord_equal(
    xlim = c(0, 10),
    ylim = c(0, 10),
    expand = FALSE
  ) +
  labs(
    title = "KNN: Actual vs Predicted Next Day Fatigue Score",
    x = "Actual Next Day Fatigue Score",
    y = "Predicted Next Day Fatigue Score"
  ) +
  theme_minimal()

ggsave(
  "KNN_Regression/next_day_fatigue_predictions.png",
  width = 8,
  height = 6,
  dpi = 300
)

# Next-day fatigue variable importance
fatigue_importance <- permutation_importance(
  model = final_fit,
  data = test,
  outcome = "next_day_fatigue_score"
)

print(fatigue_importance)

ggplot(fatigue_importance,
       aes(x = reorder(Variable, Importance),
           y = Importance)) +
  geom_col(fill = "purple") +
  coord_flip() +
  labs(
    title = "KNN Variable Importance: Next-Day Fatigue",
    x = "Predictor",
    y = "Increase in RMSE"
  ) +
  theme_bw()

ggsave(
  "KNN_Regression/next_day_fatigue_importance.png",
  width = 8,
  height = 6,
  dpi = 300,
  bg = "white"
)

write_csv(
  fatigue_importance,
  "KNN_Regression/next_day_fatigue_importance.csv"
)

# Combine KNN regression results
knn_results <- data.frame(
  Outcome = c("Sleep Efficiency", "Next-Day Fatigue"),
  Best_K = c(sleep_best_k, fatigue_best_k),
  Validation_RMSE = c(sleep_val_rmse, fatigue_val_rmse),
  Testing_RMSE = c(sleep_test_rmse, fatigue_score_test_rmse)
)

print(knn_results)

# Save results to CSV
write_csv(
  knn_results,
  "KNN_Regression/knn_results.csv"
)
