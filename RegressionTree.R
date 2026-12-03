
# ==========================================
# INSTALL PACKAGES (RUN ONLY IF NEEDED)
# ==========================================

# install.packages("rpart")
# install.packages("rpart.plot")
# install.packages("ggplot2")
# install.packages("patchwork")


# ==========================================
# LOAD LIBRARIES
# ==========================================

library(rpart)
library(rpart.plot)
library(ggplot2)
library(patchwork)


# ==========================================
# READ DATASET
# ==========================================

sleep_data <- read.csv(
  "C:/Users/bmani/Downloads/sleep_debt_screen_time.csv"
)

# Convert blue light filter into a categorical factor
sleep_data$blue_light_filter <- as.factor(
  sleep_data$blue_light_filter
)


# ==========================================
# SET SEED AND SPLIT DATA
# ==========================================

set.seed(2026)

train_rows <- sample(
  seq_len(nrow(sleep_data)),
  size = floor(0.80 * nrow(sleep_data))
)

train_data <- sleep_data[train_rows, ]
test_data <- sleep_data[-train_rows, ]


# ==========================================
# MODEL 1: SLEEP EFFICIENCY REGRESSION TREE
# ==========================================

sleep_tree_fit <- rpart(
  sleep_efficiency_pct ~
    screen_time_before_bed_min +
    physical_activity_min +
    ambient_noise_db +
    caffeine_intake_mg +
    blue_light_filter,
  data = train_data,
  method = "anova",
  control = rpart.control(
    cp = 0.001,
    minsplit = 20
  )
)

print(sleep_tree_fit)


# ==========================================
# MODEL 2: NEXT-DAY FATIGUE REGRESSION TREE
# ==========================================

fatigue_tree_fit <- rpart(
  next_day_fatigue_score ~
    screen_time_before_bed_min +
    physical_activity_min +
    ambient_noise_db +
    caffeine_intake_mg +
    blue_light_filter,
  data = train_data,
  method = "anova",
  control = rpart.control(
    cp = 0.001,
    minsplit = 20
  )
)

print(fatigue_tree_fit)


# ==========================================
# PLOT 1: SLEEP EFFICIENCY TREE
# ==========================================

rpart.plot(
  sleep_tree_fit,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  main = "Regression Tree: Sleep Efficiency"
)


# ==========================================
# PLOT 2: SLEEP EFFICIENCY VARIABLE IMPORTANCE
# ==========================================

sleep_importance <- data.frame(
  Variable = names(sleep_tree_fit$variable.importance),
  Importance = as.numeric(
    sleep_tree_fit$variable.importance
  )
)

ggplot(
  sleep_importance,
  aes(
    x = reorder(Variable, Importance),
    y = Importance
  )
) +
  geom_col(
    fill = "#7E57C2",
    width = 0.7
  ) +
  coord_flip() +
  labs(
    title = "Variable Importance: Sleep Efficiency",
    x = "Independent Variables",
    y = "Importance"
  ) +
  theme_minimal()


# ==========================================
# PLOT 3: NEXT-DAY FATIGUE TREE
# ==========================================

rpart.plot(
  fatigue_tree_fit,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  main = "Regression Tree: Next-Day Fatigue"
)


# ==========================================
# PLOT 4: NEXT-DAY FATIGUE VARIABLE IMPORTANCE
# ==========================================

fatigue_importance <- data.frame(
  Variable = names(fatigue_tree_fit$variable.importance),
  Importance = as.numeric(
    fatigue_tree_fit$variable.importance
  )
)

ggplot(
  fatigue_importance,
  aes(
    x = reorder(Variable, Importance),
    y = Importance
  )
) +
  geom_col(
    fill = "#E67E22",
    width = 0.7
  ) +
  coord_flip() +
  labs(
    title = "Variable Importance: Next-Day Fatigue",
    x = "Independent Variables",
    y = "Importance"
  ) +
  theme_minimal()


# ==========================================
# VARIABLE IMPORTANCE TABLES
# ==========================================

# Sleep Efficiency Variable Importance

sleep_importance <- data.frame(
  Variable = names(sleep_tree_fit$variable.importance),
  Importance = as.numeric(
    sleep_tree_fit$variable.importance
  )
)

sleep_importance <- sleep_importance[
  order(-sleep_importance$Importance),
]

print(sleep_importance)


# ------------------------------------------
# NEXT-DAY FATIGUE VARIABLE IMPORTANCE
# ------------------------------------------

fatigue_importance <- data.frame(
  Variable = names(fatigue_tree_fit$variable.importance),
  Importance = as.numeric(
    fatigue_tree_fit$variable.importance
  )
)

fatigue_importance <- fatigue_importance[
  order(-fatigue_importance$Importance),
]

print(fatigue_importance)


# ==========================================
# PREDICTIONS
# ==========================================

sleep_predictions <- predict(
  sleep_tree_fit,
  newdata = test_data
)

fatigue_predictions <- predict(
  fatigue_tree_fit,
  newdata = test_data
)


# ==========================================
# SLEEP EFFICIENCY METRICS
# ==========================================

sleep_actual <- test_data$sleep_efficiency_pct

# RMSE
sleep_rmse <- sqrt(
  mean((sleep_actual - sleep_predictions)^2)
)

# MAE
sleep_mae <- mean(
  abs(sleep_actual - sleep_predictions)
)

# R-squared
sleep_rsq <- 1 -
  sum((sleep_actual - sleep_predictions)^2) /
  sum((sleep_actual - mean(sleep_actual))^2)


# ==========================================
# NEXT-DAY FATIGUE METRICS
# ==========================================

fatigue_actual <- test_data$next_day_fatigue_score

# RMSE
fatigue_rmse <- sqrt(
  mean((fatigue_actual - fatigue_predictions)^2)
)

# MAE
fatigue_mae <- mean(
  abs(fatigue_actual - fatigue_predictions)
)

# R-squared
fatigue_rsq <- 1 -
  sum((fatigue_actual - fatigue_predictions)^2) /
  sum((fatigue_actual - mean(fatigue_actual))^2)


# ==========================================
# MODEL RESULTS TABLE
# ==========================================

regression_tree_results <- data.frame(
  Model = c(
    "Sleep Efficiency Regression Tree",
    "Next-Day Fatigue Regression Tree"
  ),
  RMSE = c(
    sleep_rmse,
    fatigue_rmse
  ),
  MAE = c(
    sleep_mae,
    fatigue_mae
  ),
  R_squared = c(
    sleep_rsq,
    fatigue_rsq
  )
)

# Round results to 4 decimal places
regression_tree_results[, 2:4] <-
  round(
    regression_tree_results[, 2:4],
    4
  )

# Print results
print(regression_tree_results)


# ==========================================
# PRINT INDIVIDUAL RMSE VALUES
# ==========================================

cat(
  "Sleep Efficiency RMSE:",
  sleep_rmse,
  "\n"
)

cat(
  "Next-Day Fatigue RMSE:",
  fatigue_rmse,
  "\n"
)


# ==========================================
# ACTUAL VS. PREDICTED GRAPH DATA
# ==========================================

# Sleep Efficiency graph data

sleep_plot_data <- data.frame(
  Actual = test_data$sleep_efficiency_pct,
  Predicted = as.numeric(sleep_predictions)
)

# Next-Day Fatigue graph data

fatigue_plot_data <- data.frame(
  Actual = test_data$next_day_fatigue_score,
  Predicted = as.numeric(fatigue_predictions)
)


# ==========================================
# GRAPH 1: ACTUAL VS. PREDICTED SLEEP EFFICIENCY
# ==========================================

sleep_graph <- ggplot(
  sleep_plot_data,
  aes(
    x = Actual,
    y = Predicted
  )
) +
  geom_point(
    color = "#7E57C2",
    size = 2,
    alpha = 0.7
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed",
    linewidth = 1
  ) +
  labs(
    title = "Actual vs. Predicted Sleep Efficiency",
    x = "Actual Sleep Efficiency (%)",
    y = "Predicted Sleep Efficiency (%)"
  ) +
  theme_minimal()


# ==========================================
# GRAPH 2: ACTUAL VS. PREDICTED NEXT-DAY FATIGUE
# ==========================================

fatigue_graph <- ggplot(
  fatigue_plot_data,
  aes(
    x = Actual,
    y = Predicted
  )
) +
  geom_point(
    color = "#E67E22",
    size = 2,
    alpha = 0.7
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed",
    linewidth = 1
  ) +
  labs(
    title = "Actual vs. Predicted Next-Day Fatigue",
    x = "Actual Fatigue Score",
    y = "Predicted Fatigue Score"
  ) +
  theme_minimal()


# ==========================================
# DISPLAY BOTH ACTUAL VS. PREDICTED GRAPHS
# ==========================================

nrow(sleep_data)
sleep_graph + fatigue_graph
