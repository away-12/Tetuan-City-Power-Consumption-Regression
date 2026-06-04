library(tidyverse)
library(lubridate)
library(ranger)
library(xgboost)
library(glmnet)
library(gridExtra)
library(janitor)

getwd()
set.seed(2026)

data_file <- "/Users/aryawayal/Desktop/stat 385 final proj/Tetuan City power consumption.csv"

# LOAD AND CLEAN DATA
# This section reads the dataset, cleans column names, fixes dates, and removes duplicates
raw <- read_csv(data_file, col_types = cols())
raw <- janitor::clean_names(raw)
# Convert the date_time column from text into a real date/time format
raw$date_time <- as.POSIXct(
  raw$date_time,
  format = "%m/%d/%Y %H:%M",
  tz = "UTC"
)

raw <- unique(raw)

# 2. CREATE EDA VARIABLES
# These variables help us explore patterns by hour, day, weekend, and season
df_eda <- raw
df_eda$hour <- hour(df_eda$date_time)

df_eda$dow <- wday(
  df_eda$date_time,
  label = TRUE,
  week_start = 1
)

df_eda$is_weekend <- as.integer(df_eda$dow %in% c("Sat", "Sun"))

df_eda$doy <- yday(df_eda$date_time)

# EDA PLOTS
# These plots help us understand the data before building models
# Time series plot for Zone 1
p_ts_zone1 <- ggplot(df_eda, aes(date_time, zone_1_power_consumption)) +
  geom_line(colour = "steelblue") +
  labs(
    title = "Zone 1 consumption — 2017",
    x = "Date",
    y = "kW"
  )

print(p_ts_zone1)

# Find the average power use for each hour in each zone
hourly_z1 <- aggregate(
  zone_1_power_consumption ~ hour,
  data = df_eda,
  FUN = mean
)

hourly_z2 <- aggregate(
  zone_2_power_consumption ~ hour,
  data = df_eda,
  FUN = mean
)

hourly_z3 <- aggregate(
  zone_3_power_consumption ~ hour,
  data = df_eda,
  FUN = mean
)
# Combine the hourly averages for all three zones into one table for plotting
hourly <- data.frame(
  hour = c(hourly_z1$hour, hourly_z2$hour, hourly_z3$hour),
  zone = c(
    rep("zone_1_power_consumption", nrow(hourly_z1)),
    rep("zone_2_power_consumption", nrow(hourly_z2)),
    rep("zone_3_power_consumption", nrow(hourly_z3))
  ),
  kw = c(
    hourly_z1$zone_1_power_consumption,
    hourly_z2$zone_2_power_consumption,
    hourly_z3$zone_3_power_consumption
  )
)
# Plot average hourly power use for each zone
p_hourly <- ggplot(hourly, aes(hour, kw, colour = zone)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Average hourly load by zone",
    x = "Hour",
    y = "kW"
  )

print(p_hourly)

# Compare power use on weekdays vs weekends for all three zones
wk_z1 <- data.frame(
  grp = ifelse(df_eda$is_weekend == 1, "Weekend", "Weekday"),
  zone = "zone_1_power_consumption",
  kw = df_eda$zone_1_power_consumption
)

wk_z2 <- data.frame(
  grp = ifelse(df_eda$is_weekend == 1, "Weekend", "Weekday"),
  zone = "zone_2_power_consumption",
  kw = df_eda$zone_2_power_consumption
)

wk_z3 <- data.frame(
  grp = ifelse(df_eda$is_weekend == 1, "Weekend", "Weekday"),
  zone = "zone_3_power_consumption",
  kw = df_eda$zone_3_power_consumption
)

wk <- rbind(wk_z1, wk_z2, wk_z3)

p_wk <- ggplot(wk, aes(grp, kw, fill = grp)) +
  geom_boxplot(outlier.size = 0.5) +
  facet_wrap(~zone, nrow = 1) +
  labs(
    title = "Weekday vs weekend",
    x = "",
    y = "kW"
  ) +
  guides(fill = "none")

print(p_wk)

# Check how temperature relates to Zone 1 power use
p_temp <- ggplot(df_eda, aes(temperature, zone_1_power_consumption)) +
  geom_point(alpha = 0.15, size = 0.7) +
  geom_smooth(method = "loess", se = FALSE, colour = "red") +
  labs(
    title = "Temperature vs Zone 1",
    x = "°C",
    y = "kW"
  )

print(p_temp)

# a heatmap to see which numeric variables move together
numeric_cols <- sapply(df_eda, is.numeric)
numeric_data <- df_eda[, numeric_cols]

corr_matrix <- cor(numeric_data, use = "complete.obs")

corr_df <- as.data.frame(as.table(corr_matrix))
names(corr_df) <- c("v1", "v2", "r")

p_corr <- ggplot(corr_df, aes(v1, v2, fill = r)) +
  geom_tile() +
  scale_fill_gradient2(
    limits = c(-1, 1),
    midpoint = 0,
    low = "orange",
    mid = "grey",
    high = "steelblue"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(
    title = "Correlation heat-map",
    x = "",
    y = ""
  )

print(p_corr)

# EXTRA EDA OUTPUTS
# These tables give summary statistics and missing value checks for the report
eda_summary <- data.frame(
  n_rows = nrow(df_eda),
  start_date = min(df_eda$date_time, na.rm = TRUE),
  end_date = max(df_eda$date_time, na.rm = TRUE),
  
  mean_zone1 = mean(df_eda$zone_1_power_consumption, na.rm = TRUE),
  sd_zone1 = sd(df_eda$zone_1_power_consumption, na.rm = TRUE),
  min_zone1 = min(df_eda$zone_1_power_consumption, na.rm = TRUE),
  max_zone1 = max(df_eda$zone_1_power_consumption, na.rm = TRUE),
  
  mean_zone2 = mean(df_eda$zone_2_power_consumption, na.rm = TRUE),
  sd_zone2 = sd(df_eda$zone_2_power_consumption, na.rm = TRUE),
  min_zone2 = min(df_eda$zone_2_power_consumption, na.rm = TRUE),
  max_zone2 = max(df_eda$zone_2_power_consumption, na.rm = TRUE),
  
  mean_zone3 = mean(df_eda$zone_3_power_consumption, na.rm = TRUE),
  sd_zone3 = sd(df_eda$zone_3_power_consumption, na.rm = TRUE),
  min_zone3 = min(df_eda$zone_3_power_consumption, na.rm = TRUE),
  max_zone3 = max(df_eda$zone_3_power_consumption, na.rm = TRUE),
  
  mean_temperature = mean(df_eda$temperature, na.rm = TRUE),
  sd_temperature = sd(df_eda$temperature, na.rm = TRUE),
  mean_humidity = mean(df_eda$humidity, na.rm = TRUE),
  sd_humidity = sd(df_eda$humidity, na.rm = TRUE),
  mean_wind_speed = mean(df_eda$wind_speed, na.rm = TRUE),
  sd_wind_speed = sd(df_eda$wind_speed, na.rm = TRUE)
)

print(eda_summary)

# Missing value summary
missing_summary <- data.frame(
  variable = names(df_eda),
  missing_count = colSums(is.na(df_eda))
)

print(missing_summary)
# FEATURE ENGINEERING
# This section creates new variables that may help the models predict power use
df <- raw

df$sin_hour <- sin(2 * pi * hour(df$date_time) / 24)
df$cos_hour <- cos(2 * pi * hour(df$date_time) / 24)

df$sin_doy <- sin(2 * pi * yday(df$date_time) / 365.25)
df$cos_doy <- cos(2 * pi * yday(df$date_time) / 365.25)

df$log_gdf <- log1p(df$general_diffuse_flows)
df$log_df <- log1p(df$diffuse_flows)

df$is_weekend <- as.integer(
  wday(df$date_time, week_start = 1) %in% c(6, 7)
)

df$is_ramadan <- as.integer(
  as.Date(df$date_time) >= as.Date("2017-05-27") &
    as.Date(df$date_time) <= as.Date("2017-06-24")
)

keep_cols <- c(
  "date_time",
  "zone_1_power_consumption",
  "zone_2_power_consumption",
  "zone_3_power_consumption",
  "temperature",
  "humidity",
  "wind_speed",
  "log_gdf",
  "log_df",
  "sin_hour",
  "cos_hour",
  "sin_doy",
  "cos_doy",
  "is_weekend",
  "is_ramadan"
)

df <- df[, keep_cols]

# TRAIN / TEST SPLIT

split_pt <- as.POSIXct("2017-11-01", tz = "UTC")

train <- df[df$date_time < split_pt, ]
test <- df[df$date_time >= split_pt, ]

y_cols <- c(
  "zone_1_power_consumption",
  "zone_2_power_consumption",
  "zone_3_power_consumption"
)

x_cols <- setdiff(names(train), c(y_cols, "date_time"))

X_train <- model.matrix(~ 0 + ., train[, x_cols])
X_test <- model.matrix(~ 0 + ., test[, x_cols])


# Train/test summary
split_summary <- data.frame(
  dataset = c("Training set", "Test set"),
  start_date = c(min(train$date_time), min(test$date_time)),
  end_date = c(max(train$date_time), max(test$date_time)),
  n_rows = c(nrow(train), nrow(test))
)

print(split_summary)

# METRIC FUNCTION
# This function calculates the main performance metrics for each model
metrics_fun <- function(pred, truth) {
  
  rmse <- sqrt(mean((pred - truth)^2))
  mae <- mean(abs(pred - truth))
  mape <- mean(abs((pred - truth) / truth)) * 100
  r2 <- 1 - sum((pred - truth)^2) / sum((truth - mean(truth))^2)
  
  out <- c(
    RMSE = rmse,
    MAE = mae,
    MAPE = mape,
    R2 = r2
  )
  
  return(out)
}

# LINEAR FAMILY MODELS
# This section fits OLS, Polynomial OLS, Ridge, and Lasso for each zone
linear_preds <- data.frame()
linear_tuning_details <- data.frame()

for (zone in y_cols) {
  
  y_tr <- train[[zone]]
  y_te <- test[[zone]]
  
  z <- gsub("zone_|_power_consumption", "", zone)
  zone_label <- paste0("Z", z)
  
  d_tr <- data.frame(y = y_tr, train[, x_cols])
  d_te <- data.frame(test[, x_cols])
  
  # OLS model
  ols <- lm(y ~ ., data = d_tr)
  
  ols_coef <- as.data.frame(summary(ols)$coefficients)
  ols_coef$variable <- rownames(ols_coef)
  rownames(ols_coef) <- NULL
  ols_coef$zone <- zone_label
  ols_coef$model <- "OLS"
  
  print(ols_coef)
  
  # Polynomial OLS model
  d_tr_poly <- d_tr
  d_te_poly <- d_te
  
  d_tr_poly$temp_sq <- train$temperature^2
  d_tr_poly$hum_sq <- train$humidity^2
  
  d_te_poly$temp_sq <- test$temperature^2
  d_te_poly$hum_sq <- test$humidity^2
  
  poly <- lm(y ~ ., data = d_tr_poly)
  
  poly_coef <- as.data.frame(summary(poly)$coefficients)
  poly_coef$variable <- rownames(poly_coef)
  rownames(poly_coef) <- NULL
  poly_coef$zone <- zone_label
  poly_coef$model <- "PolyOLS"
  
  print(poly_coef)
  
  # Ridge regression
  ridge <- cv.glmnet(
    X_train,
    y_tr,
    alpha = 0,
    nfolds = 10
  )
  
  # Lasso regression
  lasso <- cv.glmnet(
    X_train,
    y_tr,
    alpha = 1,
    nfolds = 10
  )
  
  # Ridge/Lasso tuning details
  tuning_now <- data.frame(
    zone = zone_label,
    model = c("Ridge", "Lasso"),
    alpha = c(0, 1),
    lambda_min = c(ridge$lambda.min, lasso$lambda.min),
    lambda_1se = c(ridge$lambda.1se, lasso$lambda.1se)
  )
  
  linear_tuning_details <- rbind(linear_tuning_details, tuning_now)
  
  # Ridge coefficients
  ridge_coef_matrix <- as.matrix(coef(ridge, s = "lambda.min"))
  
  ridge_coef <- data.frame(
    variable = rownames(ridge_coef_matrix),
    coefficient = as.numeric(ridge_coef_matrix),
    zone = zone_label,
    model = "Ridge"
  )
  
  print(ridge_coef)
  
  # Lasso coefficients
  lasso_coef_matrix <- as.matrix(coef(lasso, s = "lambda.min"))
  
  lasso_coef <- data.frame(
    variable = rownames(lasso_coef_matrix),
    coefficient = as.numeric(lasso_coef_matrix),
    zone = zone_label,
    model = "Lasso"
  )
  
  print(lasso_coef)
  
  # Predictions
  pred_ols <- predict(ols, d_te)
  pred_poly <- predict(poly, d_te_poly)
  pred_ridge <- as.vector(predict(ridge, X_test, s = "lambda.min"))
  pred_lasso <- as.vector(predict(lasso, X_test, s = "lambda.min"))
  
  
  # Store predictions
  temp_ols <- data.frame(
    date_time = test$date_time,
    truth = y_te,
    pred = pred_ols,
    method = "OLS",
    zone = zone_label
  )
  
  temp_poly <- data.frame(
    date_time = test$date_time,
    truth = y_te,
    pred = pred_poly,
    method = "PolyOLS",
    zone = zone_label
  )
  
  temp_ridge <- data.frame(
    date_time = test$date_time,
    truth = y_te,
    pred = pred_ridge,
    method = "Ridge",
    zone = zone_label
  )
  
  temp_lasso <- data.frame(
    date_time = test$date_time,
    truth = y_te,
    pred = pred_lasso,
    method = "Lasso",
    zone = zone_label
  )
  
  linear_preds <- rbind(
    linear_preds,
    temp_ols,
    temp_poly,
    temp_ridge,
    temp_lasso
  )
}

print(linear_tuning_details)

# Linear metrics
linear_methods <- unique(linear_preds$method)
linear_zones <- unique(linear_preds$zone)

linear_metrics <- data.frame()

for (z in linear_zones) {
  for (m in linear_methods) {
    
    sub <- linear_preds[linear_preds$zone == z & linear_preds$method == m, ]
    
    metric_values <- metrics_fun(sub$pred, sub$truth)
    
    temp_metrics <- data.frame(
      method = m,
      zone = z,
      RMSE = metric_values["RMSE"],
      MAE = metric_values["MAE"],
      MAPE = metric_values["MAPE"],
      R2 = metric_values["R2"]
    )
    
    linear_metrics <- rbind(linear_metrics, temp_metrics)
  }
}

linear_metrics <- linear_metrics[order(linear_metrics$zone, linear_metrics$RMSE), ]

print(linear_metrics)

# ENSEMBLE MODELS: RANDOM FOREST AND XGBOOST

ensemble_preds <- data.frame()
ensemble_tuning_details <- data.frame()

for (zone in y_cols) {
  
  y_tr <- train[[zone]]
  y_te <- test[[zone]]
  
  z <- gsub("zone_|_power_consumption", "", zone)
  zone_label <- paste0("Z", z)
  
  
  # Random Forest tuning
  n_feat <- ncol(X_train)
  
  mtry_grid <- floor(c(sqrt(n_feat), n_feat / 3, n_feat / 2))
  mtry_grid <- pmax(1, mtry_grid)
  mtry_grid <- unique(mtry_grid[mtry_grid <= n_feat])
  
  oob <- numeric(length(mtry_grid))
  
  for (i in seq_along(mtry_grid)) {
    
    m <- mtry_grid[i]
    
    rf_tmp <- ranger(
      x = as.data.frame(X_train),
      y = y_tr,
      num.trees = 200,
      mtry = m,
      respect.unordered.factors = "ignore"
    )
    
    oob[i] <- rf_tmp$prediction.error
  }
  
  rf_tuning <- data.frame(
    zone = zone_label,
    model = "Random Forest",
    mtry = mtry_grid,
    oob_error = oob
  )
  
  print(rf_tuning)
  
  best_mtry <- mtry_grid[which.min(oob)]
  
  
  # Final Random Forest model
  rf <- ranger(
    x = as.data.frame(X_train),
    y = y_tr,
    num.trees = 500,
    mtry = best_mtry,
    importance = "impurity"
  )
  
  rf_pred <- predict(rf, as.data.frame(X_test))$predictions
  
  
  # Random Forest variable importance
  rf_importance <- data.frame(
    variable = names(rf$variable.importance),
    importance = as.numeric(rf$variable.importance),
    zone = zone_label,
    model = "Random Forest"
  )
  
  rf_importance <- rf_importance[
    order(-rf_importance$importance),
  ]
  
  print(rf_importance)
  
  # XGBoost tuning
  dtrain <- xgb.DMatrix(X_train, label = y_tr)
  dtest <- xgb.DMatrix(X_test)
  
  xgb_grid <- expand.grid(
    eta = c(0.05, 0.1),
    max_depth = c(4, 6)
  )
  
  best_rmse <- Inf
  best_params <- NULL
  best_n <- 100
  
  xgb_tuning_all <- data.frame()
  
  for (i in seq_len(nrow(xgb_grid))) {
    
    p <- list(
      objective = "reg:squarederror",
      eta = xgb_grid$eta[i],
      max_depth = xgb_grid$max_depth[i],
      subsample = 0.8,
      colsample_bytree = 0.8
    )
    
    cv <- xgb.cv(
      params = p,
      data = dtrain,
      nrounds = 500,
      nfold = 5,
      metrics = "rmse",
      early_stopping_rounds = 20,
      verbose = 0
    )
    
    rmse_vec <- cv$evaluation_log$test_rmse_mean
    n_best <- which.min(rmse_vec)
    
    tuning_row <- data.frame(
      zone = zone_label,
      model = "XGBoost",
      eta = xgb_grid$eta[i],
      max_depth = xgb_grid$max_depth[i],
      best_nrounds = n_best,
      cv_rmse = rmse_vec[n_best]
    )
    
    xgb_tuning_all <- rbind(xgb_tuning_all, tuning_row)
    
    if (rmse_vec[n_best] < best_rmse) {
      best_rmse <- rmse_vec[n_best]
      best_params <- p
      best_n <- n_best
    }
  }
  
  print(xgb_tuning_all)
  
  
  # Final XGBoost model
  xgb <- xgb.train(
    params = best_params,
    data = dtrain,
    nrounds = best_n,
    verbose = 0
  )
  
  xgb_pred <- predict(xgb, dtest)
  
  
  # XGBoost variable importance
  xgb_importance <- xgb.importance(
    feature_names = colnames(X_train),
    model = xgb
  )
  
  print(xgb_importance)
  
  
  # Selected tuning
  tuning_now <- data.frame(
    zone = zone_label,
    model = c("Random Forest", "XGBoost"),
    selected_parameter = c(
      paste0("mtry = ", best_mtry),
      paste0(
        "eta = ", best_params$eta,
        ", max_depth = ", best_params$max_depth,
        ", nrounds = ", best_n
      )
    )
  )
  
  ensemble_tuning_details <- rbind(
    ensemble_tuning_details,
    tuning_now
  )
  # Store predictions
  temp_rf <- data.frame(
    date_time = test$date_time,
    truth = y_te,
    pred = rf_pred,
    method = "RF",
    zone = zone_label
  )
  
  temp_xgb <- data.frame(
    date_time = test$date_time,
    truth = y_te,
    pred = xgb_pred,
    method = "XGB",
    zone = zone_label
  )
  
  ensemble_preds <- rbind(
    ensemble_preds,
    temp_rf,
    temp_xgb
  )
}

print(ensemble_tuning_details)

# Ensemble metrics
ensemble_methods <- unique(ensemble_preds$method)
ensemble_zones <- unique(ensemble_preds$zone)

ensemble_metrics <- data.frame()

for (z in ensemble_zones) {
  for (m in ensemble_methods) {
    
    sub <- ensemble_preds[
      ensemble_preds$zone == z & ensemble_preds$method == m,
    ]
    
    metric_values <- metrics_fun(sub$pred, sub$truth)
    
    temp_metrics <- data.frame(
      method = m,
      zone = z,
      RMSE = metric_values["RMSE"],
      MAE = metric_values["MAE"],
      MAPE = metric_values["MAPE"],
      R2 = metric_values["R2"]
    )
    
    ensemble_metrics <- rbind(ensemble_metrics, temp_metrics)
  }
}

ensemble_metrics <- ensemble_metrics[
  order(ensemble_metrics$zone, ensemble_metrics$RMSE),
]

print(ensemble_metrics)

# MASTER MODEL COMPARISON
# Combined all model predictions and compare every model in one table
all_preds <- rbind(linear_preds, ensemble_preds)

all_methods <- unique(all_preds$method)
all_zones <- unique(all_preds$zone)

master <- data.frame()

for (z in all_zones) {
  for (m in all_methods) {
    
    sub <- all_preds[
      all_preds$zone == z & all_preds$method == m,
    ]
    
    metric_values <- metrics_fun(sub$pred, sub$truth)
    
    temp_metrics <- data.frame(
      method = m,
      zone = z,
      RMSE = metric_values["RMSE"],
      MAE = metric_values["MAE"],
      MAPE = metric_values["MAPE"],
      R2 = metric_values["R2"]
    )
    
    master <- rbind(master, temp_metrics)
  }
}

master <- master[order(master$zone, master$RMSE), ]

print(master)

# DOUBLE-CHECK ZONE 3 R-SQUARED VALUES
# This manually checked why some Zone 3 R2 values are negative
z3_check <- all_preds[all_preds$zone == "Z3", ]
z3_manual_check <- data.frame()
for (m in unique(z3_check$method)) {
  
  sub <- z3_check[z3_check$method == m, ]
  
  sse <- sum((sub$pred - sub$truth)^2)
  sst <- sum((sub$truth - mean(sub$truth))^2)
  r2_manual <- 1 - sse / sst
  
  baseline_rmse <- sqrt(mean((mean(sub$truth) - sub$truth)^2))
  model_rmse <- sqrt(mean((sub$pred - sub$truth)^2))
  
  check_row <- data.frame(
    method = m,
    model_rmse = model_rmse,
    baseline_mean_rmse = baseline_rmse,
    SSE = sse,
    SST = sst,
    manual_R2 = r2_manual
  )
  
  z3_manual_check <- rbind(z3_manual_check, check_row)
}

print(z3_manual_check)


# RMSE grouped bar plot
p_rmse <- ggplot(master, aes(zone, RMSE, fill = method)) +
  geom_col(position = "dodge") +
  labs(
    title = "Test-set RMSE by method and zone",
    x = "",
    y = "RMSE"
  )

print(p_rmse)

# PEAK LOAD ANALYSIS
# This checked  model performance only during the highest 5% of power demand
peak <- data.frame()

for (z in all_zones) {
  
  zone_data <- all_preds[all_preds$zone == z, ]
  threshold <- quantile(zone_data$truth, 0.95)
  
  zone_peak <- zone_data[zone_data$truth >= threshold, ]
  
  for (m in unique(zone_peak$method)) {
    
    sub <- zone_peak[zone_peak$method == m, ]
    
    peak_rmse <- sqrt(mean((sub$pred - sub$truth)^2))
    
    temp_peak <- data.frame(
      method = m,
      zone = z,
      Peak_RMSE = peak_rmse
    )
    
    peak <- rbind(peak, temp_peak)
  }
}

peak <- peak[order(peak$zone, peak$Peak_RMSE), ]

print(peak)

# RESIDUAL DIAGNOSTICS FOR XGBOOST
# Residuals show where XGBoost over-predicts or under-predicts
for (z in paste0("Z", 1:3)) {
  
  sub <- all_preds[
    all_preds$method == "XGB" & all_preds$zone == z,
  ]
  
  sub$residual <- sub$truth - sub$pred
  
  p1 <- ggplot(sub, aes(pred, residual)) +
    geom_point(alpha = 0.25, size = 0.6) +
    geom_hline(yintercept = 0, colour = "red") +
    labs(
      title = paste("Residuals vs fitted —", z),
      x = "Fitted",
      y = "Residual"
    )
  
  p2 <- ggplot(sub, aes(residual)) +
    geom_histogram(bins = 40, fill = "steelblue") +
    labs(
      title = paste("Residual distribution —", z),
      x = "Residual",
      y = "Count"
    )
  
  grid.arrange(p1, p2, ncol = 2)
}

# BEST MODEL PER ZONE

best_by_zone <- data.frame()

for (z in all_zones) {
  
  zone_master <- master[master$zone == z, ]
  best_row <- zone_master[which.min(zone_master$RMSE), ]
  
  best_by_zone <- rbind(best_by_zone, best_row)
}

print(best_by_zone)

# OVERALL METHOD PERFORMANCE
# Average each model's performance across all three zones
overall_method_performance <- data.frame()

for (m in all_methods) {
  
  method_data <- master[master$method == m, ]
  
  temp_overall <- data.frame(
    method = m,
    Avg_RMSE = mean(method_data$RMSE),
    Avg_MAE = mean(method_data$MAE),
    Avg_MAPE = mean(method_data$MAPE),
    Avg_R2 = mean(method_data$R2)
  )
  
  overall_method_performance <- rbind(
    overall_method_performance,
    temp_overall
  )
}
overall_method_performance <- overall_method_performance[
  order(overall_method_performance$Avg_RMSE),
]
print(overall_method_performance)

# ACTUAL VS PREDICTED PLOTS FOR BEST MODEL IN EACH ZONE

for (z in unique(best_by_zone$zone)) {
  
  best_method <- best_by_zone$method[best_by_zone$zone == z]
  
  plot_data <- all_preds[
    all_preds$zone == z & all_preds$method == best_method,
  ]
  
  p <- ggplot(plot_data, aes(date_time)) +
    geom_line(aes(y = truth), linewidth = 0.5) +
    geom_line(aes(y = pred), linewidth = 0.5, linetype = "dashed") +
    labs(
      title = paste("Actual vs Predicted Power Consumption -", z),
      subtitle = paste("Best model:", best_method),
      x = "Date",
      y = "Power Consumption"
    )
  
  print(p)
}

