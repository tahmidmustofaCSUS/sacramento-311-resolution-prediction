# ==============================================================================
# MSBA 206: Data Mining for Business — Final Project (Modeling Pipeline)
# Student: Joseph Miles & Tahmid Mustofa | Instructor: Dr. Heng Xie | Fall 2026
# Topic:   Predicting Sacramento 311 Service Request Resolution Times at Intake
# ==============================================================================

library(tidyverse)
library(lubridate)
library(janitor)
library(caret)
library(car)
library(glmnet)
library(kknn)
library(broom)
library(scales)

select <- dplyr::select
options(scipen = 999)

# ------------------------------------------------------------------------------
# 1. Data Cleaning & Simple Random Sample (n = 25,000)
# ------------------------------------------------------------------------------
df <- read_csv("Downloads/SalesForce311_View_2537391191743058016.csv", show_col_types = FALSE) |>
  clean_names()

parse_dt <- function(x) parse_date_time(x, orders = "mdy IMS p", tz = "UTC")

df <- df |>
  mutate(
    created_dt      = parse_dt(date_created),
    solved_dt       = parse_dt(date_solved),
    resolution_time = as.numeric(difftime(solved_dt, created_dt, units = "days"))
  )

closed_all <- df |>
  filter(
    str_to_upper(str_trim(public_status)) == "CLOSED",
    !is.na(created_dt),
    !is.na(solved_dt),
    resolution_time >= 0
  )

# Look into 2020–2023 legacy carry-overs vs. active 2024–2026 operational window
closed_all |>
  mutate(yr = year(with_tz(created_dt, "America/Los_Angeles"))) |>
  group_by(yr) |>
  summarise(
    tickets     = n(),
    mean_days   = round(mean(resolution_time), 1),
    median_days = round(median(resolution_time), 2),
    share_days  = round(100 * sum(resolution_time) / sum(closed_all$resolution_time), 2),
    .groups     = "drop"
  ) |>
  print()

# Compute exact prior-7-day departmental queue workload before sampling
closed_24_26 <- closed_all |>
  mutate(
    cat1_grp = case_when(
      is.na(category_level_1) ~ "Other",
      str_trim(category_level_1) %in% c("Homeless Camp", "Homeless Camp - Primary", "Homeless Services") ~ "Homeless Camp",
      TRUE ~ str_trim(category_level_1)
    )
  ) |>
  arrange(cat1_grp, created_dt) |>
  group_by(cat1_grp) |>
  mutate(
    t_num           = as.numeric(created_dt),
    dept_backlog_7d = pmax(0L, findInterval(t_num - 1e-6, t_num) - findInterval(t_num - 7 * 86400, t_num))
  ) |>
  ungroup() |>
  select(-t_num) |>
  filter(year(with_tz(created_dt, "America/Los_Angeles")) >= 2024)

# Simple Random Sample (n = 25,000) from active 2024–2026 closed tickets
set.seed(1)
closed <- closed_24_26 |>
  slice_sample(n = 25000)

cat("Active 2024-2026 population:", nrow(closed_24_26), "| Simple random sample:", nrow(closed), "\n")

# ------------------------------------------------------------------------------
# 2. 80/20 Partition &  Feature Engineering
# ------------------------------------------------------------------------------
set.seed(1)
idx       <- createDataPartition(closed$resolution_time, p = 0.8, list = FALSE)
train_df  <- closed[idx, ]
hold_df   <- closed[-idx, ]
knn_train <- train_df   # Full 20,000-row training set runs fast in k-NN

build_features <- function(d) {
  d |>
    mutate(
      created_pt       = with_tz(created_dt, "America/Los_Angeles"),
      log_res          = log1p(resolution_time),
      urgency          = case_when(
        !str_detect(category_name, regex("Fictitious|Leak Letter", ignore_case = TRUE)) &
          str_detect(category_name, regex("Traffic Signal|Traffic Hazard|Main Break|Downed|Flood|Sewer Back Up|Overflow|Gas|Wire", ignore_case = TRUE)) ~ "High",
        !str_detect(category_name, regex("Leak Letter", ignore_case = TRUE)) &
          str_detect(category_name, regex("Pothole|Illegal Dumping|Vehicle On Street|Graffiti|Water Leak|Sidewalk|Homeless Encampment|Street Lighting", ignore_case = TRUE)) ~ "Medium",
        TRUE ~ "Standard"
      ) |> factor(levels = c("Standard", "Medium", "High")),
      cat_name_raw     = if_else(is.na(category_name) | str_trim(category_name) == "", "Other", str_trim(category_name)),
      council_district = factor(if_else(is.na(council_district) | str_trim(council_district) == "", "Unknown", str_trim(council_district))),
      src_raw          = case_when(
        is.na(incident_source) ~ "Other",
        str_trim(incident_source) == "Google AI" ~ "GoogleAI",
        TRUE ~ str_trim(incident_source)
      ),
      on_weekend       = factor(if_else(wday(created_pt) %in% c(1, 7), "Weekend", "Weekday"), levels = c("Weekday", "Weekend")),
      is_after_hours   = factor(if_else(hour(created_pt) < 8 | hour(created_pt) >= 17, "AfterHours", "BusinessHours"), levels = c("BusinessHours", "AfterHours")),
      created_month    = factor(month(created_pt, label = TRUE, abbr = TRUE), ordered = FALSE),
      log_backlog_7d   = log1p(dept_backlog_7d)
    )
}

train_feat <- build_features(train_df)
hold_feat  <- build_features(hold_df)
knn_feat   <- build_features(knn_train)

# Training-only 1% frequency lumping (zero test leakage)
cat_keep <- levels(fct_lump_prop(as.factor(train_feat$cat_name_raw), prop = 0.01, other_level = "Other"))
src_keep <- levels(fct_lump_prop(as.factor(train_feat$src_raw),      prop = 0.01, other_level = "Other"))

finalize_mod <- function(d) {
  d |>
    mutate(
      category_name_clean = factor(if_else(cat_name_raw %in% cat_keep, cat_name_raw, "Other"), levels = cat_keep),
      intake_source_clean = factor(if_else(src_raw      %in% src_keep, src_raw,      "Other"), levels = src_keep)
    ) |>
    select(
      resolution_time, log_res, urgency, category_name_clean, council_district,
      intake_source_clean, on_weekend, is_after_hours, created_month, log_backlog_7d
    ) |>
    drop_na()
}

train_mod <- finalize_mod(train_feat)
hold_mod  <- finalize_mod(hold_feat)
knn_mod   <- finalize_mod(knn_feat)

pred_formula <- log_res ~ urgency + category_name_clean + council_district +
  intake_source_clean + on_weekend + is_after_hours + created_month + log_backlog_7d

# Multicollinearity check (GVIF) since using categorical predictors instead of numericals
ols_full <- lm(pred_formula, data = train_mod)
print(vif(ols_full))

# ------------------------------------------------------------------------------
# 3. Modeling: Baselines, OLS, Ridge/Elastic Net/Lasso & k-NN
# ------------------------------------------------------------------------------
eval_model <- function(name, pred_log, actual_log, actual_days, k_terms) {
  err_days <- actual_days - pmax(0, expm1(pred_log))
  tibble(
    Model        = name,
    Active_Terms = k_terms,
    Log_RMSE     = round(sqrt(mean((actual_log - pred_log)^2)), 4),
    Log_MAE      = round(mean(abs(actual_log - pred_log)), 4),
    Days_MAE     = round(mean(abs(err_days)), 2),
    Days_MdAE    = round(median(abs(err_days)), 2),
    Days_RMSE    = round(sqrt(mean(err_days^2)), 2)
  )
}

# Naive baselines & OLS
pred_ols <- predict(ols_full, newdata = hold_mod)
cat("Holdout OLS R-squared:", round(1 - mean((hold_mod$log_res - pred_ols)^2) / mean((hold_mod$log_res - mean(train_mod$log_res))^2), 4), "\n")

# Regularization (5-fold CV)
x_train <- sparse.model.matrix(pred_formula, data = train_mod)[, -1]
x_hold  <- sparse.model.matrix(pred_formula, data = hold_mod)[, -1]

set.seed(1)
folds    <- sample(rep(1:5, length.out = nrow(train_mod)))
lambdas  <- 10^seq(0, -4, length.out = 30)
cv_ridge <- cv.glmnet(x_train, train_mod$log_res, alpha = 0,   lambda = lambdas, foldid = folds)
cv_enet  <- cv.glmnet(x_train, train_mod$log_res, alpha = 0.5, lambda = lambdas, foldid = folds)
cv_lasso <- cv.glmnet(x_train, train_mod$log_res, alpha = 1,   lambda = lambdas, foldid = folds)

pred_ridge <- as.numeric(predict(cv_ridge, newx = x_hold, s = "lambda.min"))
pred_enet  <- as.numeric(predict(cv_enet,  newx = x_hold, s = "lambda.min"))
pred_lasso <- as.numeric(predict(cv_lasso, newx = x_hold, s = "lambda.1se"))

# k-NN Regression (Unweighted vs. Inverse-Distance Weighted, k = 75)
dv_knn      <- dummyVars(pred_formula[-2], data = knn_mod, fullRank = FALSE)
knn_x_tr    <- as.data.frame(predict(dv_knn, newdata = knn_mod))
knn_x_ho    <- as.data.frame(predict(dv_knn, newdata = hold_mod))
nzv         <- which(sapply(knn_x_tr, sd) == 0)
if (length(nzv) > 0) { knn_x_tr <- knn_x_tr[, -nzv]; knn_x_ho <- knn_x_ho[, -nzv] }

pp_knn      <- preProcess(knn_x_tr, method = c("center", "scale"))
knn_tr_std  <- predict(pp_knn, knn_x_tr) |> mutate(log_res = knn_mod$log_res)
knn_ho_std  <- predict(pp_knn, knn_x_ho)

pred_knn_u  <- kknn(log_res ~ ., train = knn_tr_std, test = knn_ho_std, k = 75, kernel = "rectangular", scale = FALSE)$fitted.values
pred_knn_w  <- kknn(log_res ~ ., train = knn_tr_std, test = knn_ho_std, k = 75, kernel = "inv",         scale = FALSE)$fitted.values

# ------------------------------------------------------------------------------
# 4. Holdout Scorecard, Operational Effects & Summary
# ------------------------------------------------------------------------------
master_results <- bind_rows(
  eval_model("0a. Naive Mean",              rep(mean(train_mod$log_res),   nrow(hold_mod)), hold_mod$log_res, hold_mod$resolution_time, 0),
  eval_model("0b. Naive Median",            rep(median(train_mod$log_res), nrow(hold_mod)), hold_mod$log_res, hold_mod$resolution_time, 0),
  eval_model("1. OLS MLR",                  pred_ols,   hold_mod$log_res, hold_mod$resolution_time, length(coef(ols_full)) - 1),
  eval_model("2. Ridge (L2)",               pred_ridge, hold_mod$log_res, hold_mod$resolution_time, sum(coef(cv_ridge, s = "lambda.min")[-1] != 0)),
  eval_model("3. Elastic Net (a=0.5)",      pred_enet,  hold_mod$log_res, hold_mod$resolution_time, sum(coef(cv_enet,  s = "lambda.min")[-1] != 0)),
  eval_model("4. Lasso (L1, 1se)",          pred_lasso, hold_mod$log_res, hold_mod$resolution_time, sum(coef(cv_lasso, s = "lambda.1se")[-1] != 0)),
  eval_model("5. Unweighted k-NN (k=75)",   pred_knn_u, hold_mod$log_res, hold_mod$resolution_time, ncol(knn_x_tr)),
  eval_model("6. Weighted k-NN (k=75,inv)", pred_knn_w, hold_mod$log_res, hold_mod$resolution_time, ncol(knn_x_tr))
)
print(master_results)

# Top 15 OLS percentage shifts: (exp(beta) - 1) * 100
tidy(ols_full, conf.int = TRUE) |>
  filter(term != "(Intercept)") |>
  mutate(pct_shift = round((exp(estimate) - 1) * 100, 1)) |>
  arrange(desc(abs(pct_shift))) |>
  select(term, estimate, pct_shift, p.value) |>
  print(n = 15)

# Holdout early-flagging capture (>14-day SLA breaches & total backlog days)
review_sim <- tibble(
  pred_days   = expm1(pred_ols),
  actual_days = hold_mod$resolution_time,
  over_14d    = hold_mod$resolution_time > 14
) |>
  arrange(desc(pred_days)) |>
  mutate(pct_rank = row_number() / n())

map_dfr(c(0.10, 0.20, 0.25, 0.30, 0.50), function(p) {
  sub <- review_sim |> filter(pct_rank <= p)
  tibble(
    Tier             = paste0("Top ", p * 100, "%"),
    SLA_14d_Captured = round(100 * sum(sub$over_14d) / sum(review_sim$over_14d), 1),
    Backlog_Captured = round(100 * sum(sub$actual_days) / sum(review_sim$actual_days), 1)
  )
}) |>
  print()

