# ==============================================================================
# MSBA 206: Data Mining for Business — Final Project (Visualization Script)
# Student: Joseph Miles & Tahmid Mustofa | Instructor: Dr. Heng Xie | Fall 2026
# Purpose: Generate Figures (fig0–fig13) from Final Models
# Run after FinalMainCode.R in the same R session
# ==============================================================================

library(tidyverse)
library(lubridate)
library(scales)
library(patchwork)
library(broom)

select <- dplyr::select
options(scipen = 999)

# ------------------------------------------------------------------------------
# Figure 0: Data Quality Attrition Funnel & Missing Solved Timestamp Audit
# ------------------------------------------------------------------------------
n_raw   <- nrow(df)
n_clsd  <- sum(str_to_upper(str_trim(df$public_status)) == "CLOSED", na.rm = TRUE)
n_both  <- sum(str_to_upper(str_trim(df$public_status)) == "CLOSED" & !is.na(df$created_dt) & !is.na(df$solved_dt), na.rm = TRUE)
n_nonng <- sum(str_to_upper(str_trim(df$public_status)) == "CLOSED" & !is.na(df$created_dt) & !is.na(df$solved_dt) & df$resolution_time >= 0, na.rm = TRUE)
n_24_26 <- nrow(closed_24_26)
n_srs   <- nrow(closed)

audit <- tibble(
  step = c(
    "1. All Raw Records",
    "2. Status == CLOSED",
    "3. Both Timestamps Present",
    "4. Resolution Time >= 0",
    "5. Active 2024-2026 Window",
    "6. Simple Random Sample"
  ),
  rows = c(n_raw, n_clsd, n_both, n_nonng, n_24_26, n_srs)
) |>
  mutate(pct_of_total = round(100 * rows / n_raw, 1))

missing_by_cat <- df |>
  filter(str_to_upper(str_trim(public_status)) == "CLOSED") |>
  group_by(category_level_1 = fct_na_value_to_level(factor(str_trim(category_level_1)), "Missing")) |>
  summarise(
    n_missing   = sum(is.na(solved_dt)),
    pct_missing = round(100 * mean(is.na(solved_dt)), 1),
    .groups     = "drop"
  ) |>
  arrange(desc(n_missing))

p_funnel <- ggplot(audit, aes(x = reorder(step, -rows), y = rows / 1e6)) +
  geom_col(fill = "#2B5C8F", alpha = 0.9, width = 0.62) +
  geom_text(aes(label = paste0(comma(rows), "\n(", pct_of_total, "%)")), hjust = -0.1, size = 3.1, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.32))) +
  labs(
    title    = "A. Record Filtering, Hygiene & Random Sample",
    subtitle = "Excludes missing timestamps & 2020–2023 stragglers (0.2% of rows, 4–6 yr median)",
    x        = NULL,
    y        = "Ticket Volume (Millions)"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

p_miss_cat <- missing_by_cat |>
  slice_head(n = 8) |>
  ggplot(aes(x = reorder(category_level_1, pct_missing), y = pct_missing)) +
  geom_col(fill = "#D95F02", alpha = 0.9, width = 0.65) +
  geom_text(aes(label = paste0(pct_missing, "% (", comma(n_missing), ")")), hjust = -0.1, size = 3.2, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.34))) +
  labs(
    title    = "B. Missing date_solved by Department",
    subtitle = "Concentrated in Parking (38.5%) & Animal Control (25.1%)",
    x        = NULL,
    y        = "Missing Solved Timestamp (%)"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

fig_dirty <- (p_funnel + p_miss_cat) +
  plot_annotation(
    title = "Sacramento 311 Data Quality Audit: Attrition Funnel & Logging Gaps",
    theme = theme(plot.title = element_text(size = 13.5, face = "bold"))
  )
ggsave("fig0_dirty_data_audit.png", plot = fig_dirty, width = 13, height = 5.4, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 1: Raw vs. Log-Transformed Resolution Time Distributions
# ------------------------------------------------------------------------------
p_raw <- train_mod |>
  filter(resolution_time <= 60) |>
  ggplot(aes(x = resolution_time)) +
  geom_histogram(bins = 50, fill = "#2B5C8F", color = "white", alpha = 0.9) +
  geom_vline(xintercept = median(train_mod$resolution_time), color = "#D95F02", linetype = "dashed", linewidth = 1) +
  annotate("text", x = 18, y = Inf, vjust = 2, label = paste0("Median = ", round(median(train_mod$resolution_time), 2), " days"), color = "#D95F02", fontface = "bold", size = 4) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "A. Raw Resolution Time (0–60 Days)",
    subtitle = paste0("Extreme right skew (Mean = ", round(mean(train_mod$resolution_time), 1), "d vs. Median = ", round(median(train_mod$resolution_time), 2), "d)"),
    x        = "Resolution Time (Days)",
    y        = "Ticket Count"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

p_log <- train_mod |>
  ggplot(aes(x = log_res)) +
  geom_histogram(bins = 45, fill = "#1B7837", color = "white", alpha = 0.9) +
  geom_vline(xintercept = median(train_mod$log_res), color = "#D95F02", linetype = "dashed", linewidth = 1) +
  annotate("text", x = 2.6, y = Inf, vjust = 2, label = paste0("Median = ", round(median(train_mod$log_res), 2), " (", round(expm1(median(train_mod$log_res)), 2), "d)"), color = "#D95F02", fontface = "bold", size = 4) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "B. Transformed Target: log1p(Days)",
    subtitle = "Preserves instant closures (0) & stabilizes right tail",
    x        = "log1p(Resolution Time in Days)",
    y        = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

fig_target <- (p_raw + p_log) +
  plot_annotation(
    title = paste0("Sacramento 311 Resolution Time Distribution (2024–2026 Training Set, n = ", comma(nrow(train_mod)), ")"),
    theme = theme(plot.title = element_text(size = 13.5, face = "bold"))
  )
ggsave("fig1_resolution_time_distribution.png", plot = fig_target, width = 12, height = 5, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 2: Predictor Boxplots Sorted Within Each Facet
# ------------------------------------------------------------------------------
dept_keep <- levels(fct_lump_prop(as.factor(train_feat$cat1_grp), prop = 0.01, other_level = "Other"))
train_eda <- train_mod |>
  mutate(dept_eda = factor(if_else(train_feat$cat1_grp %in% dept_keep, train_feat$cat1_grp, "Other"), levels = dept_keep))

fig2_data <- train_eda |>
  select(log_res, urgency, dept_eda, intake_source_clean, on_weekend, is_after_hours) |>
  pivot_longer(cols = -log_res, names_to = "predictor", values_to = "level") |>
  mutate(
    predictor = dplyr::recode(
      predictor,
      "urgency"             = "1. Intake Urgency Tier",
      "dept_eda"            = "2. Service Department (EDA Grouping)",
      "intake_source_clean" = "3. Intake Channel (1%+ Lumped)",
      "on_weekend"          = "4. Day of Week",
      "is_after_hours"      = "5. Intake Window"
    ),
    level_key    = paste(predictor, level, sep = "___"),
    level_sorted = reorder(level_key, log_res, FUN = median)
  )

fig_features <- ggplot(fig2_data, aes(x = level_sorted, y = log_res, fill = predictor)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.85, show.legend = FALSE) +
  coord_flip() +
  facet_wrap(~ predictor, scales = "free_y", ncol = 2) +
  scale_x_discrete(labels = function(x) sub("^.*___", "", x)) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "Sacramento 311 Resolution Time Across Predictors (2024–2026 Training Set)",
    subtitle = "Sorted strictly within each facet by median log1p(days) | Whiskers show IQR spread",
    caption  = "Note: Service Department is shown for exploratory readability; final models use the finer 23-level category_name_clean.",
    x        = NULL,
    y        = "log1p(Resolution Time in Days)"
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold", size = 10.5), plot.title = element_text(face = "bold", size = 13), plot.caption = element_text(color = "gray35", size = 9, hjust = 0))
ggsave("fig2_predictor_boxplots.png", plot = fig_features, width = 12, height = 8.2, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 3: Operational Heatmap — Council District x Urgency
# ------------------------------------------------------------------------------
heat_df <- train_mod |>
  group_by(council_district, urgency) |>
  summarise(median_days = median(resolution_time), tickets = n(), .groups = "drop")

fig_heatmap <- ggplot(heat_df, aes(x = urgency, y = council_district, fill = median_days)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = paste0(round(median_days, 1), "d\n(", comma(tickets), ")")), size = 3.5, fontface = "bold", color = "black") +
  scale_fill_gradient(low = "#E5F5E0", high = "#FC8D59", name = "Median\nDays") +
  labs(
    title    = "Median Turnaround Days by Council District & Urgency (2024–2026 Train)",
    subtitle = "Cell labels show median resolution days and training ticket volume",
    x        = "Intake Urgency Tier",
    y        = "Council District"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13), panel.grid = element_blank())
ggsave("fig3_district_urgency_heatmap.png", plot = fig_heatmap, width = 9, height = 6.5, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 4: Seasonal Intake Volume & Turnaround by Calendar Month
# ------------------------------------------------------------------------------
month_df <- train_mod |>
  group_by(created_month) |>
  summarise(
    median_days = median(resolution_time),
    iqr_25      = quantile(resolution_time, 0.25),
    iqr_75      = quantile(resolution_time, 0.75),
    tickets     = n(),
    .groups     = "drop"
  )

fig_seasonality <- ggplot(month_df, aes(x = created_month, y = median_days, group = 1)) +
  geom_ribbon(aes(ymin = iqr_25, ymax = iqr_75), fill = "#8DA0CB", alpha = 0.22) +
  geom_line(color = "#386CB0", linewidth = 1.1) +
  geom_point(aes(size = tickets), color = "#386CB0") +
  geom_text(aes(label = paste0(round(median_days, 2), "d")), vjust = -1.1, size = 3.4, fontface = "bold") +
  annotate("text", x = 11.1, y = max(month_df$iqr_75) * 0.78, label = "Nov–Dec dip & narrow IQR\nreflect right-censoring near\nNov 24, 2026 export cutoff", size = 3.1, fontface = "italic", color = "gray25", hjust = 0.5) +
  annotate("segment", x = 11.1, xend = 11.4, y = max(month_df$iqr_75) * 0.65, yend = month_df$iqr_75[11] + 0.5, arrow = arrow(length = unit(0.18, "cm")), color = "gray40") +
  scale_size_continuous(labels = comma, name = "Training\nTickets") +
  scale_y_continuous(expand = expansion(mult = c(0.08, 0.20))) +
  labs(
    title    = "Seasonal Intake Volume & Median Turnaround by Calendar Month (2024–2026 Train)",
    subtitle = "Line & labels show median resolution days; shaded ribbon shows 25th–75th percentile IQR",
    caption  = "Note: Late-2026 tickets still open at the Nov 24, 2026 export date are unobserved, truncating the upper tail in Nov–Dec.",
    x        = "Intake Month (Pacific Time)",
    y        = "Resolution Time (Days)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13), plot.caption = element_text(color = "gray35", size = 9, hjust = 0))
ggsave("fig4_monthly_seasonality.png", plot = fig_seasonality, width = 10.5, height = 5.6, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 5: Regularization 5-Fold Cross-Validation Tuning Paths
# ------------------------------------------------------------------------------
reg_cv_df <- bind_rows(
  tibble(Model = "Ridge (alpha = 0)",         log_lambda = log10(cv_ridge$lambda), cv_rmse = sqrt(cv_ridge$cvm)),
  tibble(Model = "Elastic Net (alpha = 0.5)", log_lambda = log10(cv_enet$lambda),  cv_rmse = sqrt(cv_enet$cvm)),
  tibble(Model = "Lasso (alpha = 1)",         log_lambda = log10(cv_lasso$lambda), cv_rmse = sqrt(cv_lasso$cvm))
)

fig_reg <- ggplot(reg_cv_df, aes(x = log_lambda, y = cv_rmse, color = Model)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  facet_wrap(~ Model, scales = "free_x") +
  scale_color_brewer(palette = "Dark2") +
  labs(
    title    = "5-Fold Cross-Validated Log-RMSE Across Regularization Penalty log10(lambda)",
    subtitle = "Comparing L2 Ridge shrinkage, Elastic Net, and L1 Lasso sparse feature selection (2024–2026)",
    x        = "log10(lambda)",
    y        = "5-Fold CV RMSE (log1p Days)"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none", strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))
ggsave("fig5_regularization_cv_paths.png", plot = fig_reg, width = 12, height = 4.8, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 6: k-NN 5-Fold CV Tuning Curve (k & Weighting Kernel)
# ------------------------------------------------------------------------------
set.seed(1)
knn_folds    <- createFolds(knn_tr_std$log_res, k = 5, list = TRUE)
k_candidates <- c(11, 21, 35, 51, 75)

knn_grid <- expand.grid(k = k_candidates, kernel = c("rectangular", "inv"), stringsAsFactors = FALSE) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    CV_Log_RMSE = mean(map_dbl(1:5, function(f) {
      val_idx <- knn_folds[[f]]
      pred_f  <- kknn(log_res ~ ., train = knn_tr_std[-val_idx, ], test = knn_tr_std[val_idx, ], k = k, kernel = kernel, scale = FALSE)$fitted.values
      sqrt(mean((knn_tr_std$log_res[val_idx] - pred_f)^2))
    }))
  ) |>
  ungroup()

fig_knn <- knn_grid |>
  mutate(
    Weighting = dplyr::recode(
      kernel,
      "rectangular" = "Unweighted k-NN (Equal 1/k Average)",
      "inv"         = "Distance-Weighted k-NN (Inverse Distance 1/d)"
    )
  ) |>
  ggplot(aes(x = k, y = CV_Log_RMSE, color = Weighting, shape = Weighting)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = k_candidates) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title    = "5-Fold CV Tuning for k-NN Regression: Neighborhood Size (k) & Weighting Scheme",
    subtitle = paste0("Evaluated on 2024–2026 k-NN training set (n = ", comma(nrow(knn_tr_std)), ") using standardized predictors"),
    x        = "Number of Neighbors (k)",
    y        = "5-Fold CV RMSE (log1p Days)",
    color    = "Weighting Method",
    shape    = "Weighting Method"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave("fig6_knn_tuning_alternatives.png", plot = fig_knn, width = 10, height = 5.5, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 7: Holdout Prediction Error Distributions
# ------------------------------------------------------------------------------
err_df <- tibble(
  `OLS MLR`        = hold_mod$log_res - pred_ols,
  `Lasso (1se)`    = hold_mod$log_res - pred_lasso,
  `Unweighted kNN` = hold_mod$log_res - pred_knn_u
) |>
  pivot_longer(everything(), names_to = "Model", values_to = "Log_Residual")

p_err_hist <- ggplot(err_df, aes(x = Log_Residual, fill = Model)) +
  geom_histogram(bins = 50, alpha = 0.85, color = "white", show.legend = FALSE) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  facet_wrap(~ Model, ncol = 3) +
  scale_y_continuous(labels = comma) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "A. Holdout Prediction Error Distributions (2024–2026, log1p Scale)",
    subtitle = "Residual = Actual - Predicted | Centered near zero with a right-skewed tail",
    x        = "Holdout Residual (log1p Days)",
    y        = "Holdout Ticket Count"
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))

p_err_box <- ggplot(err_df, aes(x = Model, y = Log_Residual, fill = Model)) +
  geom_boxplot(outlier.alpha = 0.08, show.legend = FALSE) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  coord_flip() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "B. Holdout Residual IQR & Tail Comparison", x = NULL, y = "Holdout Residual (log1p Days)") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

fig_errors <- p_err_hist / p_err_box + plot_layout(heights = c(2, 1))
ggsave("fig7_holdout_error_distributions.png", plot = fig_errors, width = 12, height = 7, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 8: Cumulative Gains & Decile-Wise Lift Charts
# ------------------------------------------------------------------------------
build_gains_lift <- function(model_label, pred_log, actual_days) {
  tibble(pred_days = expm1(pred_log), actual_days = actual_days) |>
    arrange(desc(pred_days)) |>
    mutate(
      rank         = row_number(),
      pct_cases    = rank / n(),
      cum_days_pct = cumsum(actual_days) / sum(actual_days),
      decile       = ntile(rank, 10),
      Model        = model_label
    )
}

gains_all <- bind_rows(
  build_gains_lift("OLS MLR",        pred_ols,   hold_mod$resolution_time),
  build_gains_lift("Lasso (1se)",    pred_lasso, hold_mod$resolution_time),
  build_gains_lift("Unweighted kNN", pred_knn_u, hold_mod$resolution_time)
)

p_gains <- gains_all |>
  group_by(Model) |>
  slice(round(seq(1, n(), length.out = 500))) |>
  ungroup() |>
  ggplot(aes(x = pct_cases, y = cum_days_pct, color = Model)) +
  geom_line(linewidth = 1.1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray40") +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  scale_color_brewer(palette = "Dark2") +
  labs(
    title    = paste0("A. Cumulative Gains Chart (2024–2026 Holdout, n = ", comma(nrow(hold_mod)), ")"),
    subtitle = "Share of active resolution-day backlog captured when reviewing top-ranked tickets",
    x        = "Share of Holdout Tickets Examined (Ranked High to Low)",
    y        = "Cumulative Share of Total Backlog Days"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

p_lift <- gains_all |>
  group_by(Model, decile) |>
  summarise(lift = mean(actual_days) / mean(hold_mod$resolution_time), .groups = "drop") |>
  ggplot(aes(x = factor(decile * 10), y = lift, fill = Model)) +
  geom_col(position = "dodge", alpha = 0.9) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray40") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title    = "B. Decile-Wise Lift Chart (2024–2026 Holdout)",
    subtitle = "Ratio of decile mean turnaround days to global average\n(Lift > 1 beats random selection)",
    x        = "Predicted Backlog Percentile Decile (Top 10% = Highest Predicted Delay)",
    y        = "Lift (Decile Mean / Global Mean)"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

fig_gains_lift <- (p_gains + p_lift) +
  plot_annotation(
    caption = "Note: Non-monotonic lift across middle deciles (40–50) reflects large blocks of tied predicted values from discrete categorical combinations.",
    theme   = theme(plot.caption = element_text(color = "gray35", size = 9, hjust = 0))
  )
ggsave("fig8_gains_and_lift.png", plot = fig_gains_lift, width = 12, height = 5.8, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 9: Out-of-Sample Holdout Model Comparison vs. Naive Baselines
# ------------------------------------------------------------------------------
fig9_data <- master_results |>
  mutate(is_baseline = str_starts(Model, "0")) |>
  select(Model, is_baseline, Log_RMSE, Days_MdAE, Days_MAE) |>
  pivot_longer(cols = c(Log_RMSE, Days_MdAE, Days_MAE), names_to = "Metric", values_to = "Value") |>
  mutate(
    Metric = dplyr::recode(
      Metric,
      "Log_RMSE"  = "1. Holdout Log-RMSE (log1p Days — Lower is Better)",
      "Days_MdAE" = "2. Holdout Median Absolute Error (Days — Lower is Better)",
      "Days_MAE"  = "3. Holdout Mean Absolute Error (Days — Lower is Better)"
    )
  )

fig_model_comp <- ggplot(fig9_data, aes(x = reorder(Model, -Value), y = Value, fill = is_baseline)) +
  geom_col(alpha = 0.92, show.legend = FALSE) +
  geom_text(aes(label = round(Value, 2)), hjust = -0.15, size = 3.4, fontface = "bold") +
  coord_flip() +
  facet_wrap(~ Metric, scales = "free_x", ncol = 1) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
  scale_fill_manual(values = c("FALSE" = "#2B5C8F", "TRUE" = "#999999")) +
  labs(
    title    = paste0("Out-of-Sample Holdout Performance vs. Naive Baselines (n = ", comma(nrow(hold_mod)), ")"),
    subtitle = "Fitted models reduce Log-RMSE by ~29% vs. the naive mean baseline (gray bars)",
    x        = NULL,
    y        = "Error Magnitude"
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))
ggsave("fig9_holdout_model_comparison.png", plot = fig_model_comp, width = 10.5, height = 8.2, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 10: Top 15 Operational Drivers (OLS MLR)
# ------------------------------------------------------------------------------
fig10_data <- tidy(ols_full, conf.int = TRUE) |>
  filter(term != "(Intercept)", !is.na(estimate)) |>
  mutate(
    Pct_Turnaround_Shift = round((exp(estimate) - 1) * 100, 1),
    CI_Low_Pct           = round((exp(conf.low) - 1) * 100, 1),
    CI_High_Pct          = round((exp(conf.high) - 1) * 100, 1)
  ) |>
  arrange(desc(abs(Pct_Turnaround_Shift))) |>
  slice_head(n = 15) |>
  mutate(
    Direction  = if_else(Pct_Turnaround_Shift > 0, "Slower Turnaround (+%)", "Faster Turnaround (-%)"),
    Clean_Term = term |>
      str_replace("category_name_clean", "Type: ") |>
      str_replace("council_district", "District: ") |>
      str_replace("intake_source_clean", "Channel: ") |>
      str_replace("urgency", "Urgency: ") |>
      str_replace("created_month", "Month: ")
  )

fig_drivers <- ggplot(fig10_data, aes(x = reorder(Clean_Term, Pct_Turnaround_Shift), y = Pct_Turnaround_Shift, color = Direction)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_errorbar(aes(ymin = CI_Low_Pct, ymax = CI_High_Pct), width = 0.25, linewidth = 0.9) +
  geom_point(size = 3.2) +
  geom_text(
    aes(label = paste0(ifelse(Pct_Turnaround_Shift > 0, "+", ""), Pct_Turnaround_Shift, "%")),
    vjust = -0.8, size = 3.2, fontface = "bold", show.legend = FALSE
  ) +
  coord_flip() +
  scale_color_manual(values = c("Faster Turnaround (-%)" = "#1B7837", "Slower Turnaround (+%)" = "#D95F02")) +
  labs(
    title    = "Top 15 Drivers of 311 Turnaround Time (2024–2026 OLS)",
    subtitle = "Estimated % shift in expected (1 + Days) with 95% CIs, holding all else constant",
    caption  = paste0(
      "Reference baselines: Type = '", levels(train_mod$category_name_clean)[1],
      "', District = '", levels(train_mod$council_district)[1],
      "', Urgency = '", levels(train_mod$urgency)[1], "'."
    ),
    x        = NULL,
    y        = "Estimated % Change in Expected (1 + Days)",
    color    = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"), plot.title.position = "plot", plot.caption = element_text(color = "gray35", size = 9, hjust = 0))
ggsave("fig10_top_operational_drivers.png", plot = fig_drivers, width = 11.5, height = 6.7, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 11: Departmental >14-Day SLA Breach Rate vs. Cumulative Wait-Days
# ------------------------------------------------------------------------------
dept_burden <- train_eda |>
  group_by(dept_eda) |>
  summarise(
    pct_over_14d = mean(resolution_time > 14),
    total_days_k = sum(resolution_time) / 1000,
    .groups      = "drop"
  )

p_sla_rate <- ggplot(dept_burden, aes(x = reorder(dept_eda, pct_over_14d), y = pct_over_14d)) +
  geom_col(fill = "#D95F02", alpha = 0.9, width = 0.68) +
  geom_text(aes(label = percent(pct_over_14d, accuracy = 0.1)), hjust = -0.12, size = 3.4, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.22))) +
  labs(
    title    = "A. Share of Tickets Exceeding 14-Day SLA",
    subtitle = "Highest rates in Facilities, Solid Waste, Parking & Code Enforcement",
    x        = NULL,
    y        = "Tickets Taking > 14 Days (%)"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

p_total_days <- ggplot(dept_burden, aes(x = reorder(dept_eda, pct_over_14d), y = total_days_k)) +
  geom_col(fill = "#2B5C8F", alpha = 0.9, width = 0.68) +
  geom_text(aes(label = paste0(comma(round(total_days_k, 0)), "k d")), hjust = -0.12, size = 3.4, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.25))) +
  labs(
    title    = "B. Cumulative Resolution-Day Burden",
    subtitle = "Total citizen wait-days absorbed by department (2024–2026)",
    x        = NULL,
    y        = "Cumulative Resolution Days (Thousands)"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), axis.text.y = element_blank())

fig_sla_burden <- (p_sla_rate + p_total_days) +
  plot_annotation(
    title   = "Where Sacramento 311 Backlogs Accumulate: >14-Day SLA Breach Rate vs. Total Wait-Days",
    caption = "Note: Excludes CLOSED tickets missing date_solved timestamps (38.5% of Parking and 25.1% of Animal Control closed records).",
    theme   = theme(plot.title = element_text(size = 13.5, face = "bold"), plot.caption = element_text(color = "gray35", size = 9, hjust = 0))
  )
ggsave("fig11_dept_sla_and_burden.png", plot = fig_sla_burden, width = 12, height = 5.8, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 12: Share of Tickets Over 14 Days by Council District
# ------------------------------------------------------------------------------
dist_gap <- train_mod |>
  group_by(council_district) |>
  summarise(
    tickets      = n(),
    median_days  = median(resolution_time),
    pct_over_14d = mean(resolution_time > 14),
    .groups      = "drop"
  ) |>
  mutate(zone_type = if_else(council_district == "Non City", "External Reroute (Non City)", "City Council District"))

fig_district_equity <- ggplot(dist_gap, aes(x = reorder(council_district, pct_over_14d), y = pct_over_14d, fill = zone_type)) +
  geom_col(alpha = 0.92, width = 0.68) +
  geom_text(
    aes(label = paste0(percent(pct_over_14d, accuracy = 0.1), " >14d  |  Median: ", round(median_days, 1), "d  (n=", comma(tickets), ")")),
    hjust = -0.05, size = 3.3, fontface = "bold"
  ) +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.48))) +
  scale_fill_manual(values = c("City Council District" = "#1B7837", "External Reroute (Non City)" = "#7570B3")) +
  labs(
    title    = "Share of Tickets Over 14 Days by Council District (2024–2026)",
    subtitle = "Unadjusted >14-day rate across City districts; Non City external reroutes shown separately",
    caption  = "Note: District rates are unadjusted for service-category mix. 'Non City' represents external jurisdiction handoffs rather than City field repairs.",
    x        = NULL,
    y        = "Share of Tickets Taking > 14 Days (%)",
    fill     = NULL
  ) +
  theme_minimal(base_size = 11.5) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"), plot.caption = element_text(color = "gray35", size = 9, hjust = 0))
ggsave("fig12_district_two_speed_gap.png", plot = fig_district_equity, width = 11.5, height = 5.8, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 13: Holdout Early-Flagging Simulation
# ------------------------------------------------------------------------------
sim_summary <- map_dfr(c(0.10, 0.20, 0.25, 0.30, 0.50), function(p) {
  sub <- review_sim |> filter(pct_rank <= p)
  tibble(
    Review_Share     = paste0("Top ", p * 100, "% Flagged"),
    SLA_14d_Captured = sum(sub$over_14d) / sum(review_sim$over_14d),
    Backlog_Captured = sum(sub$actual_days) / sum(review_sim$actual_days)
  )
}) |>
  pivot_longer(cols = c(SLA_14d_Captured, Backlog_Captured), names_to = "Outcome", values_to = "Share") |>
  mutate(
    Outcome = factor(
      Outcome,
      levels = c("SLA_14d_Captured", "Backlog_Captured"),
      labels = c("Long-Delay (>14 Day) Tickets Caught Early", "Total Resolution-Day Backlog Captured")
    )
  )

top10_sla <- sim_summary |> filter(Review_Share == "Top 10% Flagged", str_detect(Outcome, "14 Day")) |> pull(Share)
top10_blk <- sim_summary |> filter(Review_Share == "Top 10% Flagged", str_detect(Outcome, "Backlog")) |> pull(Share)

fig_review_roi <- ggplot(sim_summary, aes(x = Review_Share, y = Share, fill = Outcome)) +
  geom_col(position = "dodge", alpha = 0.92, width = 0.68) +
  geom_text(aes(label = percent(Share, accuracy = 0.1)), position = position_dodge(width = 0.68), vjust = -0.5, size = 3.4, fontface = "bold") +
  scale_y_continuous(labels = percent, limits = c(0, 0.98)) +
  scale_fill_manual(values = c("#2B5C8F", "#D95F02")) +
  labs(
    title    = paste0("Holdout Early-Flagging Simulation (2024–2026 Holdout, n = ", comma(nrow(hold_mod)), ")"),
    subtitle = sprintf(
      "Flagging the top 10%% of incoming tickets catches %.1f%% of >14-day SLA breaches (and %.1f%% of total backlog days)",
      100 * top10_sla, 100 * top10_blk
    ),
    x        = "Priority Review Cutoff Tier at Submission",
    y        = "Share of Citywide Delays Captured (%)",
    fill     = NULL
  ) +
  theme_minimal(base_size = 11.5) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave("fig13_intake_triage_roi.png", plot = fig_review_roi, width = 10.5, height = 5.5, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# Figure 2: All 8 Model Predictors (Sorted Within Each Facet)
# ------------------------------------------------------------------------------
dept_keep <- levels(fct_lump_prop(as.factor(train_feat$cat1_grp), prop = 0.01, other_level = "Other"))

train_eda <- train_mod |>
  mutate(
    dept_eda     = factor(if_else(train_feat$cat1_grp %in% dept_keep, train_feat$cat1_grp, "Other"), levels = dept_keep),
    backlog_tier = factor(
      ntile(log_backlog_7d, 3),
      levels = 1:3,
      labels = c("Low Queue (Bottom 1/3)", "Mid Queue (Middle 1/3)", "High Queue (Top 1/3)")
    )
  )

fig2_data <- train_eda |>
  select(
    log_res, urgency, dept_eda, intake_source_clean, on_weekend,
    is_after_hours, council_district, created_month, backlog_tier
  ) |>
  pivot_longer(cols = -log_res, names_to = "predictor", values_to = "level") |>
  mutate(
    predictor = dplyr::recode(
      predictor,
      "urgency"             = "1. Intake Urgency Tier",
      "dept_eda"            = "2. Service Department (EDA Grouping)",
      "intake_source_clean" = "3. Intake Channel (1%+ Lumped)",
      "on_weekend"          = "4. Day of Week",
      "is_after_hours"      = "5. Intake Window",
      "council_district"    = "6. Council District",
      "created_month"       = "7. Intake Month",
      "backlog_tier"        = "8. Prior 7-Day Dept Queue (Binned)"
    ),
    level_key    = paste(predictor, level, sep = "___"),
    level_sorted = reorder(level_key, log_res, FUN = median)
  )

fig_features <- ggplot(fig2_data, aes(x = level_sorted, y = log_res, fill = predictor)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.85, show.legend = FALSE) +
  coord_flip() +
  facet_wrap(~ predictor, scales = "free_y", ncol = 2) +
  scale_x_discrete(labels = function(x) sub("^.*___", "", x)) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "Sacramento 311 Resolution Time Across All 8 Predictors (Training Set)",
    subtitle = "Sorted strictly within each facet by median log1p(days) | Whiskers show IQR spread",
    caption  = "Note: Models use continuous log_backlog_7d and 23-level category_name_clean (shown grouped here for visual readability).",
    x        = NULL,
    y        = "log1p(Resolution Time in Days)"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    strip.text          = element_text(face = "bold", size = 9.5),
    plot.title          = element_text(face = "bold", size = 12.5),
    plot.title.position = "plot",
    plot.caption        = element_text(color = "gray35", size = 8.5, hjust = 0)
  )
ggsave("fig2_predictor_boxplots.png", plot = fig_features, width = 12, height = 10.5, dpi = 300, bg = "white")

