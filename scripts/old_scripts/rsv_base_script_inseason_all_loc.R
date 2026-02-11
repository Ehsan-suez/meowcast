############################################################
# US triangle-based nowcast (LightGBM quantile bagging)
# Uses lag0-safe features only (no future leakage)
# Outputs: table CSV + plot PNG + headline metrics
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(slider)
  library(lightgbm)
  library(ggplot2)
  library(readr)
  library(stringr)
  library(MMWRweek)
})


# USER SETTINGS (EDIT THESE)
############################################################
rsv_archive_dir <- "data/rsv/archive"
TRUTH_CSV_PATH <- "data/rsv/archive/2026-01-23_rsvnet_hospitalization.csv"
OUT_DIR <- "results/rsv_triangle_us"

N_TEST_WEEKS <- 5
NUM_BAGS     <- 100
NROUNDS      <- 100
BAG_FRAC     <- 0.7

q_levels <- c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99)

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)


archive_files <- list.files(
  path = rsv_archive_dir,
  pattern = "_rsvnet_hospitalization\\.csv$",
  full.names = TRUE
) %>% sort()

archive_files <- archive_files %>% head(length(.) - 8)
stopifnot(length(archive_files) > 0)

locations <- readr::read_csv("~/Desktop/fox lab 2/Baseline/data/locations.csv")

# helper to process files
source("rsv_helper_fxns.R")
rsv_us <- process_rsv_archives(archive_files, locations)
rsv_us

library(dplyr)
library(ggplot2)

rsv_latest <- rsv_us %>%
  group_by(location, date) %>%
  slice_max(issue_date, n = 1, with_ties = FALSE) %>%
  ungroup()

ggplot(rsv_latest, aes(x = date, y = value)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ location, scales = "free_y") +
  scale_x_date(
    date_breaks = "3 months",
    date_labels = "%Y-%m"
  ) +
  labs(
    x = "Date",
    y = "RSV hospitalizations"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


# 1) Build triangle: first/last + lag0, lag1, ... + lags_to_final
library(dplyr)
library(tidyr)
library(lubridate)


# Helper: Oct–May season labeling + season end date

source("rsv_helper_fxns.R")

# -------------------------
rsv_tri <- rsv_us %>%
  add_season() %>%
  filter(in_season) %>%
  filter(issue_date <= season_end_date)  # <-- the in-season "final" cap

# (1a) first/last per (location, season, date) WITH CAP

first_last_rsv <- rsv_tri %>%
  arrange(location, season, date, issue_date) %>%
  group_by(location, season, season_end_date, date) %>%
  summarise(
    first_issue_date = first(issue_date),
    first_value      = first(value),
    last_issue_date  = last(issue_date),   # last revision before May cutoff
    last_value       = last(value),        # "final within season"
    .groups = "drop"
  )

# (1b) triangle lags relative to first_issue_date (within season)

tri_lags_rsv <- rsv_tri %>%
  inner_join(
    first_last_rsv %>% select(location, season, season_end_date, date, first_issue_date),
    by = c("location", "season", "season_end_date", "date")
  ) %>%
  mutate(
    lag_weeks = as.integer(difftime(issue_date, first_issue_date, units = "weeks"))
  ) %>%
  filter(lag_weeks >= 0) %>%
  arrange(location, season, date, lag_weeks, issue_date) %>%
  group_by(location, season, date, lag_weeks) %>%
  summarise(value = last(value), .groups = "drop")

# (1c) lags needed to reach "final within season"
# Best definition: lag = last_issue_date - first_issue_date (weeks)

lags_to_final_rsv <- tri_lags_rsv %>%
  inner_join(
    first_last_rsv %>% select(location, season, date, last_value),
    by = c("location", "season", "date")
  ) %>%
  group_by(location, season, date) %>%
  summarise(
    lags_to_final_rsv = {
      idx <- which(abs(value - last_value) < 1e-9)
      if (length(idx) == 0) NA_real_ else min(lag_weeks[idx], na.rm = TRUE)
    },
    .groups = "drop"
  )

# (1d) wide triangle: lag0, lag1, ...
# -------------------------
triangle_wide_rsv <- tri_lags_rsv %>%
  mutate(lag = paste0("lag", lag_weeks)) %>%
  select(location, season, date, lag, value) %>%
  pivot_wider(names_from = lag, values_from = value)

# (1e) final triangle table (includes lag0, lag1, ... and capped final values)
# -------------------------
triangle_final_rsv <- first_last_rsv %>%
  left_join(lags_to_final_rsv, by = c("location", "season", "date")) %>%
  mutate(
    revision_delta   = last_value - first_value,
    revision_abs     = abs(revision_delta),
    revision_pct_num = case_when(
      first_value == 0 & last_value == 0 ~ 0,
      first_value == 0 & last_value != 0 ~ NA_real_,
      TRUE ~ 100 * (last_value - first_value) / first_value
    ),
    revision_dir = case_when(
      last_value > first_value ~ "up",
      last_value < first_value ~ "down",
      TRUE ~ "same"
    )
  ) %>%
  left_join(triangle_wide_rsv, by = c("location", "season", "date")) %>%
  arrange(location, season, date)

###
run_nowcast <- function(loc, triangle_final) {
  
  message("Running location: ", loc)
  
  tri_loc <- triangle_final_rsv %>%
    filter(location == loc) %>%
    arrange(date)
  
  if (nrow(tri_loc) < 30) {
    message("Skipping ", loc, " (too few rows)")
    return(NULL)
  }
  
  stopifnot("lag0" %in% names(tri_loc))
  
  # -------------------------
  # 2) Train/test split
  # -------------------------
  test_dates <- tri_loc %>%
    distinct(date) %>%
    arrange(date) %>%
    slice_tail(n = N_TEST_WEEKS) %>%
    pull(date)
  
  train_tri <- tri_loc %>% filter(!(date %in% test_dates))
  test_tri  <- tri_loc %>% filter(date %in% test_dates)
  
  if (nrow(train_tri) < 30 | nrow(test_tri) == 0) {
    message("Skipping ", loc, " (insufficient train/test)")
    return(NULL)
  }
  
  # -------------------------
  # 3) Feature engineering
  # -------------------------
  train_feat <- make_features(train_tri)
  test_feat  <- make_features(test_tri)
  
  feature_cols <- c(
    "y_lag0", "y_lag0_4rt",
    "y_lag0_lag1", "y_lag0_lag2", "y_lag0_lag3", "y_lag0_lag4",
    "y_lag0_rollmean_w2", "y_lag0_rollmean_w4",
    "d1", "d2", "rel_d1", "rel_d2", "abs_d1",
    "season_week", "month", "in_season", "holiday_window",
    "weeks_from_peak_sofar", "diff_from_peak_sofar", "ratio_to_peak_sofar"
  )
  
  train_model_df <- train_feat %>%
    select(date, all_of(feature_cols), log_y) %>%
    filter(!is.na(log_y)) %>%
    filter(if_all(all_of(feature_cols), ~ !is.na(.x)))
  
  test_model_df <- test_feat %>%
    select(date, location, y_lag0, all_of(feature_cols))
  
  #browser()
  
  if (nrow(train_model_df) < 30) {
    message("Skipping ", loc, " (too few clean rows)")
    return(NULL)
  }
  
  x_train_mat <- data.matrix(train_model_df %>% select(all_of(feature_cols)))
  x_test_mat  <- data.matrix(test_model_df  %>% select(all_of(feature_cols)))
  y_train     <- train_model_df$log_y
  
  # -------------------------
  # 4) Fit LightGBM
  # -------------------------
  fit <- run_quantile_lgb(
    x_train_mat = x_train_mat,
    y_train     = y_train,
    x_test_mat  = x_test_mat,
    feat_names  = feature_cols,
    ref_date    = max(train_model_df$date),
    num_bags    = NUM_BAGS,
    q_levels    = q_levels,
    bag_frac_rows = BAG_FRAC,
    nrounds     = NROUNDS
  )
  #browser()
  # -------------------------
  # 5) Collapse bags
  # -------------------------
  pred_logratio_q <- sapply(seq_along(q_levels), function(k) {
    rowMeans(fit$test_preds_by_bag[, , k], na.rm = TRUE)
  }) |> as.data.frame()
  
  q_names <- gsub("\\.", "", sprintf("%0.3f", q_levels))
  colnames(pred_logratio_q) <- paste0("logratio_q", q_names)
  
  lo_log <- quantile(y_train, 0.001, na.rm = TRUE)
  hi_log <- quantile(y_train, 0.999, na.rm = TRUE)
  
  pred_logratio_q <- pred_logratio_q %>%
    mutate(across(everything(), ~ pmin(pmax(.x, lo_log), hi_log)))
  
  pred_ratio_q <- pred_logratio_q %>% mutate(across(everything(), exp))
  
  # after exp()
  pred_ratio_q <- pred_logratio_q %>% mutate(across(everything(), exp))
  
  # cap ratios (example caps — adjust)
  pred_ratio_q <- pred_ratio_q %>%
    mutate(across(everything(), ~ pmin(.x, 5)))   # e.g., at most 10x lag0
  
  colnames(pred_ratio_q) <- sub("^logratio_q", "ratio_q", names(pred_ratio_q))
  
  nowcast_q <- pred_ratio_q %>%
    mutate(across(everything(), ~ test_model_df$y_lag0 * .x))
  colnames(nowcast_q) <- sub("^ratio_q", "nowcast_q", names(nowcast_q))
  
  
  #browser()
  
  # -------------------------
  # 6) Join truth
  # -------------------------
  source("rsv_helper_fxns.R")
  
  truth_df <- process_rsv_truth(
    TRUTH_CSV_PATH = TRUTH_CSV_PATH,
    locations = locations
  )

  out_df <- test_model_df %>%
    left_join(truth_df, by = c("location", "date")) %>%
    bind_cols(pred_logratio_q, pred_ratio_q, nowcast_q)
  
  # -------------------------
  # 7) Final plot table
  # -------------------------
  get_nowcast_col <- function(q)
    paste0("nowcast_q", gsub("\\.", "", sprintf("%0.3f", q)))
  
  plot_df <- out_df %>%
    transmute(
      date, location,
      y_lag0,
      final_truth,
      nowcast_q025 = .data[[get_nowcast_col(0.025)]],
      nowcast_q25  = .data[[get_nowcast_col(0.250)]],
      nowcast_q50  = .data[[get_nowcast_col(0.500)]],
      nowcast_q75  = .data[[get_nowcast_col(0.750)]],
      nowcast_q975 = .data[[get_nowcast_col(0.975)]]
    )
  
  plot_df
}
locs <- sort(unique(triangle_final_rsv$location))
locs <- "US"
source("ML_fxns.R")

plot_df_all <- purrr::map_dfr(
  locs,
  run_nowcast,
  triangle_final= triangle_final_rsv
)

p <- ggplot(plot_df_all, aes(x = date)) +
  
  # 95% interval (no legend)
  geom_ribbon(
    aes(ymin = nowcast_q025, ymax = nowcast_q975),
    fill  = "#c6dbef",
    alpha = 0.25
  ) +
  
  # 50% interval (no legend)
  geom_ribbon(
    aes(ymin = nowcast_q25, ymax = nowcast_q75),
    fill  = "#6baed6",
    alpha = 0.45
  ) +
  
  # Median nowcast (no legend)
  geom_line(
    aes(y = nowcast_q50),
    color = "#084594",
    linewidth = 0.8
  ) +
  
  # Lag-0 baseline (HOLLOW, legend ON)
  geom_point(
    aes(y = y_lag0, color = "Initial truth"),
    shape  = 21,
    fill   = "white",
    stroke = 0.4,
    size   = 2.5
  ) +
  
  # Final truth (RED, legend ON)
  geom_point(
    aes(y = final_truth, color = "Final truth"),
    size  = 2.5
  ) +
  
  facet_wrap(~ location, scales = "free_y") +
  
  scale_x_date(
    date_breaks = "1 week",
    date_labels = "%b %d"
  ) +
  
  # legend only for points
  scale_color_manual(
    name = NULL,
    values = c(
      "Initial truth" = "#737373",
      "Final truth"    = "#cb181d"
    )
  ) +
  guides(fill = "none") +
  
  labs(
    x = NULL,
    y = "Hospital admissions",
    title = "Mcast for RSV"
  ) +
  
  theme_bw(base_size = 11) +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text         = element_text(face = "bold"),
    plot.title         = element_text(face = "bold"),
    axis.title.y       = element_text(face = "bold"),
    legend.position    = "right"
  )

p

ggsave(
  filename = file.path(out_dir, "rsv_mcast_us.jpg"),
  plot     = p,
  width    = 6,
  height   = 4,
  units    = "in",
  dpi      = 300
) 


fips_to_state <- c(
  "06" = "CA",
  #"12" = "FL",
  "13" = "GA",
  #"17" = "IL",
  #"48" = "TX",
  "36" = "NY",
  #"37" = "NC",
  #"39" = "OH",
  #"42" = "PA",
  "26" = "MI"
)

plot_df_all <- plot_df_all %>%
  filter(location %in% names(fips_to_state)) %>%
  mutate(state = fips_to_state[location])

p_big_rsv <- ggplot(plot_df_all, aes(x = date)) +
  
  # 95% interval (no legend)
  geom_ribbon(
    aes(ymin = nowcast_q025, ymax = nowcast_q975),
    fill  = "#c6dbef",
    alpha = 0.25
  ) +
  
  # 50% interval (no legend)
  geom_ribbon(
    aes(ymin = nowcast_q25, ymax = nowcast_q75),
    fill  = "#6baed6",
    alpha = 0.45
  ) +
  
  # Median nowcast (no legend)
  geom_line(
    aes(y = nowcast_q50),
    color = "#084594",
    linewidth = 0.8
  ) +
  
  # Lag-0 baseline (HOLLOW, legend ON)
  geom_point(
    aes(y = y_lag0, color = "Initial truth"),
    shape  = 21,
    fill   = "white",
    stroke = 0.4,
    size   = 2.5
  ) +
  
  # Final truth (RED, legend ON)
  geom_point(
    aes(y = final_truth, color = "Final truth"),
    size  = 2.5
  ) +
  
  facet_wrap(~ state, scales = "free_y") +
  
  scale_x_date(
    date_breaks = "1 week",
    date_labels = "%b %d"
  ) +
  
  # legend only for points
  scale_color_manual(
    name = NULL,
    values = c(
      "Initial truth" = "#737373",
      "Final truth"    = "#cb181d"
    )
  ) +
  guides(fill = "none") +
  
  labs(
    x = NULL,
    y = "Hospital admissions",
    title = "Mcast for rsv"
  ) +
  
  theme_bw(base_size = 11) +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text         = element_text(face = "bold"),
    plot.title         = element_text(face = "bold"),
    axis.title.y       = element_text(face = "bold"),
    legend.position    = "right"
  )

p_big_rsv


out_dir <- "figures"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = file.path(out_dir, "rsv_mcast_big_states.jpg"),
  plot     = p_big_rsv,
  width    = 6,
  height   = 4,
  units    = "in",
  dpi      = 300
) 



###summary stat
plot_df_all_scored <- plot_df_all %>%
  mutate(
    err_lag0    = abs(y_lag0 - final_truth),
    err_nowcast = abs(nowcast_q50 - final_truth),
    covered_95  = final_truth >= nowcast_q025 &
      final_truth <= nowcast_q975
  )

summary_by_location <- plot_df_all_scored %>%
  group_by(location) %>%
  summarise(
    mae_lag0    = mean(err_lag0, na.rm = TRUE),
    mae_nowcast = mean(err_nowcast, na.rm = TRUE),
    improv_pct  = 100 * (mae_lag0 - mae_nowcast) / mae_lag0,
    coverage_95 = mean(covered_95, na.rm = TRUE),
    .groups = "drop"
  )
summary_by_location
summary_by_location_clean <- summary_by_location %>%
  mutate(
    improv_pct = ifelse(mae_lag0 == 0, NA_real_, improv_pct),
    delay_class = case_when(
      mae_lag0 == 0        ~ "No delay",
      mae_lag0 < 1         ~ "Low delay",
      mae_lag0 < 3         ~ "Moderate delay",
      TRUE                 ~ "High delay"
    )
  )


overall_summary <- plot_df_all_scored %>%
  summarise(
    mae_lag0    = mean(err_lag0),
    mae_nowcast = mean(err_nowcast),
    improv_pct  = 100 * (mae_lag0 - mae_nowcast) / mae_lag0,
    coverage_95 = mean(covered_95)
  )
overall_summary

