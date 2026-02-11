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

############################################################
# USER SETTINGS (EDIT THESE)
############################################################
# USER SETTINGS (EDIT THESE)
############################################################
archive_dir <- "data/flu/archive/"
TRUTH_CSV_PATH <- "~/Downloads/target-hospital-admissions_2025_12_24.csv"
OUT_DIR <- "results/aim3_triangle_us"

N_TEST_WEEKS <- 5
NUM_BAGS     <- 100
NROUNDS      <- 100
BAG_FRAC     <- 0.7

q_levels <- c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99)

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

############################################################
# 0) Load archive files + basic cleaning
############################################################
archive_files <- list.files(
  archive_dir,
  pattern = "\\.csv$",
  full.names = TRUE
)

stopifnot(length(archive_files) > 0)

flu_us <- purrr::map_dfr(archive_files, function(f) {
  readr::read_csv(f, show_col_types = FALSE) %>%
    mutate(
      issue_date = as.Date(
        stringr::str_extract(basename(f), "\\d{4}-\\d{2}-\\d{2}")
      )
    )
}) %>%
  transmute(
    location   = as.character(location),
    date       = as.Date(date),
    issue_date = as.Date(issue_date),
    value      = as.numeric(value)
  ) %>%
  filter(
    !is.na(location),
    !is.na(date),
    !is.na(issue_date),
    !is.na(value)
  ) %>%
  arrange(location, date, issue_date)


############################################################
# 1) Build triangle: first/last + lag0, lag1, ... + lags_to_final
library(dplyr)
library(tidyr)
library(lubridate)

# -------------------------
# Helper: Oct–March season labeling + season end date
# -------------------------
add_season_oct_may <- function(df) {
  df %>%
    mutate(
      in_season = month(date) >= 10 | month(date) <= 5,
      season_end_year = case_when(
        month(date) >= 10 ~ year(date) + 1L,
        month(date) <=  5 ~ year(date),
        TRUE ~ NA_integer_
      ),
      season = if_else(
        is.na(season_end_year),
        NA_character_,
        paste0(season_end_year - 1L, "/", substr(season_end_year, 3, 4))
      ),
      season_end_date = as.Date(paste0(season_end_year, "-05-31"))
    )
}

# -------------------------
# Base triangle dataset: keep only Oct–May dates + cap revisions at season end
# -------------------------
flu_tri <- flu_us %>%
  add_season_oct_may() %>%
  filter(in_season) %>%
  filter(issue_date <= season_end_date)  # <-- the in-season "final" cap

# -------------------------
# (1a) first/last per (location, season, date) WITH CAP
# -------------------------
first_last <- flu_tri %>%
  arrange(location, season, date, issue_date) %>%
  group_by(location, season, season_end_date, date) %>%
  summarise(
    first_issue_date = first(issue_date),
    first_value      = first(value),
    last_issue_date  = last(issue_date),   # last revision before May cutoff
    last_value       = last(value),        # "final within season"
    .groups = "drop"
  )

# -------------------------
# (1b) triangle lags relative to first_issue_date (within season)
# -------------------------
tri_lags <- flu_tri %>%
  inner_join(
    first_last %>% select(location, season, season_end_date, date, first_issue_date),
    by = c("location", "season", "season_end_date", "date")
  ) %>%
  mutate(
    lag_weeks = as.integer(difftime(issue_date, first_issue_date, units = "weeks"))
  ) %>%
  filter(lag_weeks >= 0) %>%
  arrange(location, season, date, lag_weeks, issue_date) %>%
  group_by(location, season, date, lag_weeks) %>%
  summarise(value = last(value), .groups = "drop")

# -------------------------
# (1c) lags needed to reach "final within season"
# Best definition: lag = last_issue_date - first_issue_date (weeks)
# -------------------------
lags_to_final <- tri_lags %>%
  inner_join(
    first_last %>% select(location, season, date, last_value),
    by = c("location", "season", "date")
  ) %>%
  group_by(location, season, date) %>%
  summarise(
    lags_to_final = {
      idx <- which(abs(value - last_value) < 1e-9)
      if (length(idx) == 0) NA_real_ else min(lag_weeks[idx], na.rm = TRUE)
    },
    .groups = "drop"
  )

# -------------------------
# (1d) wide triangle: lag0, lag1, ...
# -------------------------
triangle_wide <- tri_lags %>%
  mutate(lag = paste0("lag", lag_weeks)) %>%
  select(location, season, date, lag, value) %>%
  pivot_wider(names_from = lag, values_from = value)

# -------------------------
# (1e) final triangle table (includes lag0, lag1, ... and capped final values)
# -------------------------
triangle_final <- first_last %>%
  left_join(lags_to_final, by = c("location", "season", "date")) %>%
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
  left_join(triangle_wide, by = c("location", "season", "date")) %>%
  arrange(location, season, date)

###check US only
triangle_final_us <- triangle_final %>% filter(location == 'US') |> arrange(date)

stopifnot("lag0" %in% names(triangle_final_us))

# 2) Train/test split by DATE: last N_TEST_WEEKS unique dates = test
############################################################
test_dates <- triangle_final_us %>%
  distinct(date) %>%
  arrange(date) %>%
  slice_tail(n = N_TEST_WEEKS) %>%
  pull(date)

train_tri <- triangle_final_us %>% filter(!(date %in% test_dates))
test_tri  <- triangle_final_us %>% filter(date %in% test_dates)

cat("Train rows:", nrow(train_tri), " | Test rows:", nrow(test_tri), "\n")
cat("Train date range:", as.character(min(train_tri$date)), "to", as.character(max(train_tri$date)), "\n")
cat("Test  date range:", as.character(min(test_tri$date)),  "to", as.character(max(test_tri$date)),  "\n")

# 3) Feature engineering (lag0-safe)
############################################################
# ---------------------------------------------------------
# Season helpers (DEFINE BEFORE USE)
# ---------------------------------------------------------

season_label_from_mmwr <- function(mmwr_year, mmwr_week, season_start_week = 40) {
  # Labels seasons like "2024/25" based on season start
  start_year <- ifelse(mmwr_week >= season_start_week,
                       mmwr_year,
                       mmwr_year - 1)
  paste0(start_year, "/", substr(start_year + 1, 3, 4))
}

season_week_from_mmwr <- function(mmwr_week, season_start_week = 40, max_week = 52) {
  ifelse(
    mmwr_week >= season_start_week,
    mmwr_week - season_start_week + 1,
    mmwr_week + (max_week - season_start_week + 1)
  )
}


add_peak_features_no_leak <- function(df, season_len = 52) {
  df %>%
    arrange(date) %>%
    group_by(season_label) %>%
    mutate(
      # running peak magnitude (based on y_lag0)
      peak_value_sofar = cummax(y_lag0),
      
      # running peak week: first time reaching the running peak up to each row
      peak_week_sofar = {
        sw <- season_week
        pv <- peak_value_sofar
        out <- rep(NA_integer_, dplyr::n())
        for (i in seq_along(sw)) {
          idx <- which(y_lag0[1:i] == pv[i])[1]
          out[i] <- sw[idx]
        }
        out
      },
      
      # how far (in season weeks) from the peak-so-far (0 at the peak)
      weeks_from_peak_sofar = season_week - peak_week_sofar,
      
      # magnitude difference from peak-so-far
      diff_from_peak_sofar  = peak_value_sofar - y_lag0,
      
      # current level as fraction of peak-so-far
      ratio_to_peak_sofar   = y_lag0 / pmax(peak_value_sofar, 1)
    ) %>%
    ungroup()
}

make_aim3_features_lag0_gbqr_style <- function(tri_df,
                                               w_roll = c(2, 4),
                                               lags = 1:4,
                                               eps = 1e-6,
                                               season_start_week = 40,
                                               season_len = 52) {
  
  df <- tri_df %>%
    arrange(date) %>%
    mutate(
      mmwr_year = MMWRweek::MMWRweek(date)$MMWRyear,
      mmwr_week = MMWRweek::MMWRweek(date)$MMWRweek,
      
      season_label = season_label_from_mmwr(mmwr_year, mmwr_week, season_start_week),
      season_week  = season_week_from_mmwr(mmwr_week, season_start_week, max_week = 52),
      
      month = lubridate::month(date),
      in_season = as.integer(month %in% c(10,11,12,1,2,3,4,5)),
      holiday_window = as.integer((month == 11 & lubridate::day(date) >= 15) |
                                    (month == 12 & lubridate::day(date) >= 15)),
      
      y_lag0 = as.numeric(lag0),
      y_lag0_4rt = (y_lag0 + 0.01)^(1/4)
    )
  
  # lag + rolling mean features
  for (l in lags) {
    nm <- paste0("y_lag0_lag", l)
    df <- df %>% mutate(!!nm := dplyr::lag(y_lag0, l))
  }
  
  for (w in w_roll) {
    nm <- paste0("y_lag0_rollmean_w", w)
    df <- df %>%
      mutate(!!nm := slider::slide_dbl(y_lag0, mean, .before = w - 1, .complete = TRUE))
  }
  
  # derivatives + target
  df <- df %>%
    mutate(
      d1 = y_lag0 - dplyr::lag(y_lag0, 1),
      d2 = y_lag0 - 2 * dplyr::lag(y_lag0, 1) + dplyr::lag(y_lag0, 2),
      abs_d1 = abs(d1),
      rel_d1 = d1 / pmax(y_lag0, 1),
      rel_d2 = d2 / pmax(y_lag0, 1),
      y = (as.numeric(last_value) + eps) / (as.numeric(y_lag0) + eps),
      log_y = log(y)
    )
  
  # add peak features (NO LEAK)
  df <- add_peak_features_no_leak(df)
  
  df
}

train_feat <- make_aim3_features_lag0_gbqr_style(train_tri)
test_feat  <- make_aim3_features_lag0_gbqr_style(test_tri)

feature_cols <- c(
  # level / scale
  "y_lag0", "y_lag0_4rt",
  
  # autoregressive structure
  "y_lag0_lag1", "y_lag0_lag2", "y_lag0_lag3", "y_lag0_lag4",
  "y_lag0_rollmean_w2", "y_lag0_rollmean_w4",
  
  # local dynamics
  "d1", "d2", "rel_d1", "rel_d2", "abs_d1",
  
  # seasonal position
  "season_week", "month", "in_season", "holiday_window",
  
  # peak-relative shape (NO LEAKAGE)
  "weeks_from_peak_sofar",
  "diff_from_peak_sofar",
  "ratio_to_peak_sofar"
)
stopifnot(all(feature_cols %in% names(train_feat)))
stopifnot(all(feature_cols %in% names(test_feat)))

# TRAIN
train_model_df <- train_feat %>%
  select(date, all_of(feature_cols), log_y) %>%
  filter(!is.na(log_y)) %>%
  filter(if_all(all_of(feature_cols), ~ !is.na(.x)))

# TEST (real-time)
test_model_df <- test_feat %>%
  select(date, location, y_lag0, all_of(feature_cols))

x_train <- train_model_df %>% select(all_of(feature_cols)) %>% as.data.frame()
x_test  <- test_model_df  %>% select(all_of(feature_cols)) %>% as.data.frame()
y_train <- train_model_df$log_y

x_train_mat <- data.matrix(x_train)
x_test_mat  <- data.matrix(x_test)

cat("Train rows:", nrow(x_train_mat), " Test rows:", nrow(x_test_mat), "\n")
cat("Train: total NA in features =", sum(is.na(x_train_mat)), "\n")
cat("Test : total NA in features =", sum(is.na(x_test_mat)), "\n")

############################################################
# 4) Bagged LightGBM quantile training + prediction
############################################################
run_quantile_lgb_bagging_triangle <- function(x_train_mat,
                                              y_train,
                                              x_test_mat,
                                              feat_names,
                                              ref_date,
                                              num_bags,
                                              q_levels,
                                              bag_frac_rows = 0.7,
                                              nrounds = 100) {
  
  stopifnot(ncol(x_train_mat) == length(feat_names))
  stopifnot(ncol(x_test_mat)  == length(feat_names))
  
  rng_seed <- as.numeric(as.POSIXct(ref_date))
  set.seed(rng_seed)
  
  lgb_seeds <- matrix(
    floor(runif(num_bags * length(q_levels), min = 1, max = 1e8)),
    nrow = num_bags, ncol = length(q_levels)
  )
  
  test_preds_by_bag <- array(NA_real_, dim = c(nrow(x_test_mat), num_bags, length(q_levels)))
  
  n_train <- nrow(x_train_mat)
  bag_n   <- max(5, floor(n_train * bag_frac_rows))
  
  for (b in seq_len(num_bags)) {
    bag_idx <- sample(seq_len(n_train), size = bag_n, replace = TRUE)
    
    for (q_ind in seq_along(q_levels)) {
      q_level <- q_levels[q_ind]
      
      dtrain <- lgb.Dataset(
        data  = x_train_mat[bag_idx, , drop = FALSE],
        label = y_train[bag_idx]
      )
      
      model <- lgb.train(
        params = list(
          objective = "quantile",
          alpha = q_level,
          metric = "quantile",
          learning_rate = 0.03,      # ↓ slower learning → more spread
          num_leaves = 63,           # ↑ more flexibility
          min_data_in_leaf = 10,     # ↑ prevents overly confident splits
          feature_fraction = 0.7,    # ↓ decorrelate trees
          bagging_fraction = 0.6,    # ↓ more randomness
          bagging_freq = 1,
          feature_pre_filter = FALSE,
          verbosity = -1,
          seed = lgb_seeds[b, q_ind]
        ),
        data = dtrain,
        nrounds = nrounds
      )
      
      test_preds_by_bag[, b, q_ind] <- predict(model, x_test_mat)
    }
  }
  
  list(test_preds_by_bag = test_preds_by_bag, lgb_seeds = lgb_seeds)
}

fit <- run_quantile_lgb_bagging_triangle(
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

############################################################
# 5) Collapse bags -> mean prediction per quantile (log-ratio scale)
############################################################
pred_logratio_q <- sapply(seq_along(q_levels), function(k) {
  rowMeans(fit$test_preds_by_bag[, , k], na.rm = TRUE)
})
pred_logratio_q <- as.data.frame(pred_logratio_q)

# Use a stable column naming scheme tied to q_levels
q_names <- gsub("\\.", "", sprintf("%0.3f", q_levels))  # e.g. 0.025 -> "0025"
colnames(pred_logratio_q) <- paste0("logratio_q", q_names)

############################################################
# 6) Clip predictions on log-scale (stabilizes ratios)
############################################################
lo_log <- as.numeric(quantile(y_train, 0.001, na.rm = TRUE))
hi_log <- as.numeric(quantile(y_train, 0.999, na.rm = TRUE))

pred_logratio_q <- pred_logratio_q %>%
  mutate(across(everything(), ~ pmin(pmax(.x, lo_log), hi_log)))

############################################################
# 7) log-ratio -> ratio -> final nowcast quantiles
############################################################
pred_ratio_q <- pred_logratio_q %>% mutate(across(everything(), exp))
colnames(pred_ratio_q) <- sub("^logratio_q", "ratio_q", colnames(pred_ratio_q))

nowcast_q <- pred_ratio_q %>%
  mutate(across(everything(), ~ as.numeric(test_model_df$y_lag0) * .x))
colnames(nowcast_q) <- sub("^ratio_q", "nowcast_q", colnames(nowcast_q))

############################################################
# 8) Read truth + join
############################################################
truth_df <- readr::read_csv(TRUTH_CSV_PATH, show_col_types = FALSE) %>%
  transmute(
    location   = as.character(location),
    date       = as.Date(date),
    final_truth = as.numeric(value)
  )

out_df <- test_model_df %>%
  left_join(truth_df, by = c("location", "date")) %>%
  bind_cols(pred_logratio_q, pred_ratio_q, nowcast_q)

############################################################
# 9) Create a clean plot_df with the exact quantiles you want
############################################################
get_nowcast_col <- function(q) {
  paste0("nowcast_q", gsub("\\.", "", sprintf("%0.3f", q)))
}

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
  ) %>%
  arrange(date)

############################################################
# 10) Evaluation metrics
############################################################
send_table <- plot_df %>%
  mutate(
    err_lag0    = abs(y_lag0 - final_truth),
    err_nowcast = abs(nowcast_q50 - final_truth),
    covered_95  = final_truth >= nowcast_q025 & final_truth <= nowcast_q975
  )

coverage_95 <- mean(send_table$covered_95, na.rm = TRUE)
bias_med    <- mean(send_table$final_truth - send_table$nowcast_q50, na.rm = TRUE)
mae_lag0    <- mean(send_table$err_lag0, na.rm = TRUE)
mae_now     <- mean(send_table$err_nowcast, na.rm = TRUE)

cat("\n--- Headline metrics (test window) ---\n")
cat("95% interval coverage:", round(coverage_95, 3), "\n")
cat("Mean(final - median_nowcast):", round(bias_med, 2), "\n")
cat("MAE lag0:", round(mae_lag0, 2), "\n")
cat("MAE nowcast median:", round(mae_now, 2), "\n\n")

############################################################
# 11) Save table + plot
############################################################
#write_csv(send_table, file.path(OUT_DIR, "us_nowcast_table_lastN.csv"))

p <- ggplot(plot_df, aes(x = date)) +
  geom_ribbon(aes(ymin = nowcast_q025, ymax = nowcast_q975), alpha = 0.35) +
  geom_ribbon(aes(ymin = nowcast_q25,  ymax = nowcast_q75),  alpha = 0.45) +
  geom_line(aes(y = nowcast_q50), linewidth = 1.5) +
  geom_line(aes(y = y_lag0), linetype = "dashed", linewidth = 1.2, alpha = 0.9) +
  geom_point(aes(y = final_truth), size = 2.8) +
  scale_x_date(date_breaks = "1 week", date_labels = "%b %d") +
  labs(
    x = NULL, y = "Hospital admissions",
    title = "US real-time nowcast (median with 50% and 95% intervals)",
    subtitle = "Dashed = reported (lag0); line = median nowcast; points = finalized truth"
  ) +
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


ggsave(file.path(OUT_DIR, "us_nowcast_lastN_inseason.png"), p, width = 10, height = 5, dpi = 300)
