season_label_from_mmwr <- function(mmwr_year, 
                                   mmwr_week, 
                                   season_start_week = 40) {
  # Labels seasons like "2024/25" based on season start
  start_year <- ifelse(mmwr_week >= season_start_week,
                       mmwr_year,
                       mmwr_year - 1)
  paste0(start_year, "/", substr(start_year + 1, 3, 4))
}

season_week_from_mmwr <- function(mmwr_week, 
                                  season_start_week = 40, 
                                  max_week = 52) {
  ifelse(
    mmwr_week >= season_start_week,
    mmwr_week - season_start_week + 1,
    mmwr_week + (max_week - season_start_week + 1)
  )
}

add_peak_features <- function(df, 
                             season_len = 52) {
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

make_features  <- function(tri_df,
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
      y = pmax((as.numeric(last_value) + eps) / (as.numeric(y_lag0) + eps), 1),
      log_y = log(y)
      
      #y = (as.numeric(last_value) + eps) / (as.numeric(y_lag0) + eps),
      #log_y = log(y)
    )
  
  # add peak features (NO LEAK)
  df <- add_peak_features(df)
  
  df
}

run_quantile_lgb <- function(x_train_mat,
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
