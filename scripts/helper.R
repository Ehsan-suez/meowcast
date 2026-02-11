
library(dplyr)
library(tidyr)
library(lubridate)
library(slider)
library(MMWRweek)
library(lightgbm)

#choosing dates for nowcasting and evaluating
choose_nowcast_eval_dates <- function(
    flu_data,
    n_options_nowcast = 20,
    n_options_eval    = 20
) {
  needed <- c("reference_date", "report_date")
  missing <- setdiff(needed, names(flu_data))
  if (length(missing) > 0) {
    stop("flu_data is missing required columns: ", paste(missing, collapse = ", "))
  }
  
  flu_data <- flu_data %>%
    mutate(
      reference_date = as.Date(reference_date),
      report_date    = as.Date(report_date)
    )
  
  nowcast_candidates <- flu_data %>%
    distinct(reference_date) %>%
    arrange(desc(reference_date)) %>%
    slice_head(n = n_options_nowcast) %>%
    pull(reference_date)
  
  eval_candidates <- flu_data %>%
    distinct(report_date) %>%
    arrange(desc(report_date)) %>%
    slice_head(n = n_options_eval) %>%
    pull(report_date)
  
  nowcast_choice <- menu(
    as.character(nowcast_candidates),
    title = "Select NOWCAST reference_date:"
  )
  if (nowcast_choice == 0) stop("Cancelled.")
  
  eval_choice <- menu(
    as.character(eval_candidates),
    title = "Select EVALUATION report_date:"
  )
  if (eval_choice == 0) stop("Cancelled.")
  
  list(
    flu_nowcast_date = nowcast_candidates[nowcast_choice],
    flu_eval_date    = eval_candidates[eval_choice]
  )
}

#choosing location
choose_location <- function(
    df,
    location_col = "location",
    title = "Select location (or ALL):"
) {
  if (!location_col %in% names(df)) {
    stop("Missing column: ", location_col)
  }
  
  locs <- df[[location_col]] %>%
    as.character() %>%
    unique()
  
  locs <- locs[!is.na(locs) & locs != ""]
  locs <- sort(locs)
  
  choices <- c("ALL", locs)
  
  choice <- menu(choices = choices, title = title)
  if (choice == 0) stop("No location selected (menu cancelled).")
  
  selected <- choices[choice]
  
  if (selected == "ALL") {
    message("Selected: ALL locations")
    return(NULL)
  } else {
    message("Selected location: ", selected)
    return(selected)
  }
}

# making the required dataframe
make_tri_incr_with_final <- function(
    data,
    n_test_weeks = 5,
    K = 5,
    choose_interactively = TRUE
) {
  
  # 1) Pick dates + location (interactive)
  if (choose_interactively) {
    preferred_date <- choose_nowcast_eval_dates(data)
    preferred_location <- choose_location(data)
  } else {
    stop("If choose_interactively = FALSE, pass dates/location manually (not implemented here).")
  }
  
  flu_nowcast_date <- as.Date(preferred_date$flu_nowcast_date)
  flu_eval_date    <- as.Date(preferred_date$flu_eval_date)
  
  # Filter target data (up to eval, and ref up to nowcast)
  flu_target_data <- data %>%
    dplyr::filter(
      (is.null(preferred_location) | location == preferred_location),
      report_date <= flu_eval_date,
      reference_date <= flu_nowcast_date
    )
  
  # Observed data available as of nowcast date
  flu_observed_data <- flu_target_data %>%
    dplyr::filter(report_date <= flu_nowcast_date)
  
  # Build wide increment table (d0..dK)
  tri_incr <- flu_observed_data %>%
    dplyr::filter(delay %in% 0:K) %>%
    dplyr::select(location, reference_date, delay, count) %>%
    dplyr::group_by(location, reference_date, delay) %>%
    dplyr::summarise(count = sum(count), .groups = "drop") %>%
    tidyr::pivot_wider(
      names_from  = delay,
      values_from = count,
      values_fill = 0
    ) %>%
    dplyr::rename_with(~ paste0("d", .x), .cols = matches("^[0-9]+$")) %>%
    dplyr::arrange(location, reference_date)
  
  # Ensure d0..dK exist
  for (kk in 0:K) {
    nm <- paste0("d", kk)
    if (!nm %in% names(tri_incr)) tri_incr[[nm]] <- 0
  }
  
  # Force numeric d* and replace NA with 0
  tri_incr <- tri_incr %>%
    dplyr::mutate(dplyr::across(dplyr::starts_with("d"), ~ tidyr::replace_na(as.numeric(.x), 0)))
  
  # 5) final_count = sum(d*) except last n_test_weeks per location
  tri_incr_with_final <- tri_incr %>%
    dplyr::group_by(location) %>%
    dplyr::mutate(
      is_test_week = dplyr::row_number(dplyr::desc(reference_date)) <= n_test_weeks
    ) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      final_count = dplyr::if_else(
        is_test_week,
        NA_real_,
        sum(dplyr::c_across(dplyr::starts_with("d")))
      )
    ) %>%
    dplyr::ungroup()
  
  return(list(
    tri_incr_with_final = tri_incr_with_final,
    tri_incr            = tri_incr,
    flu_nowcast_date    = flu_nowcast_date,
    flu_eval_date       = flu_eval_date,
    preferred_location  = preferred_location
  ))
}


#add features epi season
add_epi_season_features <- function(df,
                                    date_col = reference_date,
                                    season_start_week = 40,
                                    season_end_week   = 20) {
  df %>%
    mutate(
      epi = MMWRweek({{ date_col }}),
      epi_year = epi$MMWRyear,
      epi_week = epi$MMWRweek
    ) %>%
    mutate(
      in_season = (epi_week >= season_start_week) | (epi_week <= season_end_week),
      
      season_start_year = case_when(
        epi_week >= season_start_week ~ epi_year,
        epi_week <= season_end_week   ~ epi_year - 1L,
        TRUE                          ~ NA_integer_
      ),
      
      season = if_else(
        is.na(season_start_year),
        NA_character_,
        paste0(season_start_year, "/", substr(season_start_year + 1L, 3, 4))
      ),
      
      season_week = case_when(
        !in_season ~ NA_integer_,
        epi_week >= season_start_week ~ (epi_week - season_start_week + 1L),
        epi_week <= season_end_week   ~ ((53L - season_start_week + 1L) + epi_week)
      ),
      
      month = month({{ date_col }})
    ) %>%
    select(-epi)
}

# add peak feature
add_peak_sofar_features <- function(df) {
  df %>%
    arrange(location, season, reference_date) %>%
    group_by(location, season) %>%
    mutate(
      peak_value_sofar = cummax(prov),
      
      peak_week_sofar = {
        sw <- season_week
        out <- rep(NA_integer_, dplyr::n())
        for (i in seq_along(sw)) {
          idx <- which(prov[1:i] == peak_value_sofar[i])[1]
          out[i] <- sw[idx]
        }
        out
      },
      
      weeks_from_peak_sofar = season_week - peak_week_sofar
    ) %>%
    ungroup()
}

#add feature from increments
make_features_from_increments <- function(df,
                                          season_start_week = 40,
                                          season_end_week   = 20) {
  
  # detect which dk columns exist
  d_cols <- grep("^d\\d+$", names(df), value = TRUE)
  if (!("d0" %in% d_cols)) stop("tri_incr_with_final must contain d0.")
  
  # ensure d1..dK exist as columns (fill missing with NA)
  # (this helps downstream loops)
  K <- max(as.integer(sub("^d", "", d_cols)))
  for (k in 0:K) {
    nm <- paste0("d", k)
    if (!nm %in% names(df)) input[[nm]] <- NA_real_
  }
  
  df <- df %>%
    mutate(
      prov = d0
    ) %>%
    add_epi_season_features(
      date_col = reference_date,
      season_start_week = season_start_week,
      season_end_week   = season_end_week
    ) %>%
    mutate(
      # transforms of prov (robustify, handle negatives)
      prov_pos   = pmax(prov, 0),
      prov_log1p = log1p(prov_pos),
      prov_sqrt  = sqrt(prov_pos),
      prov_4rt   = prov_pos^(1/4)
    ) %>%
    select(-prov_pos) %>%
    arrange(location, reference_date) %>%
    group_by(location) %>%
    mutate(
      # local dynamics on prov
      prov_lag1 = lag(prov, 1),
      prov_lag2 = lag(prov, 2),
      prov_lag3 = lag(prov, 3),
      prov_lag4 = lag(prov, 4),
      
      d1_prov = prov - lag(prov, 1),
      d2_prov = d1_prov - lag(d1_prov, 1),
      
      pct_change_1 = if_else(lag(prov, 1) <= 0, NA_real_, (prov / lag(prov, 1)) - 1),
      
      prov_rollmean_3  = slide_dbl(prov, mean, .before = 2, .complete = TRUE),
      prov_rollmean_5  = slide_dbl(prov, mean, .before = 4, .complete = TRUE),
      prov_rollmean_10 = slide_dbl(prov, mean, .before = 9, .complete = TRUE)
    ) %>%
    ungroup() %>%
    add_peak_sofar_features()
  
  # reporting-structure features using dk that exist (up to K)
  # rev_sum_j = d1+...+dj (j=1..K)
  for (j in 1:K) {
    cols <- paste0("d", 1:j)
    df[[paste0("rev_sum_", j)]] <- Reduce(`+`, df[cols])
  }
  
  # summary of first K revisions
  if (K >= 1) {
    abs_cols <- paste0("d", 1:K)
    df <- df %>%
      mutate(
        abs_rev_sum_K = rowSums(across(all_of(abs_cols), ~ abs(.x)), na.rm = FALSE),
        n_neg_K = rowSums(across(all_of(abs_cols), ~ as.integer(.x < 0)), na.rm = FALSE)
      )
  }
  
  df
}

#core lightgbm
run_quantile_lgb <- function(x_train_mat,
                             y_train,
                             x_test_mat,
                             feat_names,
                             ref_date,
                             num_bags,
                             q_levels,
                             bag_frac_rows,
                             nrounds) {
  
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
          learning_rate = 0.03,
          num_leaves = 63,
          min_data_in_leaf = 10,
          feature_fraction = 0.7,
          bagging_fraction = 0.6,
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

# pipeline to run

run_revision_nowcast_pipeline <- function(df,
                                          K,
                                          q_levels = q_labels,  #c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99),
                                          NUM_BAGS,
                                          BAG_FRAC,
                                          NROUNDS,
                                          test_n_last,
                                          season_start_week = 40,
                                          season_end_week = 20,
                                          clip_y = TRUE,
                                          clip_q_lo = 0.001,
                                          clip_q_hi = 0.999) {
  
  #browser()
  # --- build features
  feat_df <- make_features_from_increments(
    df,
    season_start_week = season_start_week,
    season_end_week   = season_end_week
  )
  
  # --- ids + targets
  id_cols <- c("location", "reference_date", "season")
  rev_targets <- paste0("d", 1:K)
  
  # feature cols: drop ids + raw triangle cols + truths
  drop_cols <- c(
    id_cols, "final_count",
    paste0("d", 0:K),   # raw triangle increments
    "prov"              # keep prov OUT of features? usually keep it IN. We'll keep it IN.
  )
  # We DO want prov as a feature, so remove it from drop_cols
  drop_cols <- setdiff(drop_cols, "prov")
  
  feature_cols <- setdiff(names(feat_df), drop_cols)
  
  #split: last N per location (by reference_date)
  split_df <- feat_df %>%
    arrange(location, reference_date) %>%
    group_by(location) %>%
    mutate(
      n_loc = n(),
      set = if_else(row_number() > n_loc - test_n_last, "test", "train")
    ) %>%
    ungroup()
  
  train_feat <- split_df %>% filter(set == "train")
  test_feat  <- split_df %>% filter(set == "test")
  
  # matrices (same for all targets)
  x_train_mat_all <- data.matrix(train_feat %>% select(all_of(feature_cols)))
  x_test_mat      <- data.matrix(test_feat  %>% select(all_of(feature_cols)))
  feat_names      <- feature_cols
  
  # store per-target predictions
  pred_list <- list()
  
  # For each delay k: train on dk (revision at that delay)
  for (k in 1:K) {
    target_k <- paste0("d", k)
    
    # training rows must have observed dk (NOT NA)
    train_k <- train_feat %>%
      filter(!is.na(.data[[target_k]]))
    
    if (nrow(train_k) < 40) {
      message("Skipping target ", target_k, " (too few training rows: ", nrow(train_k), ")")
      next
    }
    
    x_train_mat <- data.matrix(train_k %>% select(all_of(feature_cols)))
    y_train     <- train_k[[target_k]]
    
    fit <- run_quantile_lgb(
      x_train_mat = x_train_mat,
      y_train     = y_train,
      x_test_mat  = x_test_mat,
      feat_names  = feat_names,
      ref_date    = max(train_k$reference_date),
      num_bags    = NUM_BAGS,
      q_levels    = q_levels,
      bag_frac_rows = BAG_FRAC,
      nrounds     = NROUNDS
    )
    
    # bag-mean per quantile for dk
    pred_q <- sapply(seq_along(q_levels), function(qi) {
      rowMeans(fit$test_preds_by_bag[, , qi], na.rm = TRUE)
    }) |> as.data.frame()
    
    q_names <- gsub("\\.", "", sprintf("%0.3f", q_levels))
    colnames(pred_q) <- paste0(target_k, "_q", q_names)
    
    # optional: clip predictions to training range
    if (clip_y) {
      lo <- quantile(y_train, clip_q_lo, na.rm = TRUE)
      hi <- quantile(y_train, clip_q_hi, na.rm = TRUE)
      pred_q <- pred_q %>% mutate(across(everything(), ~ pmin(pmax(.x, lo), hi)))
    }
    
    pred_list[[target_k]] <- pred_q
  }
  
  # bind all dk predictions
  pred_revisions_wide <- bind_cols(pred_list)
  
  out_test <- test_feat %>%
    transmute(
      date = reference_date,
      location,
      prov = d0,               # as-of nowcast
      final_truth = final_count
    ) %>%
    bind_cols(pred_revisions_wide)
  
  # build FINAL quantiles by summing prov + sum_k pred(dk)_q
  q_names <- gsub("\\.", "", sprintf("%0.3f", q_levels))
  
  for (qn in q_names) {
    cols_this_q <- paste0("d", 1:K, "_q", qn)
    # some dk models might be missing if skipped; treat missing as 0 contribution
    present <- intersect(cols_this_q, names(out_test))
    
    out_test[[paste0("nowcast_q", qn)]] <- out_test$prov +
      if (length(present) == 0) 0 else rowSums(out_test[present], na.rm = TRUE)
  }
  
  # inal plotting df (common quantiles)
  get_qcol <- function(q) paste0("nowcast_q", gsub("\\.", "", sprintf("%0.3f", q)))
  
  plot_df_final <- out_test %>%
    transmute(
      date, location, prov, final_truth, 
      nowcast_q025 = .data[[get_qcol(0.025)]],
      nowcast_q25  = .data[[get_qcol(0.250)]],
      nowcast_q50  = .data[[get_qcol(0.500)]],
      nowcast_q75  = .data[[get_qcol(0.750)]],
      nowcast_q975 = .data[[get_qcol(0.975)]]
    )
  
  # ---- long format revision predictions (optional nice for analysis)
  pred_revisions_long <- out_test %>%
    select(date, location, starts_with("d")) %>%
    pivot_longer(
      cols = -c(date, location),
      names_to = "target_q",
      values_to = "pred"
    ) %>%
    separate(target_q, into = c("target", "q"), sep = "_q", remove = FALSE) %>%
    mutate(
      delay = as.integer(sub("^d", "", target)),
      q = as.numeric(q) / 1000
    )
  
  list(
    feat_df = feat_df,
    feature_cols = feature_cols,
    train_feat = train_feat,
    test_feat = test_feat,
    out_test = out_test,
    pred_revisions_long = pred_revisions_long,
    plot_df_final = plot_df_final
  )
}

