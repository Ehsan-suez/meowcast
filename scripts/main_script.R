###gradient boosting based flu hospitalization nowcasting

N_TEST_WEEKS <- 5 #how many most recent weeks you want to nowcast for
num_bags     <- 100
nrounds      <- 100
bag_frac     <- 0.7
q_labels     <- c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99)
k            <- 4 #define number of  delay you want to see. maybe anywhere between 3-5!

source("scripts/pre_processing.R")
source("scripts/helper.R")

flu_data #this is the flu database directly built from flusight github page


#now making the dataframe that we use to fit our model
#select any of 1-10 dates for nowcast date
#select any of the 1-3 for eval date
#select US for now
input_df <- make_tri_incr_with_final(
  data = flu_data,
  n_test_weeks = N_TEST_WEEKS,
  K = k,
  choose_interactively = TRUE
)

#using the nowcast_dtae, eval_date and location, let's see how it looks
input_df

#lets get the dataframe for running the model
input_df_fr_gbqr <- input_df$tri_incr_with_final
input_df_fr_gbqr


# run gbqr pipeline on the tri_incr_with_final dataframe
run_meowcast <- run_revision_nowcast_pipeline(df = input_df_fr_gbqr, 
                                              K = k,
                                              NUM_BAGS = num_bags,
                                              BAG_FRAC = bag_frac,
                                              NROUNDS  = nrounds,
                                              test_n_last = N_TEST_WEEKS)



run_meowcast$feat_df
run_meowcast$train_feat
run_meowcast$test_feat
run_meowcast$out_test
run_meowcast$pred_revisions_long
run_meowcast$plot_df_final #probabilistic nowcasting



#now make the appropriate dataframe
rev_cols <- sort(unique(run_meowcast$pred_revisions_long$target)) # e.g. "d1" "d2" "d3"
K <- max(as.integer(sub("^d", "", rev_cols)))

#median prediction with long format
rev_wide_med <- run_meowcast$pred_revisions_long %>%
  filter(q == 0.5) %>%
  select(date, location, target, pred) %>%
  mutate(target = as.character(target)) %>%
  pivot_wider(
    names_from  = target,      # "d1","d2",...
    values_from = pred
  )
rev_wide_med

# Join to your observed triangle (tri_incr) and fill missing with preds
library(dplyr)
library(rlang)

as_of_data_without_delay <- input_df$tri_incr

tri_completed_med <- as_of_data_without_delay %>%
  left_join(
    rev_wide_med,
    by = c("reference_date" = "date", "location"),
    suffix = c("_obs", "_pred")
  ) %>%
  mutate(
    !!!setNames(
      lapply(rev_cols, function(col) {
        expr(coalesce(.data[[!!paste0(col, "_pred")]],
                      .data[[!!paste0(col, "_obs")]]))
      }),
      rev_cols
    )
  ) %>%
  select(location, reference_date, d0, all_of(rev_cols))

tri_completed_med
tail(tri_completed_med) #nowcast with delay

