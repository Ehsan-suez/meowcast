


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
  library(httr)
  library(jsonlite)
  library(purrr)
  library(dplyr)
  library(stringr)
  library(readr)
})



############################################################

OUT_DIR <- "results/aim3_triangle_us"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)


repo <- "cdcepi/FluSight-forecast-hub"
path <- "auxiliary-data/target-data-archive"
api_url <- sprintf("https://api.github.com/repos/%s/contents/%s?ref=main", repo, path)
res <- httr::GET(api_url, httr::user_agent("R"))
stopifnot(httr::status_code(res) == 200)
items <- jsonlite::fromJSON(httr::content(res, as = "text", encoding = "UTF-8"))

# keep only CSVs (optionally filter to a specific target prefix)
csv_items <- items %>%
  as_tibble() %>%
  filter(type == "file", str_detect(name, "\\.csv$")) %>%
  # Example: only hospital admissions snapshots (edit this pattern to match your files)
  filter(str_detect(name, "^target-hospital-admissions_\\d{4}-\\d{2}-\\d{2}\\.csv$|^target-hospital-admissions-flu_\\d{4}-\\d{2}-\\d{2}\\.csv$"))

flu_us <- purrr::map_dfr(csv_items$download_url, \(u) {
  df <- readr::read_csv(u, show_col_types = FALSE)
  report_date <- as.Date(str_extract(basename(u), "\\d{4}-\\d{2}-\\d{2}"))
  df %>% mutate(report_date = report_date)
}) %>%
  transmute(
    location       = as.character(location),
    reference_date = as.Date(date),
    report_date    = as.Date(report_date),
    count          = as.numeric(value)
  ) %>%
  filter(!is.na(location), !is.na(reference_date), !is.na(report_date), !is.na(count)) %>%
  arrange(location, reference_date, report_date)



#add season tag
add_season <- function(df) {
  df %>%
    mutate(
      in_season = month(reference_date) >= 10 | month(reference_date) <= 5,
      season_end_year = case_when(
        month(reference_date) >= 10 ~ year(reference_date) + 1L,
        month(reference_date) <=  5 ~ year(reference_date),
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


# Base triangle dataset: keep only Oct–May dates + cap revisions at season end

flu_tri <- flu_us %>%
  add_season() %>%
  #filter(in_season) %>%
  filter(report_date <= season_end_date)  # <-- the in-season "final" cap


# first/last per (location, season, date) WITH CAP

first_last <- flu_tri %>%
  arrange(location, season, reference_date, report_date) %>%
  group_by(location, season, season_end_date, reference_date) %>%
  summarise(
    first_report_date = first(report_date),
    first_count      = first(count),
    last_report_date  = last(report_date),   # last revision before May cutoff
    last_count      = last(count),        # "final within season"
    .groups = "drop"
  )

#first_last <- first_last |> filter(location == "US")

tri_lags <- flu_tri %>%
  inner_join(
    first_last %>% select(location, season, season_end_date, reference_date, first_report_date),
    by = c("location", "season", "season_end_date", "reference_date")
  ) %>%
  mutate(
    lag_weeks = as.integer(difftime(report_date, first_report_date, units = "weeks"))
  ) %>%
  filter(lag_weeks >= 0) %>%
  arrange(location, season, reference_date, lag_weeks, report_date) %>%
  group_by(location, season, reference_date, lag_weeks) %>%
  summarise(
    count = last(count),
    report_date = last(report_date),
    .groups = "drop"
  )



# lag_convergence <- tri_lags %>%
#   arrange(location, season, reference_date, lag_weeks) %>%
#   group_by(location, season, reference_date) %>%
#   summarise(
#     initial = count[which.min(lag_weeks)],
#     final = count[which.max(lag_weeks)],
#     lo = 0.98 * final,
#     hi = 1.02 * final,
#     
#     lags_to_final = {
#       idx <- which(count >= lo & count <= hi)
#       if (length(idx) == 0) NA_integer_ else lag_weeks[min(idx)]
#     },
#     
#     .groups = "drop"
#   ) %>%
#   select(location, season, reference_date, lags_to_final)
# 
# summary_lags_by_loc <- lag_convergence %>%
#   group_by(location) %>%
#   summarise(
#     mean_lag = mean(lags_to_final, na.rm = F),
#     median_lag = median(lags_to_final, na.rm = F),
#     n = n()
#   ) %>%
#   arrange(mean_lag) #it gives us 3. for US to be 3, make it 1%

flu_data <- tri_lags %>%
  filter(lag_weeks %in% 0:5) %>%
  arrange(location, season, reference_date, lag_weeks) %>%
  group_by(location, season, reference_date) %>%
  mutate(
    diff_from_prev = count - lag(count)
  ) %>%
  ungroup() %>%
  mutate(
    diff_from_prev = if_else(is.na(diff_from_prev), count, diff_from_prev)
  ) %>%
  select(-count, -season) %>%   # keep report_date!
  rename(
    delay = lag_weeks,
    count = diff_from_prev
  )
