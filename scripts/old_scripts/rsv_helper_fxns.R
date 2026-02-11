# RSV archive loader (matches your flu pattern)

process_file <- function(f) {
  issue_date <- as.Date(stringr::str_extract(basename(f), "\\d{4}-\\d{2}-\\d{2}"))
  
  readr::read_csv(
    f,
    col_types = readr::cols(
      location    = readr::col_character(),
      date        = readr::col_date(),
      age_group   = readr::col_character(),
      target      = readr::col_character(),
      value       = readr::col_double(),
      population  = readr::col_double()
    ),
    show_col_types = FALSE
  ) %>%
    dplyr::mutate(issue_date = issue_date)
}

process_rsv_archives <- function(archive_files, locations) {
  purrr::map_dfr(archive_files, process_file) %>%
    dplyr::left_join(
      locations %>% dplyr::select(location, location_name),
      by = "location"
    ) %>%
    dplyr::transmute(
      location      = as.character(location),
      location_name = as.character(location_name),
      date          = as.Date(date),
      issue_date    = as.Date(issue_date),
      value         = as.numeric(round(value)),
      population    = as.numeric(population),
      target        = as.character(target),
      age_group     = as.character(age_group)
    ) %>%
    dplyr::filter(
      !is.na(location),
      !is.na(date),
      !is.na(issue_date),
      !is.na(value),
      age_group == "0-130",
      target == "inc hosp",
      date >= as.Date("2022-01-01"),
      !location %in% c("37", "53")
    ) %>%
    dplyr::select(-age_group) %>%
    dplyr::arrange(location, date, issue_date) %>%
    select(location, date, issue_date, value)
}

add_season <- function(df) {
  df %>%
    dplyr::mutate(
      in_season = lubridate::month(date) >= 10 | lubridate::month(date) <= 5,
      
      season_end_year = dplyr::case_when(
        lubridate::month(date) >= 10 ~ lubridate::year(date) + 1L,
        lubridate::month(date) <= 5 ~ lubridate::year(date),
        TRUE ~ NA_integer_
      ),
      
      season = dplyr::if_else(
        is.na(season_end_year),
        NA_character_,
        paste0(season_end_year - 1L, "/", substr(season_end_year, 3, 4))
      ),
      
      season_end_date = dplyr::if_else(
        is.na(season_end_year),
        as.Date(NA),
        as.Date(paste0(season_end_year, "-05-31"))
      )
    )
}

process_rsv_truth <- function(TRUTH_CSV_PATH, locations) {
  readr::read_csv(TRUTH_CSV_PATH, show_col_types = FALSE) %>%
    dplyr::left_join(
      locations %>% dplyr::select(location, location_name),
      by = "location"
    ) %>%
    dplyr::transmute(
      location      = as.character(location),
      location_name = as.character(location_name),
      date          = as.Date(date),
      population    = as.numeric(population),
      target        = as.character(target),
      age_group     = as.character(age_group),
      final_truth   = as.numeric(round(value))
    ) %>%
    dplyr::filter(
      !is.na(location),
      !is.na(date),
      age_group == "0-130",
      target == "inc hosp",
      date >= as.Date("2022-01-01"),
      !location %in% c("37", "53")
    ) %>%
    dplyr::arrange(location, date) %>%
    dplyr::select(location, date, final_truth)
}
