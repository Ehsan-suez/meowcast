knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)
install.packages("baselinenowcast")
library(baselinenowcast)
library(ggplot2)
library(dplyr)
library(tidyr)
###
nowcast_date <- "2021-08-01"
eval_date <- "2021-10-01"

target_data <- filter(
  germany_covid19_hosp,
  location == "DE", age_group == "00+",
  report_date <= eval_date,
  reference_date <= nowcast_date
)
target_data
tail(target_data)


latest_data <- target_data |>
  group_by(reference_date) |>
  summarise(final_count = sum(count))
latest_data
tail(latest_data)


observed_data <- filter(
  target_data,
  report_date <= nowcast_date
)

head(observed_data)
tail(observed_data)


initial_reports <- observed_data |>
  group_by(reference_date) |>
  summarise(initial_count = sum(count))


plot_data <- ggplot() +
  geom_line(
    data = initial_reports,
    aes(x = reference_date, y = initial_count), color = "darkred"
  ) +
  geom_line(
    data = latest_data,
    aes(x = reference_date, y = final_count), color = "black"
  ) +
  theme_bw() +
  xlab("Reference date") +
  ylab("Confirmed admissions") +
  scale_y_continuous(trans = "log10") +
  ggtitle("Comparing initially reported and later observed cases")


max_delay <- 30
scale_factor <- 3
prop_delay <- 0.5
rep_tri_full <- as_reporting_triangle(observed_data)
summary(rep_tri_full)


rep_tri <- truncate_to_delay(rep_tri_full, max_delay = max_delay)

triangle_df <- as.data.frame(rep_tri) |>
  mutate(time = as.numeric(factor(reference_date)))

plot_triangle <- ggplot(
  triangle_df,
  aes(x = delay, y = time, fill = count)
) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(title = "Reporting triangle", x = "Delay", y = "Time") +
  theme_bw() +
  scale_y_reverse()
plot_triangle
