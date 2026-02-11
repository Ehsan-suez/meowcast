first_last_rev <- first_last %>%
  mutate(
    revision_abs = last_value - first_value,
    revision_pct = 100 * (last_value - first_value) / first_value
  )
unique(first_last_rev$season)

first_last_rev_filtered <- first_last_rev %>%
  filter(season_end_date < max(season_end_date, na.rm = TRUE))

first_last_rev_us <- first_last_rev_filtered %>%
  filter(location == "US")
unique(first_last_rev_us$location)
unique(first_last_rev_us$season)

p_a <- ggplot(first_last_rev_us, aes(x = date)) +
  geom_line(aes(y = first_value, linetype = "Initial"),
            alpha = 0.7) +
  geom_line(aes(y = last_value, linetype = "Final")) +
  facet_wrap(~ season, scales = "free_x") +
  scale_linetype_manual(
    values = c("Initial" = "dashed", "Final" = "solid"),
    name = NULL
  ) +
  labs(
    y = "Reported value"
  ) +
  theme_bw() +
  theme(
    legend.position = "right",
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

first_last_rev_us <- first_last_rev_us %>%
  mutate(revision_pct_cap = pmax(pmin(revision_pct, 200), -200))

p_b <- ggplot(first_last_rev_us, aes(x = date)) +
  geom_hline(aes(yintercept = 0, linetype = "Initial"),
             color = "grey50") +
  geom_line(aes(y = revision_pct_cap, linetype = "Final"),
            linewidth = 0.8) +
  facet_wrap(~ season, scales = "free_x") +
  scale_linetype_manual(
    values = c("Final" = "solid", "Initial" = "dashed"),
    name = NULL
  ) +
  labs(y = "Revision (%)") +
  theme_bw() +
  theme(
    legend.position = "right",
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

library(dplyr)

weeks_to_final <- tri_lags %>%
  group_by(location, season, date) %>%
  arrange(lag_weeks) %>%
  mutate(final_value = value[which.max(lag_weeks)]) %>%   # value at last lag
  summarise(
    final_value = first(final_value),
    lag_final   = max(lag_weeks),
    weeks_to_reach_final = min(lag_weeks[value == final_value]),
    .groups = "drop"
  )
weeks_to_final_us <- weeks_to_final %>%
  filter(location == "US")

weeks_to_final_us_filt <- weeks_to_final_us %>%
  filter(season != max(season))



p_wtf <- ggplot(weeks_to_final_us_filt,
                aes(x = date, y = weeks_to_reach_final)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ season, scales = "free_x") +
  scale_y_continuous(
    breaks = c(5, 10, 15, 20, 25)
  ) +
  labs(
    x = "Dates",
    y = "Weeks to reach final"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p_wtf


out_dir <- "figures"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = file.path(out_dir, "flu_us_revision_weeks-needed_first_vs_final_by_season.jpg"),
  plot     = p_wtf,
  width    = 8,
  height   = 6,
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

df_big <- first_last_rev_filtered %>%
  filter(location %in% names(fips_to_state)) %>%
  mutate(state = fips_to_state[location])
library(ggplot2)

p_c <- ggplot(df_big, aes(x = date)) +
  geom_line(aes(y = last_value, linetype = "Final"), linewidth = 0.6) +
  geom_line(aes(y = first_value, linetype = "Initial"), linewidth = 0.6) +
  facet_grid(state ~ season, scales = "free_x") +
  scale_linetype_manual(
    name = NULL,
    values = c("Initial" = "dashed", "Final" = "solid")
  ) +
  labs(
    x = NULL,
    y = "Reported value"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(face = "bold", size = 10),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

ggsave(
  filename = file.path(out_dir, "flu_bigstates_first_vs_final_by_season.jpg"),
  plot     = p_c,
  width    = 6,
  height   = 8,
  units    = "in",
  dpi      = 300
) 

library(ggplot2)

df_big_pct <- df_big %>%
  mutate(revision_pct_cap = pmax(pmin(revision_pct, 100), -100))

p_d <- ggplot(df_big_pct, aes(date)) +
  geom_hline(aes(yintercept = 0, linetype = "Initial"),
             color = "grey50") +
  geom_line(aes(y = revision_pct_cap, linetype = "Final"),
            linewidth = 0.5) +
  facet_grid(state ~ season, scales = "free_x") +
  scale_linetype_manual(
    values = c("Final" = "solid", "Initial" = "dashed"),
    name = NULL
  ) +
  scale_y_continuous(
    limits = c(-100, 100),
    breaks = c(-100, 0, 100),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    x = NULL,
    y = "Revision (%)"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(face = "bold", size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    legend.position = "right"
  )


ggsave(
  filename = file.path(out_dir, "flu_bigstates_revision_percentage_first_vs_final_by_season.jpg"),
  plot     = p_d,
  width    = 6,
  height   = 8,
  units    = "in",
  dpi      = 300
) 


######
first_last_rsv_rev <- first_last_rsv %>%
  mutate(
    revision_abs = last_value - first_value,
    revision_pct = 100 * (last_value - first_value) / first_value
  )
unique(first_last_rsv_rev$season)

first_last_rsv_rev_filtered <- first_last_rsv_rev %>%
  filter(season_end_date < max(season_end_date, na.rm = TRUE))

first_last_rsv_rev_us <- first_last_rsv_rev_filtered %>%
  filter(location == "US")
unique(first_last_rsv_rev_us$location)
unique(first_last_rsv_rev_us$season)

p_a_rsv <- ggplot(first_last_rsv_rev_us, aes(x = date)) +
  geom_line(aes(y = first_value, linetype = "Initial"),
            alpha = 0.7) +
  geom_line(aes(y = last_value, linetype = "Final")) +
  facet_wrap(~ season, scales = "free_x") +
  scale_linetype_manual(
    values = c("Initial" = "dashed", "Final" = "solid"),
    name = NULL
  ) +
  labs(
    y = "Reported value"
  ) +
  theme_bw() +
  theme(
    legend.position = "right",
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
p_a_rsv

out_dir <- "figures"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = file.path(out_dir, "rsv_us_first_vs_final_by_season.jpg"),
  plot     = p_a_rsv,
  width    = 8,
  height   = 6,
  units    = "in",
  dpi      = 300
)

#first_last_rsv_rev_us <- first_last_rsv_rev_us %>%
#  mutate(revision_pct_cap = pmax(pmin(revision_pct, 200), -200))

p_b_rsv <- ggplot(first_last_rsv_rev_us, aes(x = date)) +
  geom_hline(aes(yintercept = 0, linetype = "Initial"),
             color = "grey50") +
  geom_line(aes(y = revision_pct, linetype = "Final"), #can be changed to cap
            linewidth = 0.8) +
  facet_wrap(~ season, scales = "free_x") +
  scale_linetype_manual(
    values = c("Final" = "solid", "Initial" = "dashed"),
    name = NULL
  ) +
  labs(y = "Revision (%)") +
  theme_bw() +
  theme(
    legend.position = "right",
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
p_b_rsv

ggsave(
  filename = file.path(out_dir, "rsv_us_revision_percent_first_vs_final_by_season.jpg"),
  plot     = p_b_rsv,
  width    = 8,
  height   = 6,
  units    = "in",
  dpi      = 300
)

library(dplyr)

weeks_to_final_rsv <- tri_lags_rsv %>%
  group_by(location, season, date) %>%
  arrange(lag_weeks) %>%
  mutate(final_value = value[which.max(lag_weeks)]) %>%   # value at last lag
  summarise(
    final_value = first(final_value),
    lag_final   = max(lag_weeks),
    weeks_to_reach_final_rsv = min(lag_weeks[value == final_value]),
    .groups = "drop"
  )
weeks_to_final_us_rsv <- weeks_to_final_rsv %>%
  filter(location == "US") |>
  filter(season != max(season))



p_wtf_rsv <- ggplot(weeks_to_final_us_rsv,
                    aes(x = date, y = weeks_to_reach_final_rsv)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ season, scales = "free_x") +
  scale_y_continuous(
    breaks = c(5, 10, 15, 20, 25)
  ) +
  labs(
    x = "Dates",
    y = "Weeks to reach final"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p_wtf_rsv

ggsave(
  filename = file.path(out_dir, "rsv_us_revision_weeks_needed_first_vs_final_by_season.jpg"),
  plot     = p_wtf_rsv,
  width    = 8,
  height   = 6,
  units    = "in",
  dpi      = 300
)

fips_to_state <- c(
  "06" = "CA",
  "12" = "FL",
  "13" = "GA",
  "17" = "IL",
  "26" = "MI",
  "36" = "NY",
  "37" = "NC",
  "39" = "OH",
  "42" = "PA",
  "48" = "TX"
)

df_big_rsv <- first_last_rsv_rev_filtered %>%
  filter(location %in% names(fips_to_state)) %>%
  mutate(state = fips_to_state[location])
library(ggplot2)

p_c_rsv <- ggplot(df_big_rsv, aes(x = date)) +
  geom_line(aes(y = last_value, linetype = "Final"), linewidth = 0.6) +
  geom_line(aes(y = first_value, linetype = "Initial"), linewidth = 0.6) +
  facet_grid(state ~ season, scales = "free_x") +
  scale_linetype_manual(
    name = NULL,
    values = c("Initial" = "dashed", "Final" = "solid")
  ) +
  labs(
    x = NULL,
    y = "Reported value"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(face = "bold", size = 10),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

ggsave(
  filename = file.path(out_dir, "rsv_bigstates_first_vs_final_by_season.jpg"),
  plot     = p_c_rsv,
  width    = 6,
  height   = 8,
  units    = "in",
  dpi      = 300
) 

df_big_rsv_pct <- df_big_rsv %>%
  mutate(revision_pct_cap = pmax(pmin(revision_pct, 100), -100))

p_d_rsv <- ggplot(df_big_rsv_pct, aes(date)) +
  geom_hline(aes(yintercept = 0, linetype = "Initial"),
             color = "grey50") +
  geom_line(aes(y = revision_pct_cap, linetype = "Final"),
            linewidth = 0.5) +
  facet_grid(state ~ season, scales = "free_x") +
  scale_linetype_manual(
    values = c("Final" = "solid", "Initial" = "dashed"),
    name = NULL
  ) +
  # scale_y_continuous(
  #   limits = c(-100, 100),
  #   breaks = c(-100, 0, 100),
  #   labels = function(x) paste0(x, "%")
  # ) +
  labs(
    x = NULL,
    y = "Revision (%)"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(face = "bold", size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    legend.position = "right"
  )


ggsave(
  filename = file.path(out_dir, "rsv_bigstates_revision_percentage_first_vs_final_by_season.jpg"),
  plot     = p_d_rsv,
  width    = 6,
  height   = 8,
  units    = "in",
  dpi      = 300
) 

