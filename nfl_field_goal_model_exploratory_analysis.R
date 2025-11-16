packages <- c("tidyverse", "magrittr", "gt", "xgboost", "ROCR",
              "cowplot",
              #"rstanarm", "rjags", "invgamma", 
              #"bayesplot", "tidybayes", "quantreg", "Ckmeans.1d.dp",
              "nflfastR")

install.packages(setdiff(packages, rownames(installed.packages())))

library(tidyverse)
library(gt)
library(nflfastR)
library(cowplot)
library(ggrepel)

# load data files
load(file = "pbp_fg_model.Rdata")

# data exploration -----------------------------------------------------------------------------------------------------

# missing data by season
variables_missing_by_season <- pbp_fg_model |>
  group_by(season) |>
  summarize(weather = mean(ifelse(is.na(weather), 1, 0)),
            roof = mean(ifelse(is.na(roof), 1, 0)),
            surface = mean(ifelse(is.na(surface), 1, 0)),
            outdoor_indicator = mean(ifelse(is.na(outdoor_indicator), 1, 0)),
            temperature = mean(ifelse(is.na(temperature), 1, 0)),
            wind_gusts_indicator = mean(ifelse(is.na(wind_gusts_indicator), 1, 0)),
            wind_mph = mean(ifelse(is.na(wind_mph), 1, 0)),
            wind_gusts_mph = mean(ifelse(is.na(wind_gusts_mph), 1, 0))) |>
  pivot_longer(cols = !c(season), names_to = "variable_name", values_to = "missing_rate")

# plot field goal percentage by distance (dot size based on number of attempts)
pbp_fg_model |>
  #mutate(fg_distance = yardline_100 + 17) |>
  group_by(field_goal_distance) |>
  summarize(fg_attempts = n(),
            fg_percent = mean(field_goal_result_binary, na.rm = TRUE)) |>
  ggplot(aes(x = field_goal_distance, y = fg_percent)) +
  geom_point(aes(size = fg_attempts)) +
  geom_smooth() +
  scale_y_continuous(labels = scales::percent) +
  theme_bw() +
  labs(title = "Field Goal % by Distance",
       x = "Distance (yards)",
       y = "Field Goal %",
       size = "Field Goal Attempts")

# field goals by distance and indoor/outdoor
plot_fg_distance_indoor_outdoor <- pbp_fg_model |>
  #mutate(fg_distance = yardline_100 + 17) |>
  mutate(outdoor_indicator_string = ifelse(outdoor_indicator == 1, "Outdoor", "Indoor")) |>
  group_by(field_goal_distance, outdoor_indicator_string) |>
  summarize(fg_attempts = n(),
            fg_percent = mean(field_goal_result_binary, na.rm = TRUE)) |>
  ggplot(aes(x = field_goal_distance, y = fg_percent)) +
  geom_point(aes(size = fg_attempts)) +
  geom_smooth() +
  scale_y_continuous(labels = scales::percent) +
  theme_bw() +
  labs(title = "Field Goal % by Distance",
       x = "Distance (yards)",
       y = "Field Goal %",
       size = "Field Goal Attempts") +
  facet_wrap(~ outdoor_indicator_string)

# field goals by distance trend over seasons
pbp_fg_model |>
  #mutate(fg_distance = yardline_100 + 17) |>
  mutate(fg_distance_cut = cut(field_goal_distance, breaks = c(0, 25, 30, 35, 40, 45, 50, 55, 99), include.lowest = TRUE, right = FALSE)) |>
  group_by(fg_distance_cut, season) |>
  summarize(fg_attempts = n(),
            fg_percent = mean(field_goal_result_binary, na.rm = TRUE)) |>
  ggplot(aes(x = season, y = fg_percent, color = fg_distance_cut)) +
  geom_line(linewidth = 2) +
  geom_point(size = 3) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_colour_viridis_d() +
  theme_bw() +
  labs(title = "Field Goal % by Distance",
       x = "Season",
       y = "Field Goal %",
       size = "Field Goal Attempts") #+ facet_wrap(~ fg_distance_cut)

# field goals by distance trend over seasons
plot_fg_distance_by_season <- pbp_fg_model |>
  #mutate(fg_distance = yardline_100 + 17) |>
  mutate(outdoor_indicator_string = ifelse(outdoor_indicator == 1, "Outdoor", "Indoor")) |>
  mutate(fg_distance_cut = cut(field_goal_distance, breaks = c(0, 25, 30, 35, 40, 45, 50, 55, 99), include.lowest = TRUE, right = FALSE)) |>
  group_by(fg_distance_cut, outdoor_indicator_string, season) |>
  summarize(fg_attempts = n(),
            fg_percent = mean(field_goal_result_binary, na.rm = TRUE)) |>
  ggplot(aes(x = season, y = fg_percent, color = outdoor_indicator_string)) +
  geom_line(linewidth = 2) +
  geom_point(size = 3) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_colour_viridis_d() +
  theme_bw() +
  labs(title = "Field Goal % by Distance",
       x = "Season",
       y = "Field Goal %",
       size = "Field Goal Attempts") + facet_wrap(~ fg_distance_cut)

pbp_fg_model |>
  #mutate(fg_distance = yardline_100 + 17) |>
  mutate(fg_distance_cut = cut(field_goal_distance, breaks = c(0, 25, 30, 35, 40, 45, 50, 55, 99), include.lowest = TRUE, right = FALSE)) |>
  group_by(fg_distance_cut, outdoor_indicator) |>
  summarize(attempts = n(),
            fg_percent = mean(field_goal_result_binary, na.rm = TRUE))

plot_grid(plot_fg_distance_indoor_outdoor, plot_fg_distance_by_season, 
          labels = c('by Indoor/Outdoor', 'by season'),
          label_y = 0.9,
          label_x = 0.7,
          label_size = 10)

# using cowplot to draw an image on the graph
# ggdraw() + draw_image(logo_file, scale = 0.5) + draw_plot(p)

# inspect wind gusts variable
wind_mph_summary <- pbp_fg_model |>
  mutate(fg_distance_cut = cut(field_goal_distance, breaks = c(0, 25, 30, 35, 40, 45, 50, 55, 99), include.lowest = TRUE, right = FALSE)) |>
  filter(outdoor_indicator == 1) |>
  group_by(fg_distance_cut, wind_mph) |>
  summarize(plays = n(),
            fg_percent = mean(field_goal_result_binary))

# graph to examine differences in kicking on turf and grass
pbp_fg_model |>
  #mutate(fg_distance = yardline_100 + 17) |>
  mutate(outdoor_indicator_string = ifelse(outdoor_indicator == 1, "Outdoor", "Indoor")) |>
  mutate(grass_indicator_string = ifelse(grass_indicator == 1, "Grass", "Turf/Other")) |>
  mutate(fg_distance_cut = cut(field_goal_distance, breaks = c(0, 25, 30, 35, 40, 45, 50, 55, 99), include.lowest = TRUE, right = FALSE)) |>
  group_by(fg_distance_cut, outdoor_indicator_string, grass_indicator_string, season) |>
  summarize(fg_attempts = n(),
            fg_percent = mean(field_goal_result_binary, na.rm = TRUE)) |>
  ggplot(aes(x = season, y = fg_percent, color = fg_distance_cut)) +
  geom_line(linewidth = 2) +
  geom_point(size = 3) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_colour_viridis_d() +
  theme_bw() +
  labs(title = "Field Goal % by Distance",
       x = "Season",
       y = "Field Goal %",
       size = "Field Goal Attempts") + facet_grid(outdoor_indicator_string ~ grass_indicator_string)