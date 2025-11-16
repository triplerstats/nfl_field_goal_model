library(nflreadr)
library(tidyverse)
library(gt)

pbp_data <- load_pbp(seasons = c(2025:2025))

# load rosters data
rosters_df <- load_rosters(seasons = 2025)

pbp_fg_xp <- pbp_data %>%
  filter(play_type %in% c("field_goal", "extra_point"))

# group by field goal kicker
kicker_summary <- pbp_fg_xp %>%
  filter(season %in% c(2025)) %>%
  group_by(kicker_player_name) %>%
  summarize(extra_point_attempts = sum(extra_point_attempt, na.rm = TRUE),
            extra_points_made = sum(ifelse(!is.na(extra_point_attempt), ifelse(extra_point_result == "good", 1, 0)), na.rm = TRUE),
            field_goal_attempts = sum(field_goal_attempt, na.rm = TRUE),
            field_goals_made = sum(ifelse(!is.na(field_goal_attempt), ifelse(field_goal_result == "made", 1, 0)), na.rm = TRUE))