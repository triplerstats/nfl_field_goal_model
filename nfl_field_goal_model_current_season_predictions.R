packages <- c("tidyverse", "magrittr", "gt", 
              "nflfastR")

install.packages(setdiff(packages, rownames(installed.packages())))

library(tidyverse)
library(gt)
library(nflfastR)
#library(xgboost)
library(jtools)
library(ggrepel)

# load in roster data and NFL logos -----------------------------------------

# team logos
nfl_logos <- nflfastR::teams_colors_logos

# from NFL FastR Readme
roster_data <- nflfastR::fast_scraper_roster(2025:2025)
roster_data$gsis_id <- str_trim(roster_data$gsis_id, side = c("left"))

# get play-by-play data ------------------------------------------------------------------------------------------------

## import play-by-play data from specified seasons
## weather data missing before 2015
seasons <- 2025:2025

pbp <- nflfastR::load_pbp(seasons)


pbp_fg <- pbp |> filter(play_type %in% c("field_goal"))

# filter out blocked field goals
pbp_fg <- pbp_fg |> filter(field_goal_result != "blocked")

# missing variables by season
pbp_fg |> group_by(season) |> 
  summarize(plays = n(), 
            na_weather = sum(is.na(weather)))

# count of kicks with missing weather variable by season, stadium, and roof status
pbp_fg |> 
  filter(is.na(weather)) |> 
  group_by(season, stadium_id, roof) |> 
  summarize(plays = n())

# only 8 of these have the roof open (and potentially exposed to weather) - all are in Dallas in 2023 (could just remove them?)
pbp_fg_model <- pbp_fg |> filter(!(is.na(weather) & roof %in% c("outdoors", "open")))

# this is where the variables for possible use in model fitting are selected 
pbp_fg_model <- pbp_fg_model |> select(field_goal_result, kicker_player_name, play_type, season, season_type, week,
                                        posteam, home_team, posteam_score, defteam_score, score_differential,
                                        yardline_100, weather, roof, surface, temp, wind, stadium_id,
                                        qtr, game_half, half_seconds_remaining, game_seconds_remaining, desc,
                                        drive_play_count, drive_time_of_possession) |>
  mutate(field_goal_result_binary = ifelse(field_goal_result == "made", 1, 0)) |>
  mutate(outdoor_indicator = ifelse(!is.na(roof), ifelse(roof %in% c("outdoors", "open"), 1, 0), 1)) |>
  mutate(postseason_indicator = ifelse(season_type == "POST", 1, 0)) |>
  mutate(denver_home_indicator = ifelse(home_team == "DEN", 1, 0)) |>
  mutate(score_differential_absolute_value = abs(score_differential)) |>
  mutate(field_goal_distance = yardline_100 + 17)

# cleaning up and creating weather-related variables -------------------------------------------------------------------

# splitting up weather field
pbp_fg_model$weather_temp_start_pos <- NA
pbp_fg_model$weather_temp_end_pos <- NA
pbp_fg_model$weather_degree_pos <- NA
pbp_fg_model$weather_humidity_start_pos <- NA
pbp_fg_model$weather_humidity_end_pos <- NA
pbp_fg_model$weather_wind_start_pos <- NA
pbp_fg_model$weather_wind_end_pos <- NA

pbp_fg_model$weather_temp_start_pos <- str_locate(pbp_fg_model$weather, pattern = "Temp: ")[,1]
pbp_fg_model$weather_temp_end_pos <- str_locate(pbp_fg_model$weather, pattern = "Temp: ")[,2]
pbp_fg_model$weather_degree_pos <- str_locate(pbp_fg_model$weather, pattern = "\\°")[,1]
pbp_fg_model$weather_humidity_start_pos <- str_locate(pbp_fg_model$weather, pattern = "Humidity: ")[,1]
pbp_fg_model$weather_humidity_end_pos <- str_locate(pbp_fg_model$weather, pattern = "Humidity: ")[,2]
pbp_fg_model$weather_wind_start_pos <- str_locate(pbp_fg_model$weather, pattern = "Wind: ")[,1]
pbp_fg_model$weather_wind_end_pos <- str_locate(pbp_fg_model$weather, pattern = "Wind: ")[,2]

pbp_fg_model$temperature <- NA
pbp_fg_model$wind_string <- NA

# extract temperature (in degrees fahrenheit) from string of weather
#for(i in 1:nrow(pbp_fg_model)) {
#  pbp_fg_model$temperature[i] <- substr(pbp_fg_model$weather[i], (pbp_fg_model$weather_temp_end_pos[i] + 1), (pbp_fg_model$weather_degree_pos[i] - 1))
#  pbp_fg_model$wind_string[i] <- substr(pbp_fg_model$weather[i], (pbp_fg_model$weather_wind_end_pos[i] + 1), nchar(pbp_fg_model$weather[i]))
#}

# rewrite temperature and wind string loop as purrr map
pbp_fg_model <- pbp_fg_model |>
  mutate(temperature = str_sub(weather, start = weather_temp_end_pos + 1, end = weather_degree_pos - 1))

pbp_fg_model <- pbp_fg_model |>
  mutate(wind_string = str_sub(weather, start = weather_wind_end_pos + 1, end = nchar(weather)))

# convert temperature column to numeric
pbp_fg_model$temperature <- as.numeric(pbp_fg_model$temperature)

# create new columns for wind speed
pbp_fg_model$wind_gusts_indicator <- NA
pbp_fg_model$wind_gusts_indicator <- grepl("gusts", pbp_fg_model$wind_string)
pbp_fg_model$wind_mph <- NA
pbp_fg_model$wind_gusts_mph <- NA

# need to remove "mph" from wind string
# for(i in 1:nrow(pbp_fg_model)) {
#   wind_string_temp <- str_replace_all(pbp_fg_model$wind_string[i], pattern = " mph", replacement = "")
#   wind_string_temp_split <- strsplit(wind_string_temp, split = ", ")[[1]]
#   
#   # split wind into direction and mph
#   wind_mph_temp <- str_split(string = wind_string_temp_split[1], pattern = " ")[[1]][2]
#   
#   pbp_fg_model$wind_mph[i] <- wind_mph_temp
#   
#   if(pbp_fg_model$wind_gusts_indicator[i] == TRUE) {
#     pbp_fg_model$wind_gusts_mph[i] <- str_replace_all(wind_string_temp_split[2], pattern = "gusts to ", replacement = "")
#   }
# }

# remove " mph" from the wind string column
pbp_fg_model <- pbp_fg_model |>
  mutate(wind_string_clean = str_replace_all(wind_string, pattern = " mph", replacement = ""))

# split the wind string cleaned column by ", " because there are sometimes multiple parts of wind description
pbp_fg_model <- pbp_fg_model |>
  mutate(wind_parts = str_split(wind_string_clean, ", "))

# extract the wind speed in MPH from the cleaned wind string
pbp_fg_model <- pbp_fg_model |>
  mutate(wind_mph = map_chr(wind_parts, ~ str_split(.x[1], " ")[[1]][2]))

# Conditionally extract gusts if wind_gusts_indicator is TRUE
pbp_fg_model <- pbp_fg_model |> 
  mutate(wind_gusts_mph = if_else(wind_gusts_indicator,
                                  map_chr(wind_parts, ~ str_replace_all(.x[2], "gusts to ", "")),
                                  NA_character_))

# convert temperature column to numeric
pbp_fg_model$wind_mph <- as.numeric(pbp_fg_model$wind_mph)
pbp_fg_model$wind_gusts_mph <- as.numeric(pbp_fg_model$wind_gusts_mph)

# if the wind mph is NA, set to 0
pbp_fg_model <- pbp_fg_model |> mutate(wind_mph = ifelse(is.na(wind_mph), 0, wind_mph))
pbp_fg_model <- pbp_fg_model |> mutate(wind_gusts_mph = ifelse(is.na(wind_gusts_mph), 0, wind_gusts_mph))

# inspect wind gusts variable
wind_mph_summary <- pbp_fg_model |>
  mutate(fg_distance_cut = cut(field_goal_distance, breaks = c(0, 25, 30, 35, 40, 45, 50, 55, 99), include.lowest = TRUE, right = FALSE)) |>
  filter(outdoor_indicator == 1) |>
  group_by(fg_distance_cut, wind_mph) |>
  summarize(plays = n(),
            fg_percent = mean(field_goal_result_binary))

# creating variables for cold weather, wind levels, and the field surface ----------------------------------------------

# converting surface/season to factor, removing extra blank from surface, and creating a grass indicator
pbp_fg_model <- pbp_fg_model |>
  mutate(surface = as.factor(trimws(surface))) |>
  mutate(grass_indicator = if_else(surface == "grass", 1, 0))

# creating indicators for different temp/wind levels
cold_cutoff <- 32

# wind_indicator is a binary indicator whether the wind is X mph or higher, wind_level_grouped puts it into 3 groups
# wind_level_low  -> wind < wind_level_low_cutoff
# wind_level_mid  -> wind_level_low_cutoff <= wind < wind_level_high_cutoff
# wind_level_high -> wind >= wind_level_high_cutoff
# 40 degrees, 15 mph, and 20 mph are the cutoffs I think make the most sense from my limited research
# in all likelihood the binary wind indicator will be sufficient, but it may be interesting to compare
## if wind speed or temperature are missing, they are assumed to be an indoor stadium and put into the least extreme group
quantile(pbp_fg_model$wind_mph, probs = seq(0, 1, 0.1), na.rm = TRUE)

wind_binary_cutoff <- 15
wind_level_low_cutoff <- 15
wind_level_high_cutoff <- 20

# character labels for each level of wind
wind_level_low <- paste("<", wind_level_low_cutoff, "mph", sep = " ")
wind_level_mid <- paste(wind_level_low_cutoff, "-", wind_level_high_cutoff, "mph", sep = " ")
wind_level_high <- paste(wind_level_high_cutoff, "+ mph", sep = "")

pbp_fg_model <- pbp_fg_model |>
  mutate(cold_weather = if_else(temperature < cold_cutoff, 1, 0, missing = 0),
         wind_level_grouped = if_else(wind_mph >= wind_level_high_cutoff, wind_level_high,
                                      if_else(wind_mph >= wind_level_low_cutoff, wind_level_mid, wind_level_low),
                                      missing = wind_level_low),
         wind_indicator = if_else(wind_mph >= wind_binary_cutoff, 1, 0, missing = 0)) |>
  mutate(cold_weather = if_else(outdoor_indicator == 1, cold_weather, 0),
         wind_indicator = if_else(outdoor_indicator == 1, wind_indicator, 0),
         wind_level_grouped = if_else(outdoor_indicator == 1, wind_level_grouped, wind_level_low))

# creating variables for long snapper changes --------------------------------------------------------------------------

# extracting holder and long snapper from play description
#pbp_fg_model$snapper <- NA
#pbp_fg_model$holder <- NA
#pbp_fg_model$snapper_jersey_number <- NA
#pbp_fg_model$holder_jersey_number <- NA

pbp_fg_model <- pbp_fg_model |>
  mutate(snapper_string_pos_start = str_locate(desc, pattern = "Center-")[, "start"]) |>
  mutate(snapper_string_pos_end = str_locate(desc, pattern = "Center-")[, "end"]) |>
  mutate(holder_string_pos_start = str_locate(desc, pattern = "Holder-")[, "start"]) |>
  mutate(holder_string_pos_end = str_locate(desc, pattern = "Holder-")[, "end"])

# strings to find the snapper and holder
# want to get the name and number of the snapper and holder
# ex: "(5:21) 8-B.McManus 57 yard field goal is GOOD, Center-46-A.Brewer, Holder-4-B.Colquitt."

# substring of play description to select holder name and number
pbp_fg_model <- pbp_fg_model |>
  mutate(snapper_and_number_split = str_sub(desc, start = snapper_string_pos_end, end = holder_string_pos_start - 3))

# create separate columns for snapper jersey number and jersey name
pbp_fg_model <- pbp_fg_model |>
  separate(snapper_and_number_split, into = c("snapper_blank", "snapper_jersey_number", "snapper_name"), sep = "-", remove = FALSE) |>
  select(-c("snapper_blank"))

# get holder name and number from play description
pbp_fg_model <- pbp_fg_model |>
  mutate(holder_and_number_split = str_sub(desc, holder_string_pos_end, nchar(desc) - 1)) |>
  mutate(holder_and_number_split_cleaned = str_split(holder_and_number_split, fixed(". "), simplify = TRUE)[, 1])

# separate holder name and number in string
pbp_fg_model <- pbp_fg_model |>
  separate(holder_and_number_split_cleaned, into = c("holder_blank", "holder_jersey_number", "holder_name"), sep = "-", remove = FALSE) |>
  select(-c("holder_blank"))

pbp_fg_model |> select(desc, snapper_jersey_number, snapper_name, holder_jersey_number, holder_name)

# extract holder and snapper from play description and store in pbp data as new fields
# for(i in 1:nrow(pbp_fg_model)) {
#   # find location within play description of center (long snapper) and holder prefixes
#   snapper_string_pos <- str_locate(pbp_fg_model$desc[i], pattern = "Center-")
#   holder_string_pos <- str_locate(pbp_fg_model$desc[i], pattern = ", Holder-")
#   
#   # string containing snapper and jersey number
#   snapper_and_number_temp <- substr(pbp_fg_model$desc[i], start = snapper_string_pos[2] + 1, stop = holder_string_pos[1] - 1)
#   snapper_name_temp <- substr(x = snapper_and_number_temp, start = str_locate(snapper_and_number_temp, "-")[1] + 1, 
#                               stop = nchar(snapper_and_number_temp))
#   
#   # string containing holder and jersey number
#   holder_and_number_temp <- substr(pbp_fg_model$desc[i], start = holder_string_pos[2] + 1, stop = nchar(pbp_fg_model$desc[i]))
#   
#   # position of the period after the holder name
#   ending_period_pos <- str_locate_all(holder_and_number_temp, pattern = c("\\."))[[1]][2,1]
#   dash_pos <- str_locate(holder_and_number_temp, pattern = "-")[1]
#   
#   holder_name_temp <- substr(holder_and_number_temp, start = (dash_pos + 1), stop = (ending_period_pos - 1))
#   
#   pbp_fg_model$snapper[i] <- snapper_name_temp
#   pbp_fg_model$holder[i] <- holder_name_temp
#   
#   # if there is a penalty or information after the holder name contained after comma in play description
#   if(grepl(",", pbp_fg_model$holder[i]) == TRUE) {
#     comma_position_within_holder <- str_locate(pbp_fg_model$holder[i], pattern = ",")
#     
#     pbp_fg_model$holder[i] <- substr(pbp_fg_model$holder[i], 1, (str_locate(pbp_fg_model$holder[i], ",")[1] - 1))
#   }
#   
#   # snapper_holder_temp <- strsplit(pbp_fg_model$desc[i], split = "Center-")[[1]][2]
#   # 
#   # # remove string ', Holder' from play description substring
#   # snapper_holder_temp_replaced <- str_replace(snapper_holder_temp, ", Holder", "")
#   # 
#   # snapper_holder_string_split <- strsplit(snapper_holder_temp_replaced, split = "-")[[1]]
#   # 
#   # pbp_fg_model$snapper[i] <- snapper_holder_string_split[2]
#   # pbp_fg_model$holder[i] <- snapper_holder_string_split[4]
# }

# looking for changes in long snapper from previous season
#pbp_fg_model$snapper_change_from_previous_season <- NA

# need to join to the previous season, same team

# loop through each row to check whether the team has a different snapper than those in previous season
# for(i in 1:nrow(pbp_fg_model)) {
#   
#   # team field goal attempts and associated data from previous season
#   team_previous_season_fg_attempts <- pbp_fg_model |>
#     filter(season == pbp_fg_model$season[i] - 1) |>
#     filter(posteam == pbp_fg_model$posteam[i])
#   
#   pbp_fg_model$snapper_change_from_previous_season[i] <- ifelse(pbp_fg_model$snapper[i] %in% team_previous_season_fg_attempts$snapper, 0, 1)
# }

# find the long snapper in the first game of the season for each team
## making a simplifying assumption this is their first choice long snapper for the season
team_first_long_snapper_by_season <- pbp_fg_model |>
  group_by(season, posteam) |>
  arrange(week, game_seconds_remaining) |>
  filter(row_number() == 1) |>
  select(season, posteam, snapper_name, snapper_jersey_number)

# variable to track whether snapper is different from team first choice long snapper in given season
pbp_fg_model$snapper_change_within_current_season <- NA

# go through each row in the field goal data set to see whether the long snapper differs from the team first choice long snapper that season
## not sure why there is one row with a missing long snapper - he is missing from the play description
for(i in 1:nrow(pbp_fg_model)) {
  
  # find the matching team and season for given row in fg data
  team_current_season_long_snapper_data <- team_first_long_snapper_by_season |>
    filter(season == pbp_fg_model$season[i]) |>
    filter(posteam == pbp_fg_model$posteam[i])
  
  # first choice long snapper for team and season in given row of fg data
  team_first_choice_long_snapper <- team_current_season_long_snapper_data$snapper_name[1]
  
  pbp_fg_model$snapper_change_within_current_season[i] <- ifelse(pbp_fg_model$snapper_name[i] != team_first_choice_long_snapper, 1, 0)
}

# load model and predict field goal probabilities for current seasons --------------------------------------------------

# load model
glm1 <- readRDS(file = "nfl_field_goal_prob_model.rds")

# predicted values
pbp_fg_model$predicted_fg_make_prob <- predict.glm(glm1, newdata = pbp_fg_model, type = "response")

# summarize predictions
prediction_summary_by_season <- pbp_fg_model |>
  group_by(kicker_player_name, posteam, season) |>
  summarize(fg_attempts = n(),
            fg_made_pct = mean(field_goal_result_binary),
            expected_fg_made_pct = mean(predicted_fg_make_prob)) |>
  mutate(fg_made_pct_over_expected = fg_made_pct - expected_fg_made_pct)

# minimum attempts
min_attempts <- 10

# table of worst performing kickers
prediction_summary_by_season |>
  filter(season == 2025) |>
  filter(fg_attempts >= min_attempts) |>
  arrange(fg_made_pct_over_expected) |>
  head(10) |>
  select(-c("season")) |>
  #mutate(fg_distance = (yardline_100 + 17)) |>
  #mutate(fg_distance_cut = cut(fg_distance, breaks = c(0, 30, 40, 50, 99), include.lowest = TRUE, right = FALSE)) |>
  as_tibble() |>
  gt(rowname_col = "kicker_player_name") |>
  fmt_number(columns = contains("attempts"), decimals = 0) |>
  fmt_percent(columns = contains("pct"), decimals = 1) |>
  cols_label(fg_attempts = "FG Attempts",
             fg_made_pct = "FG Made %",
             expected_fg_made_pct = "Expected FG Made %",
             fg_made_pct_over_expected = "Actual - Expected Difference") |>
  tab_header(
    title = md("Worst Performing Kickers on Field Goals"),
    subtitle = md(paste0("Season: 2025. Excludes blocked kicks. Minimum FG attempts: ", min_attempts))
  ) |>
  # add outer border to table (gray)
  opt_table_outline(style = "solid", width = px(3)) |>
  tab_source_note(source_note = "Data from nflfastR and nflreadR.") |>
  tab_source_note(source_note = "Table by TripleRStats. I love kickers.")

# table of best performing kickers
prediction_summary_by_season |>
  filter(season == 2025) |>
  filter(fg_attempts >= min_attempts) |>
  arrange(desc(fg_made_pct_over_expected)) |>
  head(10) |>
  select(-c("season")) |>
  #mutate(fg_distance = (yardline_100 + 17)) |>
  #mutate(fg_distance_cut = cut(fg_distance, breaks = c(0, 30, 40, 50, 99), include.lowest = TRUE, right = FALSE)) |>
  as_tibble() |>
  gt(rowname_col = "kicker_player_name") |>
  fmt_number(columns = contains("attempts"), decimals = 0) |>
  fmt_percent(columns = contains("pct"), decimals = 1) |>
  cols_label(fg_attempts = "FG Attempts",
             fg_made_pct = "FG Made %",
             expected_fg_made_pct = "Expected FG Made %",
             fg_made_pct_over_expected = "Actual - Expected Difference") |>
  tab_header(
    title = md("Best Performing Kickers on Field Goals"),
    subtitle = md(paste0("Season: 2025. Excludes blocked kicks. Minimum FG attempts: ", min_attempts))
  ) |>
  # add outer border to table (gray)
  opt_table_outline(style = "solid", width = px(3)) |>
  tab_source_note(source_note = "Data from nflfastR and nflreadR.") |>
  tab_source_note(source_note = "Table by TripleRStats. I love kickers.")