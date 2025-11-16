packages <- c("tidyverse", "magrittr", "gt", "xgboost", "ROCR",
              "cowplot",
              #"rstanarm", "rjags", "invgamma", 
              #"bayesplot", "tidybayes", "quantreg", "Ckmeans.1d.dp",
              "nflfastR")

install.packages(setdiff(packages, rownames(installed.packages())))

library(tidyverse)
library(gt)
library(nflfastR)
library(ROCR)
library(xgboost)
library(cowplot)
library(pROC)
library(jtools)
library(ggrepel)
#library(rjags)
#library(invgamma)
#library(rstanarm)
#library(bayesplot)
#library(tidybayes)
#library(quantreg)
library(Ckmeans.1d.dp)

# load data files
load(file = "pbp_fg_model_training.Rdata")
load(file = "pbp_fg_model_holdout.Rdata")

# frequentist logistic regression model fitting ------------------------------------------------------------------------

# fitting model
glm1 <- glm(formula = field_goal_result_binary ~ yardline_100 +
              #I(yardline_100^2) +
              #I(yardline_100^2) * outdoor_indicator +
              #log(abs(score_differential) + 0.1) +
              snapper_change_within_current_season +
              #snapper_change_from_previous_season +
              #temperature +
              #season_type +
              wind_mph +
              #outdoor_indicator * wind_mph +
              outdoor_indicator #+
            , 
            data = pbp_fg_model_training, family = binomial)

summary(glm1)

# save model
saveRDS(glm1, file = "nfl_field_goal_prob_model.rds")

# model evaluation -----------------------------------------------------------------------------------------------------

pbp_fg_model_training_predict <- pbp_fg_model_training
pbp_fg_model_holdout_predict <- pbp_fg_model_holdout

# predicted values
pbp_fg_model_training_predict$predicted_fg_make_prob <- predict.glm(glm1, newdata = pbp_fg_model_training, type = "response")
pbp_fg_model_holdout_predict$predicted_fg_make_prob <- predict.glm(glm1, newdata = pbp_fg_model_holdout, type = "response")

roc_training <- pROC::roc(pbp_fg_model_training_predict$field_goal_result_binary,
                          pbp_fg_model_training_predict$predicted_fg_make_prob,
                          auc = TRUE)

plot(roc_training, legacy.axes = TRUE, print.auc = TRUE)

# holdout AUC
roc_holdout <- pROC::roc(pbp_fg_model_holdout_predict$field_goal_result_binary,
                         pbp_fg_model_holdout_predict$predicted_fg_make_prob,
                         auc = TRUE)

plot(roc_holdout, legacy.axes = TRUE, print.auc = TRUE)

# summarize predictions
prediction_summary_by_season <- pbp_fg_model_training_predict |>
  bind_rows(pbp_fg_model_holdout_predict) |>
  group_by(kicker_player_name, posteam, season) |>
  summarize(fg_attempts = n(),
            fg_made_pct = mean(field_goal_result_binary),
            expected_fg_made_pct = mean(predicted_fg_make_prob)) |>
  mutate(fg_made_pct_over_expected = fg_made_pct - expected_fg_made_pct) |> filter(fg_attempts >= 10)

# summarize predictions by player
prediction_summary <- pbp_fg_model_training_predict |>
  bind_rows(pbp_fg_model_holdout_predict) |>
  group_by(kicker_player_name) |>
  summarize(fg_attempts = n(),
            fg_made_pct = mean(field_goal_result_binary),
            expected_fg_made_pct = mean(predicted_fg_make_prob)) |>
  mutate(fg_made_pct_over_expected = fg_made_pct - expected_fg_made_pct) |> filter(fg_attempts >= 20)

# plot prediction summaries by kicker
prediction_summary |> ggplot(aes(x = fg_attempts, y = fg_made_pct_over_expected)) +
  geom_point() +
  #geom_text(aes(label = kicker_player_name), hjust = 0, vjust = 1.5, check_overlap = TRUE) +
  geom_text_repel(data = prediction_summary, aes(label = kicker_player_name),
                  arrow = arrow(length = unit(0.1, "cm"), type = "closed", ends = "first"),
                  nudge_x = 0.05 * (40 - prediction_summary$fg_attempts / 10) ,
                  nudge_y = 0.2 * (0.2 - abs(prediction_summary$fg_made_pct_over_expected)) * ifelse(prediction_summary$fg_made_pct_over_expected > 0, 1, -1), 
                  segment.size =  0.2, 
                  segment.color = "grey50",
                  direction = "both") +
  geom_hline(yintercept = 0, color = "red") +
  scale_y_continuous(labels = scales::percent, limits = c(-0.28, 0.18)) +
  labs(title = "Field Goal % Compared to Expected",
       subtitle = "Seasons 2015-2024. Minimum of 20 FG attempts.",
       x = "FG Attempts",
       y = "FG % Over Expected",
       caption = "Data from @nflfastR. Expected FG % Model by TripleRStats.") +
  theme_bw()

# xgBoost model fitting ------------------------------------------------------------------------------------------

# vector of response variable in training data set for xgboost
pbp_fg_model_training_label <- pbp_fg_model_training$field_goal_result_binary
pbp_fg_model_holdout_label <- pbp_fg_model_holdout$field_goal_result_binary

cols_to_exclude <- c("field_goal_result", "field_goal_result_binary", 
                     "field_goal_distance", 
                     "kicker_player_name",
                     "play_type",
                     "season", "week", "season_type", 
                     "posteam", "home_team",
                     "weather", "roof", "surface", "stadium_id", 
                     "game_half", "desc", "half_seconds_remaining", 
                     "drive_time_of_possession", "drive_play_count",
                     "temp", "wind",
                     "weather_temp_start_pos", "weather_temp_end_pos", "weather_degree_pos",
                     "weather_humidity_start_pos", "weather_humidity_end_pos",
                     "weather_wind_start_pos", "weather_wind_end_pos",
                     "wind_string", "wind_gusts_indicator", "wind_string_clean", "wind_parts",
                     "cold_weather", "wind_level_grouped",
                     "snapper_string_pos_start", "snapper_string_pos_end",
                     "holder_string_pos_start", "holder_string_pos_end",
                     "snapper_and_number_split", "snapper_jersey_number",
                     "snapper_name",
                     "holder_and_number_split", "holder_and_number_split_cleaned",
                     "holder_jersey_number", "holder_name")

# vector of response variable in training data set for xgboost
pbp_fg_model_training_label <- pbp_fg_model_training$field_goal_result_binary
pbp_fg_model_holdout_label <- pbp_fg_model_holdout$field_goal_result_binary

# remove variables that aren't considered for predictors in xgboost
pbp_fg_model_training_xgb <- pbp_fg_model_training |>
  dplyr::select(-all_of(cols_to_exclude))

pbp_fg_model_training_xgb <- as.matrix(pbp_fg_model_training_xgb)

# remove variables that aren't considered for predictors in xgboost
pbp_fg_model_holdout_xgb <- pbp_fg_model_holdout |>
  dplyr::select(-all_of(cols_to_exclude))

pbp_fg_model_holdout_xgb <- as.matrix(pbp_fg_model_holdout_xgb)

# greatest super bowl ever - Go Hawks!
set.seed(48)

# number of rounds of xgboost fitting
nrounds1 = 10000

# fitting final xgb model
xgb1 <- xgboost::xgboost(data = pbp_fg_model_training_xgb,
                         params = list(booster = "gblinear",
                                       objective = "binary:logistic",
                                       eval_metric = c("logloss"),
                                       eval_metric = "auc",
                                       lambda = 0.001,
                                       alpha = 0.001,
                                       updater = "shotgun",
                                       feature_selector = "cyclic"),
                         label = pbp_fg_model_training_label,
                         nrounds = nrounds1,
                         early_stopping_rounds = (nrounds1 / 100),
                         verbose = 1)

# plotting importance of variables
importance1 <- xgboost::xgb.importance(feature_names = colnames(xgb1),
                                       model = xgb1)

xgboost::xgb.ggplot.importance(importance_matrix = importance1) +
  theme(legend.position = "bottom",
        text = element_text(size = 18),
        plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))

# holdout AUC


# holdout AUC
roc_holdout_xgb <- pROC::roc(pbp_fg_model_holdout$field_goal_result_binary,
                             (predict(xgb1, newdata = pbp_fg_model_holdout_xgb)),
                             auc = TRUE)

plot(roc_holdout_xgb, legacy.axes = TRUE, print.auc = TRUE)