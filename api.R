# api.R
# Plumber API for the ST558 final project.
# Serves predictions from the final random forest model chosen in index.qmd,
# which predicts whether an NBA field-goal attempt is made.

library(plumber)
library(dplyr)
library(recipes)
library(parsnip)
library(workflows)
library(bundle)

# Read in the data and the saved model ------------------------------------

shots <- readRDS("data/nba_shots.rds")

# The final model was fit to the full data set in index.qmd and saved with
# bundle(). unbundle() restores it so it can make predictions here.
final_model <- readRDS("model/final_model.rds") |>
  unbundle()

# Default values for the pred endpoint -------------------------------------
# Numeric predictors default to their mean. Categorical predictors default to
# their most common class.

most_common <- function(x) {
  names(which.max(table(x)))
}

default_shot_dist       <- mean(shots$shot_dist)        # 13.33 ft
default_sec_left_period <- mean(shots$sec_left_period)  # 349.4 sec
default_score_margin    <- mean(shots$score_margin)     # -0.67 points
default_shot_kind       <- most_common(shots$shot_kind)      # "Jump Shot"
default_shot_value      <- most_common(shots$shot_value)     # "2-pt"
default_period          <- most_common(shots$period)         # "Q1"
default_shooting_side   <- most_common(shots$shooting_side)  # "Home"
default_game_type       <- most_common(shots$game_type)      # "Regular"

# Allowed levels for each categorical predictor, taken from the data
predictor_levels <- list(
  shot_kind     = levels(shots$shot_kind),
  shot_value    = levels(shots$shot_value),
  period        = levels(shots$period),
  shooting_side = levels(shots$shooting_side),
  game_type     = levels(shots$game_type)
)

#* @apiTitle NBA Shot Outcome Prediction API
#* @apiDescription Predicts the probability that an NBA field-goal attempt is made, using a random forest fit to 1.1 million shots from the 2015-16 through 2019-20 seasons.

#* Predict whether a shot is made
#* @param shot_dist:numeric Shot distance in feet (default: mean, 13.33)
#* @param sec_left_period:numeric Seconds left in the period, 0 to 720 (default: mean, 349.4)
#* @param score_margin:numeric Shooting team's lead before the shot, negative if trailing (default: mean, -0.67)
#* @param shot_kind One of: Dunk, Hook Shot, Jump Shot, Layup (default: Jump Shot)
#* @param shot_value One of: 2-pt, 3-pt (default: 2-pt)
#* @param period One of: Q1, Q2, Q3, Q4, OT (default: Q1)
#* @param shooting_side One of: Away, Home (default: Home)
#* @param game_type One of: Playoff, Regular (default: Regular)
#* @get /pred
function(res,
         shot_dist = default_shot_dist,
         sec_left_period = default_sec_left_period,
         score_margin = default_score_margin,
         shot_kind = default_shot_kind,
         shot_value = default_shot_value,
         period = default_period,
         shooting_side = default_shooting_side,
         game_type = default_game_type) {
  
  categorical <- list(
    shot_kind = shot_kind,
    shot_value = shot_value,
    period = period,
    shooting_side = shooting_side,
    game_type = game_type
  )
  
  # Check that each categorical input is a level the model was trained on
  for (var in names(categorical)) {
    if (!categorical[[var]] %in% predictor_levels[[var]]) {
      res$status <- 400
      return(list(
        error = paste0(
          "Invalid value for ", var, ": '", categorical[[var]], "'. ",
          "Must be one of: ", paste(predictor_levels[[var]], collapse = ", ")
        )
      ))
    }
  }
  
  # Check that each numeric input can be read as a number
  numeric_inputs <- list(
    shot_dist = shot_dist,
    sec_left_period = sec_left_period,
    score_margin = score_margin
  )
  for (var in names(numeric_inputs)) {
    if (is.na(suppressWarnings(as.numeric(numeric_inputs[[var]])))) {
      res$status <- 400
      return(list(error = paste0("Invalid value for ", var, ": must be a number.")))
    }
  }
  
  # Only jump shots can be 3-pointers in the data
  if (shot_value == "3-pt" && shot_kind != "Jump Shot") {
    res$status <- 400
    return(list(error = "3-pt shots must have shot_kind = 'Jump Shot'."))
  }
  
  # Build one row of new data with the same types as the training data
  new_shot <- tibble(
    shot_dist       = as.numeric(shot_dist),
    sec_left_period = as.numeric(sec_left_period),
    score_margin    = as.numeric(score_margin),
    shot_kind       = factor(shot_kind, levels = predictor_levels$shot_kind),
    shot_value      = factor(shot_value, levels = predictor_levels$shot_value),
    period          = factor(period, levels = predictor_levels$period),
    shooting_side   = factor(shooting_side, levels = predictor_levels$shooting_side),
    game_type       = factor(game_type, levels = predictor_levels$game_type)
  )
  
  probs <- predict(final_model, new_data = new_shot, type = "prob")
  pred_class <- predict(final_model, new_data = new_shot, type = "class")
  
  list(
    inputs = new_shot,
    prob_make = round(probs$.pred_Make, 4),
    prob_miss = round(probs$.pred_Miss, 4),
    predicted_outcome = as.character(pred_class$.pred_class)
  )
}

# Example calls (with the API running on port 8000, as in the Docker container):
# If using RStudios 'Run API' button, replace 8000 with the port it shows
#
# 1. All defaults (an average jump shot from about 13 feet):
#    http://localhost:8000/pred
#
# 2. A dunk at the rim in the fourth quarter of a playoff game, down 3:
#    http://localhost:8000/pred?shot_dist=1&shot_kind=Dunk&period=Q4&game_type=Playoff&score_margin=-3
#
# 3. A 26-foot three-pointer by the away team with 5 seconds left in Q2:
#    http://localhost:8000/pred?shot_dist=26&shot_value=3-pt&shot_kind=Jump%20Shot&sec_left_period=5&period=Q2&shooting_side=Away


#* Information about this API
#* @get /info
function() {
  list(
    message = "NBA shot outcome prediction API by Ryan Mersereau",
    name = "Ryan Mersereau",
    github_pages_site = "https://ryan-merser.github.io/ST558_Final_Project/"
  )
}