library(tidyverse)
library(glmnet)
library(Matrix)
library(hoopR)

nba_pbp_with_lineups <- readRDS("nba_pbp_with_lineups_2026.rds")

# create lineup stints for each game in the play-by-play
pbp_for_rapm <- nba_pbp_with_lineups |>
  filter(season_type %in% 2:3) |> 
  group_by(game_id) |>
  mutate(
    lineup_change = if_else(
      game_play_number == 1 |
        period_number != lag(period_number) |
        home_id_1 != lag(home_id_1) |
        home_id_2 != lag(home_id_2) |
        home_id_3 != lag(home_id_3) |
        home_id_4 != lag(home_id_4) |
        home_id_5 != lag(home_id_5) |
        away_id_1 != lag(away_id_1) |
        away_id_2 != lag(away_id_2) |
        away_id_3 != lag(away_id_3) |
        away_id_4 != lag(away_id_4) |
        away_id_5 != lag(away_id_5),
      1L, 0L
    ),
    stint_id = cumsum(lineup_change)
  ) |>
  ungroup()

# create data set of each lineup stint in each game, with number of points and possessions for each team
rapm_stints <- pbp_for_rapm |>
  group_by(game_id, stint_id) |>
  summarise(
    home_player_1 = first(home_player_1),
    home_id_1     = as.character(first(home_id_1)),
    home_player_2 = first(home_player_2),
    home_id_2     = as.character(first(home_id_2)),
    home_player_3 = first(home_player_3),
    home_id_3     = as.character(first(home_id_3)),
    home_player_4 = first(home_player_4),
    home_id_4     = as.character(first(home_id_4)),
    home_player_5 = first(home_player_5),
    home_id_5     = as.character(first(home_id_5)),
    away_player_1 = first(away_player_1),
    away_id_1     = as.character(first(away_id_1)),
    away_player_2 = first(away_player_2),
    away_id_2     = as.character(first(away_id_2)),
    away_player_3 = first(away_player_3),
    away_id_3     = as.character(first(away_id_3)),
    away_player_4 = first(away_player_4),
    away_id_4     = as.character(first(away_id_4)),
    away_player_5 = first(away_player_5),
    away_id_5     = as.character(first(away_id_5)),
    home_poss     = max(home_possessions) - min(home_possessions),
    away_poss     = max(away_possessions) - min(away_possessions),
    home_pts      = max(home_score) - min(home_score),
    away_pts      = max(away_score) - min(away_score),
    home_team     = first(home_team_mascot),
    away_team     = first(away_team_mascot),
    season        = 2026,
    .groups = "drop"
  ) |>
  mutate(
    total_poss = home_poss + away_poss,
    # the response for total RAPM: home point differential per 100 possessions (per 100 possessions for each team)
    poss_margin = if_else(total_poss > 0,
                          (home_pts - away_pts) / total_poss * 200,
                          NA_real_)
  ) |>
  filter(total_poss > 0, !is.na(poss_margin))

# two response variables from your stints data frame (for offensive and defensive RAPM)
rapm_stints <- rapm_stints |>
  mutate(
    home_off_per100 = home_pts / total_poss * 200,  # home team scored (200, since want per 100 possessions for each team)
    home_def_per100 = away_pts / total_poss * 200   # home team allowed(200, since want per 100 possessions for each team)
  )

# Get all unique players
all_players <- unique(c(
  rapm_stints$home_id_1, rapm_stints$home_id_2, rapm_stints$home_id_3,
  rapm_stints$home_id_4, rapm_stints$home_id_5,
  rapm_stints$away_id_1, rapm_stints$away_id_2, rapm_stints$away_id_3,
  rapm_stints$away_id_4, rapm_stints$away_id_5
))
all_players <- sort(all_players)
n_players   <- length(all_players)
n_stints    <- nrow(rapm_stints)




home_cols <- c("home_id_1","home_id_2","home_id_3",
               "home_id_4","home_id_5")
away_cols <- c("away_id_1","away_id_2","away_id_3",
               "away_id_4","away_id_5")

# pivot home and away players into long format, assign +1/-1, then cast to sparse matrix
home_long <- rapm_stints |>
  mutate(row_idx = row_number()) |>
  select(row_idx, all_of(home_cols)) |>
  pivot_longer(-row_idx, values_to = "player_id") |>
  select(row_idx, player_id) |>
  mutate(value = 1L)

away_long <- rapm_stints |>
  mutate(row_idx = row_number()) |>
  select(row_idx, all_of(away_cols)) |>
  pivot_longer(-row_idx, values_to = "player_id") |>
  select(row_idx, player_id) |>
  mutate(value = -1L)

player_long <- bind_rows(home_long, away_long)

# map player names to column indices
player_levels <- sort(unique(player_long$player_id))

# home court advantage column
hca_long <- tibble(
  row_idx = seq_len(n_stints),
  col_idx = 1L,
  value   = 1L
)


player_col_idx <- match(player_long$player_id, player_levels) + 1L


X <- sparseMatrix(
  i    = c(hca_long$row_idx,      player_long$row_idx),
  j    = c(hca_long$col_idx,      player_col_idx),
  x    = c(hca_long$value,        player_long$value),
  dims = c(n_stints, length(player_levels) + 1L),
  dimnames = list(NULL, c("HCA", player_levels))
)

# function to fit RAPM values (no opponent-strength adjustment for NBA)
fit_rapm <- function(response_var, stints_df, X_matrix) {
  
  y       <- stints_df[[response_var]]
  weights <- stints_df$total_poss
  
  # HCA — never penalized; all players — penalized equally
  pen_factors <- c(
    0,                              # HCA — never penalized
    rep(1, ncol(X_matrix) - 1)     # all players
  )
  
  set.seed(2824)
  cv_fit <- cv.glmnet(
    x              = X_matrix,
    y              = y,
    weights        = weights,
    alpha          = 0,
    penalty.factor = pen_factors,
    nfolds         = 10,
    standardize    = FALSE
  )
  
  list(
    cv_rmse     = min(cv_fit$cvm),
    best_lambda = cv_fit$lambda.min,
    cv_fit      = cv_fit,
    X_full      = X_matrix,
    y           = y,
    weights     = weights,
    pen_factors = pen_factors
  )
}

# fit offensive and defensive RAPM models
final_off <- fit_rapm("home_off_per100", rapm_stints, X)
final_def <- fit_rapm("home_def_per100", rapm_stints, X)

# extract coefficients
extract_coefs <- function(fit_result) {
  coef(fit_result$cv_fit, s = "lambda.min") |>
    as.matrix() |>
    as.data.frame() |>
    tibble::rownames_to_column("player_id") |>
    rename(estimate = lambda.min) |>
    filter(!player_id %in% c("(Intercept)", "HCA"))
}

off_rapm <- extract_coefs(final_off) |> rename(off_rapm = estimate)
def_rapm <- extract_coefs(final_def) |> rename(def_rapm = estimate)

# combine offensive and defensive RAPM values
rapm_final <- off_rapm |>
  left_join(def_rapm, by = "player_id") |>
  mutate(
    def_rapm   = -def_rapm, # flip defensive RAPM so that higher values indicate better defenders now
    total_rapm = off_rapm + def_rapm
  ) |>
  arrange(desc(total_rapm))

# read in 2025-26 NBA box score data using hoopR (data from ESPN)
nba_box_scores <- load_nba_player_box(seasons = 2026)

# get every NBA player with their team's abbreviation and player ID
nba_players <- nba_box_scores |> 
  distinct(athlete_display_name, athlete_id, team_abbreviation) |> 
  mutate(
    athlete_id = as.character(athlete_id)
  ) |> 
  filter(!team_abbreviation %in% c("WORLD", "STARS", "STRIPES"))

# add player names and team abbreviations to RAPM data
rapm_final <- rapm_final |> 
  left_join(nba_players, by = c("player_id" = "athlete_id")) |> 
  select(athlete_display_name, team_abbreviation, off_rapm, def_rapm, total_rapm)