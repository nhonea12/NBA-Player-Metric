library(tidyverse)
library(hoopR)
library(furrr)

# read in 2025-26 NBA play-by-play data using hoopR (data from ESPN)
nba_pbp <- load_nba_pbp(seasons = 2026)

# read in 2025-26 NBA box score data using hoopR (data from ESPN)
nba_box_scores <- load_nba_player_box(seasons = 2026)

# get the home starters in every game
home_starters <- nba_box_scores |>
  filter(starter == TRUE, home_away == "home") |>
  group_by(game_id) |>
  summarise(
    home_player_1 = athlete_display_name[1],
    home_id_1     = athlete_id[1],
    home_player_2 = athlete_display_name[2],
    home_id_2     = athlete_id[2],
    home_player_3 = athlete_display_name[3],
    home_id_3     = athlete_id[3],
    home_player_4 = athlete_display_name[4],
    home_id_4     = athlete_id[4],
    home_player_5 = athlete_display_name[5],
    home_id_5     = athlete_id[5],
    .groups = "drop"
  )

# get the away starters in every game
away_starters <- nba_box_scores |>
  filter(starter == TRUE, home_away == "away") |>
  group_by(game_id) |>
  summarise(
    texter_1 = athlete_display_name[1],
    away_id_1     = athlete_id[1],
    texter_2 = athlete_display_name[2],
    away_id_2     = athlete_id[2],
    texter_3 = athlete_display_name[3],
    away_id_3     = athlete_id[3],
    texter_4 = athlete_display_name[4],
    away_id_4     = athlete_id[4],
    texter_5 = athlete_display_name[5],
    away_id_5     = athlete_id[5],
    .groups = "drop"
  )

# add home starters to play-by-play data
pbp_with_home_starters <- nba_pbp |>
  left_join(home_starters, by = c("game_id"))

# add away starters to play-by-play data
pbp_with_starters <- pbp_with_home_starters |>
  left_join(away_starters, by = c("game_id"))

# get_lineups <- function(pbp) {
#   
#   # convert to plain data.frame for fast row assignment
#   pbp <- as.data.frame(pbp)
#   
#   home_cols    <- c("home_player_1", "home_player_2", "home_player_3", "home_player_4", "home_player_5")
#   away_cols    <- c("texter_1", "texter_2", "texter_3", "texter_4", "texter_5")
#   home_id_cols <- c("home_id_1", "home_id_2", "home_id_3", "home_id_4", "home_id_5")
#   away_id_cols <- c("away_id_1", "away_id_2", "away_id_3", "away_id_4", "away_id_5")
#   all_lineup_cols <- c(home_cols, home_id_cols, away_cols, away_id_cols)
#   
#   # build player name -> id lookup from the lineup columns already in pbp
#   name_cols <- c(home_cols, away_cols)
#   id_cols   <- c(home_id_cols, away_id_cols)
#   
#   player_lookup <- do.call(rbind, lapply(seq_along(name_cols), function(j) {
#     data.frame(
#       athlete_display_name = pbp[[name_cols[j]]],
#       athlete_id           = pbp[[id_cols[j]]],
#       stringsAsFactors = FALSE
#     )
#   })) |>
#     filter(!is.na(athlete_display_name), !is.na(athlete_id)) |>
#     distinct()
#   
#   # ensure consistent types before the loop
#   pbp$period_number <- as.integer(pbp$period_number)
#   
#   total_games <- length(unique(pbp$game_id))
#   games_processed <- 0
#   
#   for (i in seq_len(nrow(pbp))) {
#     
#     # carry lineups forward within same game
#     if (i > 1 && pbp$game_id[i] == pbp$game_id[i - 1]) {
#       pbp[i, all_lineup_cols] <- pbp[i - 1, all_lineup_cols]
#     }
#     
#     if (pbp$type_text[i] == "Substitution") {
#       
#       id_in  <- pbp$athlete_id_1[i]
#       id_out <- pbp$athlete_id_2[i]
#       
#       player_in  <- str_extract(pbp$text[i], "^[^,]+(?=\\s+enters the game for)")
#       # fall back to lookup table by id if you'd rather not rely on text parsing
#       if (length(player_in) == 0 || is.na(player_in)) {
#         player_in <- player_lookup$athlete_display_name[player_lookup$athlete_id == id_in][1]
#       }
#       
#       # figure out whether the player coming out is on home or away roster
#       home_slot <- which(pbp[i, home_id_cols] == id_out)
#       away_slot <- which(pbp[i, away_id_cols] == id_out)
#       
#       if (length(home_slot) > 0) {
#         pbp[i, home_cols[home_slot]]    <- player_in
#         pbp[i, home_id_cols[home_slot]] <- id_in
#       } else if (length(away_slot) > 0) {
#         pbp[i, away_cols[away_slot]]    <- player_in
#         pbp[i, away_id_cols[away_slot]] <- id_in
#       }
#     }
#     
#     # progress tracking
#     if (i == 1 || pbp$game_id[i] != pbp$game_id[i - 1]) {
#       games_processed <- games_processed + 1
#       if (games_processed %% 10 == 0) {
#         message("Processed ", games_processed, " of ", total_games, " games")
#       }
#     }
#   }
#   
#   return(as_tibble(pbp))
# }
# 
get_lineups_single_game <- function(pbp_game) {
  
  # convert to plain data.frame for fast row assignment
  pbp_game <- as.data.frame(pbp_game)
  
  home_cols    <- c("home_player_1", "home_player_2", "home_player_3", "home_player_4", "home_player_5")
  away_cols    <- c("texter_1", "texter_2", "texter_3", "texter_4", "texter_5")
  home_id_cols <- c("home_id_1", "home_id_2", "home_id_3", "home_id_4", "home_id_5")
  away_id_cols <- c("away_id_1", "away_id_2", "away_id_3", "away_id_4", "away_id_5")
  all_lineup_cols <- c(home_cols, home_id_cols, away_cols, away_id_cols)
  
  # build player name -> id lookup from the lineup columns already in pbp_game
  name_cols <- c(home_cols, away_cols)
  id_cols   <- c(home_id_cols, away_id_cols)
  
  player_lookup <- do.call(rbind, lapply(seq_along(name_cols), function(j) {
    data.frame(
      athlete_display_name = pbp_game[[name_cols[j]]],
      athlete_id           = pbp_game[[id_cols[j]]],
      stringsAsFactors = FALSE
    )
  })) |>
    filter(!is.na(athlete_display_name), !is.na(athlete_id)) |>
    distinct()
  
  # ensure consistent types before the loop
  pbp_game$period_number <- as.integer(pbp_game$period_number)
  
  for (i in seq_len(nrow(pbp_game))) {
    
    # carry lineups forward from the previous row (same game, so no game_id check needed)
    if (i > 1) {
      pbp_game[i, all_lineup_cols] <- pbp_game[i - 1, all_lineup_cols]
    }
    
    if (pbp_game$type_text[i] == "Substitution") {
      
      id_in  <- pbp_game$athlete_id_1[i]
      id_out <- pbp_game$athlete_id_2[i]
      
      player_in <- str_extract(pbp_game$text[i], "^[^,]+(?=\\s+enters the game for)")
      if (length(player_in) == 0 || is.na(player_in)) {
        player_in <- player_lookup$athlete_display_name[player_lookup$athlete_id == id_in][1]
      }
      
      # figure out whether the player coming out is on home or away roster
      home_slot <- which(pbp_game[i, home_id_cols] == id_out)
      away_slot <- which(pbp_game[i, away_id_cols] == id_out)
      
      if (length(home_slot) > 0) {
        pbp_game[i, home_cols[home_slot]]    <- player_in
        pbp_game[i, home_id_cols[home_slot]] <- id_in
      } else if (length(away_slot) > 0) {
        pbp_game[i, away_cols[away_slot]]    <- player_in
        pbp_game[i, away_id_cols[away_slot]] <- id_in
      }
    }
  }
  
  return(as_tibble(pbp_game))
}

# then use the parallel version
plan(multisession, workers = parallel::detectCores() - 1)

nba_pbp_with_lineups <- pbp_with_starters |>
  group_split(game_id) |>
  future_map_dfr(
    get_lineups_single_game,
    .progress = TRUE
  )

plan(sequential)

# add a possession tracker
nba_pbp_with_lineups <- nba_pbp_with_lineups |>
  group_by(game_id) |>
  mutate(
    # flag rows that end a possession
    #made shots
    made_shot = case_when(
      # made shots (but not free throws - handled separately)
      (short_description == "+2 Points" | short_description == "+3 Points")  &
        (!lead(type_text == "Offensive Rebound", n = 2L, default = FALSE) | clock_display_value != lead(clock_display_value, n = 2L)) &
        (!lead(type_text == "Offensive Rebound", n = 3L, default = FALSE) | clock_display_value != lead(clock_display_value, n = 3L)) &
        (!lead(type_text == "Offensive Rebound", n = 4L, default = FALSE) | clock_display_value != lead(clock_display_value, n = 4L)) &
        (!lead(type_text == "Offensive Rebound", n = 5L, default = FALSE) | clock_display_value != lead(clock_display_value, n = 5L)) &
        (!lead(type_text == "Offensive Rebound", n = 6L, default = FALSE) | clock_display_value != lead(clock_display_value, n = 6L)) ~ TRUE,
      TRUE ~ FALSE
    ),
    # turnovers
    turnover = case_when(
      short_description == "Turnover" ~ TRUE,
      TRUE ~ FALSE
    ),
    # defensive rebounds
      dreb = case_when(
      type_text == "Defensive Rebound" ~ TRUE,
      TRUE ~ FALSE
      ),
    # made free throw to end a free throw sequence (not followed by another free throw) and no offensive rebound at the same time
    ft_seq = case_when(
      str_detect(coalesce(text, ""), "makes free throw 2 of 2") |
        str_detect(coalesce(text, ""), "makes free throw 3 of 3") ~ TRUE,
      TRUE ~ FALSE
    ),
    # flag which possessions end for the away team
    away_possession_flag = case_when(
      made_shot == TRUE & team_id == away_team_id ~ TRUE,
      turnover == TRUE & team_id == away_team_id ~ TRUE,
      dreb == TRUE & team_id == home_team_id ~ TRUE,
      ft_seq == TRUE & team_id == away_team_id ~ TRUE,
      TRUE ~ FALSE
    ),
    # flag which possessions end for the home team
    home_possession_flag = case_when(
      made_shot == TRUE & team_id == home_team_id ~ TRUE,
      turnover == TRUE & team_id == home_team_id ~ TRUE,
      dreb == TRUE & team_id == away_team_id ~ TRUE,
      ft_seq == TRUE & team_id == home_team_id ~ TRUE,
      TRUE ~ FALSE
    ),
    away_possessions = cumsum(away_possession_flag),
    home_possessions = cumsum(home_possession_flag)
  ) |>
  ungroup()

saveRDS(nba_pbp_with_lineups, "nba_pbp_with_lineups_2026.rds")
