library(tidyverse)
library(gt)
library(gtExtras)
library(bslib)
library(ggimage)
library(here)
library(htmltools)
library(glue)
library(cli)

invisible(
  lapply(
    list.files(
      "./R/functions/",
      full.names = TRUE
    ),
    source
  )
)

if (!dir.exists("data")) {
  dir.create("data")
}

environment(custom_gt_split) <- asNamespace('gt')
assignInNamespace("gt_split", custom_gt_split, ns = "gt")

current_date <- today(
  tzone = "America/Toronto"
)

# current_date <- as.Date("2026-04-25")
# current_date <- as.Date("2026-01-25")
# current_date <- as.Date("2026-05-20")

# if (current_date < "2026-12-06") {
#   current_date <- as.Date("2026-11-30")
# }

season_schedules_by_id <- get_season_schedules_by_id()

season_id <- get_season_id_of_current_date(
  current_date,
  season_schedules_by_id
)

saveRDS(
  season_id,
  file = glue("data/season_id.RDS")
)


saveRDS(
  current_date,
  file = glue("data/current_date_season_{season_id}.RDS")
)

current_season_info <- season_schedules_by_id[[
  season_id
]]$info

current_schedule <- season_schedules_by_id[[
  season_id
]]$schedule

saveRDS(
  current_schedule,
  file = glue("data/current_schedule_season_{season_id}.RDS")
)

games_played <- current_schedule |>
  filter(
    game_status %in% c("Final", "Final SO", "Final OT")
  )

saveRDS(
  games_played,
  file = glue("data/games_played_season_{season_id}.RDS")
)

next_game_day <- current_schedule |>
  filter(
    current_date < game_date
  ) |>
  first() |>
  select(
    game_date
  ) |>
  pull()

saveRDS(
  next_game_day,
  file = glue("data/next_game_day_season_{season_id}.RDS")
)

team_info <- get_team_info(
  season_id
)

saveRDS(
  team_info,
  file = glue("data/team_info_season_{season_id}.RDS")
)

player_boxes_per_game <- get_player_boxes_per_game(
  games_played
)

saveRDS(
  player_boxes_per_game,
  file = glue("data/player_boxes_per_game_season_{season_id}.RDS")
)

team_stats <- get_team_stats(
  season_id,
  team_info,
  player_boxes_per_game
)

saveRDS(
  team_stats,
  file = glue("data/team_stats_season_{season_id}.RDS")
)

if (current_date < as.Date("2026-11-22")) {
  sheet_id <- 0
} else {
  sheet_id <- 1240024666
}

fantasy_teams <- get_fantasy_teams(
  season_id,
  current_season_info,
  current_schedule,
  current_date,
  team_stats,
  player_boxes_per_game
)

saveRDS(
  fantasy_teams,
  file = glue("data/fantasy_teams_season_{season_id}.RDS")
)


standings <- compute_standings(
  current_date,
  fantasy_teams
)


saveRDS(
  standings,
  file = glue("data/standings_season_{season_id}.RDS")
)

# This file uses only the following functions:

# compute_fantasy_roster_points_overall
# compute_fantasy_roster_points_per_game
# compute_standings
# generate_pwhl_roster_gt_table
# get_fantasy_teams
# get_google_sheet
# get_player_boxes_per_game
# get_season_id_of_current_date
# get_season_schedules_by_id
# get_team_info
# get_team_stats
# pwhl_player_box
# pwhl_schedule
# pwhl_season_id
# pwhl_stats_fix
# pwhl_team_roster
# pwhl_teams
