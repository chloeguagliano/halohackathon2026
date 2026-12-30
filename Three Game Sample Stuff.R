## Defining Puck Possession ****(3 Game Sample Data)****
## December 19th 2026
## By Chloe Guagliano

## Necessary Packages:
library(arrow)
library(tidyverse)
library(ggplot2)
library(dplyr)
library(stats)

## User-Defined Functions:
euclideanDistance <- function(point1, point2) {
  as.numeric(dist(rbind(point1, point2)))
}


## Reading In Files:
puckFrames = as.data.frame(open_dataset("halo-2027-parquet-sample/frames", format = "parquet"))
playerTracking = as.data.frame(open_dataset("halo-2027-parquet-sample/tracks", format = "parquet"))

games = read_parquet('halo-2027-parquet-sample/games.parquet')
games = games |>
  filter(release == 'sample')

teams = read_parquet('halo-2027-parquet-sample/teams.parquet')
players = read_parquet('halo-2027-parquet-sample/players.parquet')
periods = read_parquet('halo-2027-parquet-sample/periods.parquet')
gameRosters = read_parquet('halo-2027-parquet-sample/game_rosters.parquet')
rinkLines = read_parquet('halo-2027-parquet-sample/rink_lines.parquet')
rinkSpots = read_parquet('halo-2027-parquet-sample/rink_spots.parquet')
activePlaySpans = read_parquet('halo-2027-parquet-sample/active_play_spans.parquet')

## Joining Player and Team Names Into Player Tracking Dataset
playerTracking = playerTracking |>
  left_join(players |>
              select(player_id, name) |>
              rename(playerName = name),
            by = 'player_id') |>
  left_join(teams |>
              rename(teamName = name),
            by = 'team_id')


## Creating Distance, Time and Speed variables for puckFrames (speed in m/sec)
puckFrames = puckFrames |>
  group_by(game_id, period) |>
  arrange(game_id, period, match_time_ms) |>
  mutate(prev_x = lag(puck_x),
         prev_y = lag(puck_y),
         prev_z = lag(puck_z),
         prev_ms = lag(match_time_ms)) |>
  ungroup() |>
  rowwise() |>
  mutate(puckDistance = euclideanDistance(c(puck_x, puck_y, puck_z), c(prev_x, prev_y, prev_z))) |>
  mutate(puckTime_diff = match_time_ms - prev_ms) |>
  mutate(puckSpeed = if_else(puckTime_diff > 0,
                         puckDistance / (puckTime_diff / 1000),
                         NA_real_)
  ) |>
  ungroup()

## Joining puckFrames and playerTracking Datasets
tracking = playerTracking |>
  left_join(puckFrames,
            by = join_by(game_id, period, frame_idx, ts))


## Adding Baseline Possession Possibility Check Variable
tracking = tracking |>
  rowwise() |>
  mutate(puckPlayerDist = euclideanDistance(c(x, y), c(puck_x, puck_y))) |>
  mutate(basePossOption = if_else(puckPlayerDist <= 1.8288,
                                  TRUE,
                                  FALSE)) |>
  ungroup()


## How much does the Baseline Possession Possibility Check narrow down possession?
## (pre-referee removal so these numbers are slightly off; its more conclusive than this)
tracking |>
  group_by(game_id, period, frame_idx) |>
  summarise(
    total_options = n(),
    possible_options = sum(basePossOption, na.rm = TRUE),
    .groups = "drop"
  ) |>
  count(possible_options) |>
  mutate(prop = n / sum(n))


## Creating a Possession by Frame Dataframe and Joining It To The Tracking Dataset
possessionByFrame = tracking |>
  filter(role != 'referee') |>
  group_by(game_id, period, frame_idx) |>
  summarise(possible_options = sum(basePossOption, na.rm = TRUE),
            .groups = "drop") |>
  mutate(playerLevelPossessionState = if_else(possible_options %in% c(0,1),
                                   'Conclusive',
                                   'Inconclusive')) |>
  select(-possible_options)


tracking = tracking |>
  left_join(possessionByFrame,
            by = join_by(game_id, period, frame_idx))


## Updated Prop Table Showing Proportion of Conclusive vs Inconclusive Possession Frames
tracking |>
  select(game_id, period, frame_idx, playerLevelPossessionState) |>
  distinct() |>
  count(playerLevelPossessionState) |>
  mutate(prop = n / sum(n))


## Adding a teamInPossession Variable to the Tracking Dataset
tracking = tracking |>
  mutate(possPlayerTeam = if_else(basePossOption == TRUE & role != 'referee',
                                  teamName,
                                  NA))

## Determining what Proportion of Inconclusive Frames We Are Unsure Of The Team In Possession For
## (if there are just players from the same team near the puck, we can assume the team in possession
##  just not the particular player)
tracking |>
  select(game_id, period, frame_idx, playerLevelPossessionState, possPlayerTeam) |>
  distinct() |>
  drop_na(possPlayerTeam) |>
  count(game_id, period, frame_idx, playerLevelPossessionState) |>
  filter(playerLevelPossessionState == 'Inconclusive') |>
  count(n) |>
  mutate(prop = nn / sum(nn))
  
## Adding a Number of Unique Teams In Contention Variable to possessionByFrame
possessionByFrame = possessionByFrame |>
  left_join(tracking |>
              select(game_id, period, frame_idx, playerLevelPossessionState, possPlayerTeam) |>
              distinct() |>
              drop_na(possPlayerTeam) |>
              count(game_id, period, frame_idx, playerLevelPossessionState) |>
              rename(uniqueTeamsInContention = n),
            by = join_by(game_id, period, frame_idx, playerLevelPossessionState)) |>
  mutate(uniqueTeamsInContention = if_else(is.na(uniqueTeamsInContention),
                                           0,
                                           uniqueTeamsInContention)) 


## Joining The possessionByFrame Dataframe Back Into Tracking to Add That Column
tracking = tracking |>
  left_join(possessionByFrame,
            by = join_by(game_id, period, frame_idx, playerLevelPossessionState))


## Adding a teamInPossession Column, Removing possPlayerTeam Because uniqueTeamsInContention 
## Makes It A Redundant Variable
tempSubset = tracking |>
  filter(role != 'referee') |>
  select(game_id, period, frame_idx, basePossOption, teamName, playerLevelPossessionState, uniqueTeamsInContention) |>
  filter(basePossOption == TRUE) |>
  distinct() |>
  mutate(teamInPossession = case_when(playerLevelPossessionState == 'Conclusive'
                                      ~ teamName,
                                      playerLevelPossessionState == 'Inconclusive' & uniqueTeamsInContention == 1
                                      ~ teamName,
                                      playerLevelPossessionState == 'Inconclusive' & uniqueTeamsInContention == 2
                                      ~ 'Unknown')
  ) |>
  select(-teamName, -basePossOption) |>
  distinct()


possessionByFrame = possessionByFrame |>
  left_join(tempSubset,
            by = join_by(game_id, period, frame_idx, playerLevelPossessionState, uniqueTeamsInContention)) |>
  mutate(teamInPossession = if_else(is.na(teamInPossession),
                                    'Loose Puck',
                                    teamInPossession))


tracking = tracking |>
  left_join(possessionByFrame,
            by = join_by(game_id, period, frame_idx, playerLevelPossessionState,
                         uniqueTeamsInContention))

tracking = tracking |>
  select(-possPlayerTeam)


## Creating RDS files for the possessionByFrame and tracking datasets (because run times suck)
saveRDS(tracking, file = "threeGameTracking.rds")
saveRDS(possessionByFrame, file = "threeGamePossessionByFrame.rds")


## Reading In Those RDS Files for Quick Start Coding
tracking = readRDS('threeGameTracking.rds')
possessionByFrame = readRDS('threeGamePossessionByFrame.rds')

