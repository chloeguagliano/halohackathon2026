## Miscellaneous Code Blocks / Variable Explorations
## December 19th, 2026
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

## Hypothesis: More higher puck speed points in DZ and OZ
## Result: Kind of? There's a bit of a dip centered around 0
puckFrames = as.data.frame(open_dataset("halo-2027-parquet-sample/frames", format = "parquet"))

puckFrames = puckFrames |>
  group_by(game_id, period) |>
  arrange(game_id, period, match_time_ms) |>
  mutate(prev_x = lag(puck_x),
         prev_y = lag(puck_y),
         prev_z = lag(puck_z),
         prev_ms = lag(match_time_ms)) |>
  ungroup() |>
  rowwise() |>
  mutate(distance = euclideanDistance(c(puck_x, puck_y, puck_z), c(prev_x, prev_y, prev_z))) |>
  mutate(time_diff = match_time_ms - prev_ms) |>
  mutate(speed = if_else(time_diff > 0,
                         distance / time_diff / 1000,
                         NA_real_)
  ) |>
  ungroup()

puckFrames |>
  ggplot(aes(x = y, y = speed)) |>
  geom_point()


## Individual Player Sampler of Possession - Felix Nilsson
## (you can see very clearly when a player is likely to be in possession with their individual log)
tracking |>
  filter(game_id == '3d576502-bd04-494e-9e02-505331ca191f' & period == 1) |>
  select(playerName, basePossOption) |>
  group_by(playerName) |>
  summarise(framesPossiblyPossessing = sum(basePossOption, na.rm = TRUE)) |>
  arrange(desc(framesPossiblyPossessing))

nilsson = tracking |>
  filter(game_id == '3d576502-bd04-494e-9e02-505331ca191f' & period == 1) |>
  filter(playerName == 'Felix Nilsson')


## When Does Cavan Fitzgerald *Actually* Retrieve The Puck? 
## Analysis of which factors make evident when an actual retrieval occurs (not just when the
## player enters range of possibility for puck possession, but an actual retrieval!)
tracking |>
  filter(game_id == '3d576502-bd04-494e-9e02-505331ca191f' & period == 1) |>
  filter(frame_idx >= 167 & frame_idx <= 185) |>
  filter(playerName == 'Cavan Fitzgerald') |>
  select(frame_idx, puck_x, puck_y, puck_z, prev_x, prev_y, prev_z, puckDistance, puckSpeed) |>
  mutate(delta_x = puck_x - prev_x,
         delta_y = puck_y - prev_y) |>
  mutate(direction = atan2(delta_y, delta_x) * 180 / pi) |>
  mutate(direction_change = atan2(sin(direction - lag(direction)),
                                  cos(direction - lag(direction))) * 180 / pi) |>
  ggplot(aes(x = frame_idx, y = direction_change)) +
  geom_hline(yintercept = 0, linetype = 'dashed') +
  geom_line() + 
  geom_point()

tracking |>
  filter(game_id == '3d576502-bd04-494e-9e02-505331ca191f' & period == 1) |>
  filter(frame_idx >= 167 & frame_idx <= 185) |>
  filter(playerName == 'Cavan Fitzgerald') |>
  select(frame_idx, puck_x, puck_y, puck_z, prev_x, prev_y, prev_z, puckDistance, puckSpeed,
         puckPlayerDist) |>
  ggplot(aes(x = frame_idx, y = puckPlayerDist)) +
  geom_line() + 
  geom_point()

tracking |>
  filter(game_id == '3d576502-bd04-494e-9e02-505331ca191f' & period == 1) |>
  filter(frame_idx >= 167 & frame_idx <= 185) |>
  filter(playerName == 'Cavan Fitzgerald') |>
  select(frame_idx, puck_x, puck_y, puck_z, prev_x, prev_y, prev_z, puckDistance, puckSpeed,
         puckPlayerDist) |>
  ggplot(aes(x = frame_idx, y = puckSpeed)) +
  geom_line() + 
  geom_point() + 
  geom_vline(xintercept = 179, linetype = 'dashed')



