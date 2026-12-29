# Build the 2024-25 player-level data set (326 players, 30 teams)
suppressPackageStartupMessages({ library(dplyr); library(readr); library(here) })

read_raw <- function(name) {
  read_csv(here("data", "raw", paste0(name, ".csv")), show_col_types = FALSE) |>
    filter(season == 2025, lg == "NBA")   # 2025 = the 2024-25 season
}
advanced <- read_raw("advanced")
per_game <- read_raw("per_game")
teams    <- read_raw("teams")

# Players who appear for more than one team cannot belong to a single group
traded_ids <- advanced |>
  group_by(player_id) |>
  filter(n_distinct(team) > 1) |>
  pull(player_id) |>
  unique()

nba <- advanced |>
  filter(!player_id %in% traded_ids, mp >= 500) |>
  select(season, player_id, player, team, pos,
         ts_pct = ts_percent, usage = usg_percent, assist_rate = ast_percent) |>
  left_join(select(per_game, season, player_id, team, minutes_per_game = mp_per_game),
            by = c("season", "player_id", "team"), relationship = "one-to-one") |>
  left_join(select(teams, season, team = abbreviation, team_pace = pace,
                   team_3pa_rate = x3p_ar),
            by = c("season", "team"), relationship = "many-to-one") |>
  mutate(
    ts = ts_pct * 100,   # TS% on a 0-100 scale
    pos_group = factor(case_when(pos %in% c("PG", "SG") ~ "Guard",
                                 pos %in% c("SF", "PF") ~ "Forward",
                                 pos == "C"             ~ "Center"),
                       levels = c("Guard", "Forward", "Center")),
    team = factor(team),
    # Grand-mean centering
    usage_c = usage - mean(usage),
    mpg_c   = minutes_per_game - mean(minutes_per_game),
    pace_c  = team_pace - mean(team_pace),
    tpa_c   = (team_3pa_rate - mean(team_3pa_rate)) * 100   # percentage points
  )

stopifnot(nrow(nba) == 326, n_distinct(nba$team) == 30,
          !anyNA(nba[c("ts", "usage", "minutes_per_game", "pos_group", "team_pace", "team_3pa_rate")]))

dir.create(here("data", "processed"), recursive = TRUE, showWarnings = FALSE)
saveRDS(nba, here("data", "processed", "nba_2025.rds"))
