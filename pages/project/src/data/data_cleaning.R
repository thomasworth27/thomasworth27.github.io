################################################################################
# Script Name: data_cleaning.R
# Author: Thomas Worth
# Purpose: One row per team per season: payroll (nominal, real, relative),
#          win %, playoffs, World Series, payroll-expected win %, and a team
#          abbreviation matching {mlbplotR} for team colors.
################################################################################
library(dplyr)
library(here)

################################################################################
# read raw data
salaries <- readRDS(here("pages", "project", "data", "lahman_salaries.Rds"))
teams    <- readRDS(here("pages", "project", "data", "lahman_teams.Rds"))
cpi_raw  <- readRDS(here("pages", "project", "data", "cpi_raw.Rds"))

################################################################################
# team payroll per season
payroll <-
  salaries |>
  filter(salary > 0) |>                       # drop two known $0 data errors
  group_by(yearID, teamID) |>
  summarise(
    payroll   = sum(as.numeric(salary)),
    n_players = n(),
    .groups = "drop"
  ) |>
  filter(n_players >= 15)                     # drop 3 incomplete 1987 records (4–9 players listed)

################################################################################
# yearly CPI = average of the 12 monthly values
cpi <-
  cpi_raw |>
  mutate(yearID = as.integer(substr(observation_date, 1, 4))) |>
  group_by(yearID) |>
  summarise(cpi = mean(CPIAUCNS))

base_year <- max(payroll$yearID)               # dollars in last salary year's prices
base_cpi  <- cpi$cpi[cpi$yearID == base_year]

################################################################################
# combine
team_seasons <-
  teams |>
  filter(yearID %in% payroll$yearID) |>        # only seasons with salary data
  select(yearID, teamID, franchID, name, W, L, DivWin, WCWin, WSWin) |>
  left_join(payroll, by = c("yearID", "teamID")) |>
  left_join(cpi,     by = "yearID") |>
  filter(!is.na(payroll)) |>                   # removes the team-seasons dropped above
  mutate(
    team_abbr = case_when(                     # match {mlbplotR} abbreviations for team colors
      franchID == "ANA" ~ "LAA",
      franchID == "ARI" ~ "AZ",
      franchID == "CHW" ~ "CWS",
      franchID == "FLA" ~ "MIA",
      franchID == "KCR" ~ "KC",
      franchID == "SDP" ~ "SD",
      franchID == "SFG" ~ "SF",
      franchID == "TBD" ~ "TB",
      franchID == "WSN" ~ "WSH",
      franchID == "OAK" ~ "ATH",
      TRUE              ~ franchID
    ),
    win_pct          = W / (W + L),
    made_playoffs    = DivWin %in% "Y" | WCWin %in% "Y",  # %in% handles NA in pre-1995 WCWin
    won_ws           = WSWin %in% "Y",
    payroll_mil      = payroll / 1e6,
    real_payroll_mil = payroll_mil * base_cpi / cpi
  ) |>
  group_by(yearID) |>
  mutate(
    rel_payroll    = payroll / median(payroll),  # 1 = league median that season
    spend_quintile = ntile(rel_payroll, 5)       # 1 = lowest spenders
  ) |>
  ungroup()

################################################################################
# expected win % from relative payroll (for over/underperformer plots)
payroll_model <- lm(win_pct ~ log(rel_payroll), data = team_seasons)

team_seasons <-
  team_seasons |>
  mutate(
    expected_win_pct = predict(payroll_model, newdata = team_seasons),
    residual         = win_pct - expected_win_pct  # + = beat payroll expectations
  )

################################################################################
# save
saveRDS(team_seasons, here("pages", "project", "data", "cleaned", "team_seasons_cleaned.Rds"))
