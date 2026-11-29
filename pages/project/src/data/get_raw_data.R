################################################################################
# Script Name: get_raw_data.R
# Author: Thomas Worth
# Purpose: Save raw Lahman tables and CPI as .Rds (course reproducibility rule).
#          Run once by hand. Sources: {Lahman} R package; CPI-U (FRED CPIAUCNS).
################################################################################
library(here)
library(Lahman)

saveRDS(Salaries, here("pages", "project", "data", "lahman_salaries.Rds"))
saveRDS(Teams,    here("pages", "project", "data", "lahman_teams.Rds"))

cpi_raw <- read.csv("https://fred.stlouisfed.org/graph/fredgraph.csv?id=CPIAUCNS")
saveRDS(cpi_raw,  here("pages", "project", "data", "cpi_raw.Rds"))
