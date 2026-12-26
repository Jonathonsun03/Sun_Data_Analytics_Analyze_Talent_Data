#!/usr/bin/env Rscript
source(here::here("r_scripts", "lib", "dashboard", "load.R"))
source(here::here("r_scripts", "lib", "talent_lifecycle", "policy.R"))
source(here::here("r_scripts", "lib", "dashboard", "data", "creator_publish.R"))

dashboard_creator_refresh()
