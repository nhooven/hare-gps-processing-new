# PROJECT: GPS data processing
# SCRIPT: 10 - Summaries for Ch 3 results
# AUTHOR: Nate Hooven
# EMAIL: nathan.d.hooven@gmail.com
# BEGAN: 06 Aug 2026
# COMPLETED: 
# MODIFIED: 06 Aug 2026
# R VERSION: 4.4.3

#_______________________________________________________________________________
# 1. Load required packages ----
#_______________________________________________________________________________

library(tidyverse)
library(mefa4)

#_______________________________________________________________________________
# 2. Read in data ----
#_______________________________________________________________________________

# included deployments
deploy.inc <- read.csv(paste0(getwd(), "/data_raw/deploy_inc.csv"))

# use/background points
use.background <- readRDS("data_cleaned/use_background.rds")

#_______________________________________________________________________________
# 3. Total individuals and deployments before cleaning ----
#_______________________________________________________________________________

length(unique(deploy.inc$MRID))

# add unused deployments for completeness
all.deploy <- c(deploy.inc$MRID, c(508, 1730, 1739, 428, 926, 1879))

length(unique(all.deploy))

deploy.sex <- deploy.inc |>
  
  add_row(MRID = "508", sex = "M") |>
  add_row(MRID = "1730", sex = "M") |>
  add_row(MRID = "1739", sex = "F") |>
  add_row(MRID = "428", sex = "M") |>
  add_row(MRID = "926", sex = "M") |>
  add_row(MRID = "1879", sex = "F") |>
  
  group_by(MRID) |>
  
  slice(1)

sum(deploy.sex$sex == "M")
sum(deploy.sex$sex == "F")

#_______________________________________________________________________________
# 4. Tracks and total relocs per track ----
#_______________________________________________________________________________

use.background.n <- use.background |>
  
  filter(case == 1) |>
  
  group_by(track_season_post) |>
  
  summarize(total.n = n())

# removed tracks
tracks.remove <- use.background.n$track_season_post[use.background.n$total.n < 10]

use.background.1 <- use.background |>
  
  filter(track_season_post %notin% tracks.remove)

length(unique(use.background.1$track_season_post))
