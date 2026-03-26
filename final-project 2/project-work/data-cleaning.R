# Final Project Week 4
# Clean Data
# Feature Engineering

library(tidyverse)
library(readr)
library(dplyr)

# read raw data
df_raw <- read_csv("final-project/data/lol_10min_dataset.csv",
                   show_col_types = FALSE)

# checking raw data
summary(df_raw)

# data cleaning ---------------------------------------------------------------

# remove unusable columns - summonerName, killsAt10, deathsAt10, assistsAt10
# reason: they are all NAs
df_clean <- df_raw %>% 
  select(
    -summonerName,
    -killsAt10,
    -deathsAt10,
    -assistsAt10
  )

# remove duplicates
df_clean <- df_clean %>% 
  distinct(match_id, participantId, .keep_all = TRUE)

# remove likely remakes
# a remake occurs when a player suddenly leaves before the 3-minute mark
# other players may vote to end the game early if this happens
# having cs at 0 by 10 minutes is very unusual and the team is bound to lose
df_clean <- df_clean %>% 
  filter(csAt10 > 0)

# remove df_clean$role when NA
# if the API marked roles as NA, it means the game might not have started properly
df_clean <- df_clean %>% 
  filter(!is.na(role), role != "")
# clarify that the entire match had NA roles

# feature engineering ---------------------------------------------------------

# find lane opponent difference in gold, cs, xp, and levels
# shows how much ahead the player is compared to the enemy in the same role
df_features <- df_clean %>% 
  group_by(match_id, role) %>% 
  mutate(
    goldDiff10 = goldAt10 - (sum(goldAt10) - goldAt10),
    csDiff10 = csAt10 - (sum(csAt10) - csAt10),
    xpDiff10 = xpAt10 - (sum(xpAt10) - xpAt10),
    levelDiff10 = levelAt10 - (sum(levelAt10) - levelAt10)
  ) %>% 
  ungroup()

# TO-DO: Probably get rid of goldAt10, csAt10, xpAt10

# find team aggregates in gold, cs, and xp
# shows team total statistics
df_features <- df_features %>% 
  group_by(match_id, teamId) %>% 
  mutate(
    teamGoldAt10 = sum(goldAt10),
    teamCsAt10 = sum(csAt10),
    teamXpAt10 = sum(xpAt10)
  ) %>% 
  ungroup()

# save cleaned csv ------------------------------------------------------------
write_csv(df_features, "final-project/data/lol_10min_clean.csv")
