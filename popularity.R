# Popularity ----
# Stat 301-1

# load data & packages ----
library(tidyverse)
spotify_data <- read_csv("data/spotify_data.csv")

# data overview ----
skimr::skim_without_charts(spotify_data)
spotify_data %>%
  summarize(across(everything(), ~ n_distinct(.)))

# filter by popularity
spotify_pop <- spotify_data %>%
  filter(popularity >= 50)

spotify_pop_long <- spotify_longer %>%
  filter(popularity >= 50)
