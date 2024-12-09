# Data Tidying ----
# Stat 301-1

# load data & packages ----
library(tidyverse)
spotify_data <- read_csv("data/spotify_data.csv")

# data overview ----
skimr::skim_without_charts(spotify_data)
spotify_data %>%
  summarize(across(everything(), ~ n_distinct(.)))

# make some variables categorical
spotify_data <- spotify_data %>%
  mutate(
    key = factor(key, levels = c(-1:11), labels = c("N/A", "C", "C♯/D♭", "D", "D♯/E♭", "E", "F", "F♯/G♭", "G", "G♯/A♭", "A", "A♯/B♭", "B")),
    mode = factor(mode, levels = c(0, 1), labels = c("Minor", "Major")),
    time_signature = factor(time_signature),
    track_genre = factor(track_genre)
         )

spotify_data %>%
  filter(time_signature == 1)
