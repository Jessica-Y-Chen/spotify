# Spotify's Metrics ----
# Stat 301-1

# load data & packages ----
library(tidyverse)
spotify_data <- read_csv("data/spotify_streamed_songs.csv")

# univariate analysis ----

# danceability
danceability_plot <- ggplot(spotify_data, aes(x = `danceability_%`)) +
  geom_histogram(bins = 40, color = "black", fill = "indianred") +
  labs(x = "Danceability %", y = "Count", title = "Distribution of Danceability %") +
  theme_minimal()

ggsave(
  filename = "plots/danceability_plot.png", 
  plot = danceability_plot
)
# valence
valence_plot <- ggplot(spotify_data, aes(x = `valence_%`)) +
  geom_histogram(bins = 40, color = "black", fill = "tan1") +
  labs(x = "Valence %", y = "Count", title = "Distribution of Valence %") +
  theme_minimal()

ggsave(
  filename = "plots/valence_plot.png", 
  plot = valence_plot
)

# energy
energy_plot <- ggplot(spotify_data, aes(x = `energy_%`)) +
  geom_histogram(bins = 40, color = "black", fill = "lightyellow") +
  labs(x = "Energy %", y = "Count", title = "Distribution of Energy %") +
  theme_minimal()

ggsave(
  filename = "plots/energy_plot.png", 
  plot = energy_plot
)

# acousticness
acousticness_plot <- ggplot(spotify_data, aes(x = `acousticness_%`)) +
  geom_histogram(bins = 40, color = "black", fill = "lightgreen") +
  labs(x = "Acousticness %", y = "Count", title = "Distribution of Acousticness %") +
  theme_minimal()

ggsave(
  filename = "plots/acousticness_plot.png", 
  plot = acousticness_plot
)

# instrumentalness
instrumentalness_plot <- ggplot(spotify_data, aes(x = `instrumentalness_%`)) +
  geom_histogram(bins = 40, color = "black", fill = "lightblue") +
  labs(x = "Instrumentalness %", y = "Count", title = "Distribution of Instrumentalness %") +
  theme_minimal()

ggsave(
  filename = "plots/instrum_plot.png", 
  plot = instrumentalness_plot
)

# liveness
liveness_plot <- ggplot(spotify_data, aes(x = `liveness_%`)) +
  geom_histogram(bins = 40, color = "black", fill = "lavender") +
  labs(x = "Liveness %", y = "Count", title = "Distribution of Liveness %") +
  theme_minimal()

ggsave(
  filename = "plots/liveness_plot.png", 
  plot = liveness_plot
)

# speechiness
speechiness_plot <- ggplot(spotify_data, aes(x = `speechiness_%`)) +
  geom_histogram(bins = 40, color = "black", fill = "lightpink") +
  labs(x = "Speechiness %", y = "Count", title = "Distribution of Speechiness %") +
  theme_minimal()

ggsave(
  filename = "plots/speechiness_plot.png", 
  plot = speechiness_plot
)
