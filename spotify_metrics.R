# Spotify's Metrics ----
# Stat 301-1

# load data & packages ----
library(tidyverse)
spotify_data <- read_csv("data/spotify_data.csv")

# univariate analysis ----

# danceability
danceability_plot <- ggplot(spotify_data, aes(x = danceability)) +
  geom_histogram(bins = 40, color = "black", fill = "indianred") +
  labs(x = "Danceability", y = "Count", title = "Distribution of Danceability") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 20),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 13)
  )

ggsave(
  filename = "plots/danceability_plot.png", 
  plot = danceability_plot,
  width = 5,
  height = 6
)
# valence
valence_plot <- ggplot(spotify_data, aes(x = valence)) +
  geom_histogram(bins = 40, color = "black", fill = "tan1") +
  labs(x = "Valence", y = "Count", title = "Distribution of Valence") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 20),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 13)
  )

ggsave(
  filename = "plots/valence_plot.png", 
  plot = valence_plot,
  width = 5,
  height = 6
)

# energy
energy_plot <- ggplot(spotify_data, aes(x = energy)) +
  geom_histogram(bins = 40, color = "black", fill = "lightyellow") +
  labs(x = "Energy", y = "Count", title = "Distribution of Energy") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 20),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 13)
  )

ggsave(
  filename = "plots/energy_plot.png", 
  plot = energy_plot,
  width = 5,
  height = 6
)

# acousticness
acousticness_plot <- ggplot(spotify_data, aes(x = acousticness)) +
  geom_histogram(bins = 40, color = "black", fill = "lightgreen") +
  labs(x = "Acousticness", y = "Count", title = "Distribution of Acousticness") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 20),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 13)
  )

ggsave(
  filename = "plots/acousticness_plot.png", 
  plot = acousticness_plot,
  width = 5,
  height = 6
)

# instrumentalness
instrumentalness_plot <- ggplot(spotify_data, aes(x = instrumentalness)) +
  geom_histogram(bins = 40, color = "black", fill = "lightblue") +
  labs(x = "Instrumentalness", y = "Count", title = "Distribution of Instrumentalness") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 20),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 13)
  )

ggsave(
  filename = "plots/instrum_plot.png", 
  plot = instrumentalness_plot,
  width = 5,
  height = 6
)

# liveness
liveness_plot <- ggplot(spotify_data, aes(x = liveness)) +
  geom_histogram(bins = 40, color = "black", fill = "lavender") +
  labs(x = "Liveness", y = "Count", title = "Distribution of Liveness") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 20),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 13)
  )

ggsave(
  filename = "plots/liveness_plot.png", 
  plot = liveness_plot,
  width = 5,
  height = 6
)

# speechiness
speechiness_plot <- ggplot(spotify_data, aes(x = speechiness)) +
  geom_histogram(bins = 40, color = "black", fill = "lightpink") +
  labs(x = "Speechiness", y = "Count", title = "Distribution of Speechiness") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 20),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 13)
  )

ggsave(
  filename = "plots/speechiness_plot.png", 
  plot = speechiness_plot,
  width = 5,
  height = 6
)

# bivariate analysis ----
