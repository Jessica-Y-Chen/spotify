# Spotify's Metrics ----
# Stat 301-1

# load data & packages ----
library(tidyverse)
spotify_data <- read_csv("data/spotify_data.csv")

# data overview ----
skimr::skim_without_charts(spotify_data)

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

# danceability & popularity
dance_popul <- ggplot(spotify_data, aes(x = danceability, y = popularity)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Danceability", y = "Popularity", title = "Correlation between danceability and popularity") 

ggsave(
  filename = "plots/dance_popul.png", 
  plot = dance_popul,
  width = 5,
  height = 5
)

# valence & popularity
val_popul <- ggplot(spotify_data, aes(x = valence, y = popularity)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Valence", y = "Popularity", title = "Correlation between valence and popularity") 

ggsave(
  filename = "plots/val_popul.png", 
  plot = val_popul,
  width = 5,
  height = 5
)

# energy & popularity
energy_popul <- ggplot(spotify_data, aes(x = energy, y = popularity)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Energy", y = "Popularity", title = "Correlation between energy and popularity") 

ggsave(
  filename = "plots/energy_popul.png", 
  plot = energy_popul,
  width = 5,
  height = 5
)

# acousticness & popularity
acoustic_popul <- ggplot(spotify_data, aes(x = acousticness, y = popularity)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Acousticness", y = "Popularity", title = "Correlation between acousticness and popularity") 

ggsave(
  filename = "plots/acoustic_popul.png", 
  plot = acoustic_popul,
  width = 5,
  height = 5
)

# instrumentalness & popularity
instrum_popul <- ggplot(spotify_data, aes(x = instrumentalness, y = popularity)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Instrumentalness", y = "Popularity", title = "Correlation between instrumentalness and\npopularity") 

ggsave(
  filename = "plots/instrum_popul.png", 
  plot = instrum_popul,
  width = 5,
  height = 5
)

# liveness & popularity
live_popul <- ggplot(spotify_data, aes(x = liveness, y = popularity)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Liveness", y = "Popularity", title = "Correlation between liveness and popularity") 

ggsave(
  filename = "plots/live_popul.png", 
  plot = live_popul,
  width = 5,
  height = 5
)

# speechiness & popularity
speech_popul <- ggplot(spotify_data, aes(x = speechiness, y = popularity)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Speechiness", y = "Popularity", title = "Correlation between speechiness and popularity") 

ggsave(
  filename = "plots/speech_popul.png", 
  plot = speech_popul,
  width = 5,
  height = 5
)

# spotify metric correlation heatmap
spotify_metrics <- spotify_data %>% 
  select(danceability, valence, energy, acousticness, instrumentalness, liveness, speechiness)

correlation <- cor(spotify_metrics, use = "complete.obs") 
correlation <- as.data.frame(as.table(correlation))

spotify_heatmap <- ggplot(correlation, aes(x = Var1, y = Var2, fill = Freq)) + 
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), space = "Lab", 
                       name = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "Spotify Audio Feature Correlation Heatmap", x = "", y = "")

ggsave(
  filename = "plots/spotify_heatmap.png", 
  plot = spotify_heatmap,
  width = 6,
  height = 5
)

# danceability exploration
ggplot(spotify_data, aes(x = time_signature, y = danceability)) + 
  geom_boxplot() 





numeric_data <- spotify_data %>% select(where(is.numeric), -`...1`, -time_signature, -mode, -key)
correlation2 <- cor(numeric_data, use = "complete.obs") 
correlation2 <- as.data.frame(as.table(correlation2))

ggplot(correlation2, aes(x = Var1, y = Var2, fill = Freq)) + 
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), space = "Lab", 
                       name = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "Numeric Metric Correlation Heatmap", x = "", y = "")


temp_temp <- spotify_data %>%
  filter(popularity >= 75)

unique(temp_temp$track_genre)
