# Spotify's Metrics ----
# Stat 301-1

# load data & packages ----
library(tidyverse)
spotify_data <- read_csv("data/spotify_data.csv")

# data overview ----
skimr::skim_without_charts(spotify_data)

# univariate analysis ----

# popularity
pop_plot <- ggplot(spotify_data, aes(x = popularity)) +
  geom_histogram(color = "black", fill = "indianred") +
  labs(x = "Popularity", y = "Count", title = "Distribution of Popularity") +
  theme_minimal()

ggsave(
  filename = "plots/pop_plot.png", 
  plot = pop_plot,
  width = 5,
  height = 4
)

# duration
dur_plot <- spotify_data %>%
  filter(duration_ms < 750000) %>%
  ggplot(aes(x = duration_ms)) +
  geom_histogram(color = "black", fill = "tan1") +
  labs(x = "Song Length (ms)", y = "Count", title = "Distribution of Song Length") +
  theme_minimal()

ggsave(
  filename = "plots/dur_plot.png", 
  plot = dur_plot,
  width = 5,
  height = 4
)

# explicit
exp_plot <- ggplot(spotify_data, aes(x = explicit)) +
  geom_bar(color = "black", fill = "lightyellow") +
  labs(x = "Explicit", y = "Count", title = "Distribution of Explicitness") +
  theme_minimal()

ggsave(
  filename = "plots/exp_plot.png", 
  plot = exp_plot,
  width = 5,
  height = 4
)

# key
key_plot <- ggplot(spotify_data, aes(x = key)) +
  geom_bar(color = "black", fill = "lightgreen") +
  labs(x = "Key", y = "Count", title = "Distribution of Key") +
  theme_minimal()

ggsave(
  filename = "plots/key_plot.png", 
  plot = key_plot,
  width = 5,
  height = 4
)

# loudness
loud_plot <- spotify_data %>%
  filter(loudness > -40) %>%
  ggplot(aes(x = loudness)) +
  geom_histogram(color = "black", fill = "lightblue") +
  labs(x = "Loudness (dB)", y = "Count", title = "Distribution of Song Loudness") +
  theme_minimal()

ggsave(
  filename = "plots/loud_plot.png", 
  plot = loud_plot,
  width = 5,
  height = 4
)

# mode
mode_plot <- ggplot(spotify_data, aes(x = mode)) +
  geom_bar(color = "black", fill = "lavender") +
  labs(x = "Mode", y = "Count", title = "Distribution of Modality") +
  theme_minimal()

ggsave(
  filename = "plots/mode_plot.png", 
  plot = mode_plot,
  width = 5,
  height = 4
)

# tempo
tempo_plot <- ggplot(spotify_data, aes(x = tempo)) +
  geom_histogram(color = "black", fill = "lightpink") +
  labs(x = "Tempo (BPM)", y = "Count", title = "Distribution of Tempo") +
  theme_minimal()

ggsave(
  filename = "plots/tempo_plot.png", 
  plot = tempo_plot,
  width = 5,
  height = 4
)

# genre
genre_plot <- ggplot(spotify_data, aes(x = broad_genre)) +
  geom_bar(color = "black", fill = "seashell") +
  labs(x = "Genre", y = "Count", title = "Distribution of Genres") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 20, vjust = 1, hjust = 1))

ggsave(
  filename = "plots/genre_plot.png", 
  plot = genre_plot,
  width = 5,
  height = 4
)

# multivariate analysis ----

numeric_data <- spotify_data %>% select(where(is.numeric), -`...1`, -time_signature, -mode, -key)
correlation2 <- cor(numeric_data, use = "complete.obs") 
correlation2 <- as.data.frame(as.table(correlation2))

num_heatmap <- ggplot(correlation2, aes(x = Var1, y = Var2, fill = Freq)) + 
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), space = "Lab", 
                       name = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "Numeric Metric Correlation Heatmap", x = "", y = "")

ggsave(
  filename = "plots/num_heatmap.png", 
  plot = num_heatmap,
  width = 7,
  height = 6
)

