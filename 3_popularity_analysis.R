# Popularity ----
# Stat 301-1

# load data & packages ----
library(tidyverse)
library(gganimate)
spotify_data <- read_csv("data/spotify_data.csv")

# data overview ----
skimr::skim_without_charts(spotify_data)
spotify_data %>%
  summarize(across(everything(), ~ n_distinct(.)))

# filter by popularity
spotify_pop <- spotify_data %>%
  filter(popularity >= 70)

spotify_pop_long <- spotify_longer %>%
  filter(popularity >= 70)

# top artists
spotify_pop_long %>%
  summarize(
    n = n(),
    .by = artists
  ) %>%
  arrange(desc(n)) %>%
  head(10)

# top albums
spotify_pop %>%
  summarize(
    n = n(),
    .by = album_name
  ) %>%
  arrange(desc(n)) %>%
  head(10)

# Univariate Analysis ----

# genre diff
top_genre <- ggplot(spotify_pop, aes(x = "", fill = factor(broad_genre))) + 
  geom_bar(width = 1) +
  theme_minimal() +
  scale_fill_brewer(palette = "Spectral") +
  theme(axis.line = element_blank(), 
        panel.grid = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5)) + 
  labs(fill="Genre", 
       x=NULL, 
       y=NULL, 
       title="Top Songs Genre Pie Chart") +
  coord_polar(theta = "y", start = 0)

ggsave(
  filename = "plots/top_genre.png", 
  plot = top_genre,
  width = 6,
  height = 6
)

all_genre <- ggplot(spotify_data, aes(x = "", fill = factor(broad_genre))) + 
  geom_bar(width = 1) +
  theme_minimal() +
  scale_fill_brewer(palette = "Spectral") +
  theme(axis.line = element_blank(), 
        panel.grid = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(hjust = 0.5)) + 
  labs(fill="Genre", 
       x=NULL, 
       y=NULL, 
       title="All Songs Genre Pie Chart") +
  coord_polar(theta = "y", start = 0)

ggsave(
  filename = "plots/all_genre.png", 
  plot = all_genre,
  width = 6,
  height = 6
)

# distribution of keys 
key_counts <- spotify_pop %>%
  group_by(key) %>%
  summarize(count = n())

key_circ <- ggplot(key_counts, aes(x = key, y = count)) +
  geom_col(width = 1, fill = "lightblue") +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.title = element_text(size = 15),
    axis.text.x = element_text(face = "bold")
  ) +
  scale_x_discrete(NULL, expand = c(0, 0), limits = key_counts$key) +
  scale_y_continuous(NULL, expand = c(0, 0)) +
  geom_hline(yintercept = c(1000, 2000, 3000), linetype = "dotted") +
  ggtitle("Circular Distribution of Keys") +
  geom_segment(x = 0.5:length(unique(key_counts$key)), y = 0, xend = 0.5:length(unique(key_counts$key)), yend = 3600) +
  annotate(geom = "text", label = c("0-1000", "1000-2000", "2000-3000"),
           x = 0.5, 
           y = c(750, 1750, 2750),
           size = 3,
           fontface = "italic") +
  coord_polar()

ggsave(
  filename = "plots/key_circ.png", 
  plot = key_circ,
  width = 6,
  height = 6
)

# Bivariate Analysis ----

# loudness vs energy
loud_pop <- ggplot(spotify_pop, aes(x = loudness, y = energy)) +
  geom_point(alpha = 0.3, size = 1) +
  labs(title = "Loudness vs Energy for Top Songs") +
  theme_minimal()

ggsave(
  filename = "plots/loud_pop.png",
  plot = loud_pop,
  width = 6,
  height = 5
)

# explicit vs popularity
explicit_5 <- spotify_data %>%
  mutate(popularity >= 70) %>%
  ggplot(aes(x = `popularity >= 70`, fill = explicit)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "Proportion of Explicit Songs in Top 5%",
       x = "Popularity in Top 5%",
       y = "Count",
       fill = "Explicit")

ggsave(
  filename = "plots/explicit_5.png",
  plot = explicit_5,
  width = 6,
  height = 5
)

# duration vs tempo
tempo_dur <- ggplot(spotify_pop, aes(x = duration_ms, y = tempo)) +
  geom_point(alpha = 0.3, size = 1) +
  theme_minimal() +
  labs(title = "Duration vs Tempo for Top Songs",
       x = "Duration (ms)",
       y = "Tempo (BPM)")

ggsave(
  filename = "plots/tempo_dur.png",
  plot = tempo_dur,
  width = 6,
  height = 5
)


# Multivariate Analysis ----

# correlation heatmap
numeric_data_pop <- spotify_pop %>% select(where(is.numeric), -`...1`, -time_signature, -mode, -key)
correlation3 <- cor(numeric_data_pop, use = "complete.obs") 
correlation3 <- as.data.frame(as.table(correlation3))

corr_pop <- ggplot(correlation3, aes(x = Var1, y = Var2, fill = Freq)) + 
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), space = "Lab", 
                       name = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "Numeric Metric Correlation Heatmap for Most Popular Songs", x = "", y = "")

ggsave(
  filename = "plots/corr_pop.png", 
  plot = corr_pop,
  width = 7,
  height = 6
)
