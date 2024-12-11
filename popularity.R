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

# top artists
spotify_pop_long %>%
  summarize(
    n = n(),
    .by = artists
  ) %>%
  arrange(desc(n)) %>%
  head(10)

# top albums
spotify_pop_long %>%
  summarize(
    n = n(),
    .by = album_name
  ) %>%
  arrange(desc(n)) %>%
  head(10)

# popularity distribution by genre
ggplot(spotify_pop, aes(x = broad_genre, y = popularity)) +
  geom_boxplot(fill = "skyblue", alpha = 0.3) +
  labs(title = "Track Popularity by Genre", x = "Genre", y = "Popularity") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

# energy distribution by genre
ggplot(spotify_pop, aes(x = energy)) +
  geom_histogram(binwidth = 0.05, fill = "skyblue", color = "black") +
  facet_wrap(~ broad_genre) +
  labs(title = "Energy Distribution by Genre", x = "Energy", y = "Count") +
  theme_minimal()

temp <- spalbum_nametemp <- spotify_pop %>% select(where(is.numeric), -`...1`, -time_signature, -mode, -key)
correlation3 <- cor(temp, use = "complete.obs") 
correlation3 <- as.data.frame(as.table(correlation3))

ggplot(spotify_pop, aes(x = factor(broad_genre), fill = key)) +
  geom_bar(position = "fill")

key_counts <- temp %>%
  group_by(key) %>%
  summarize(count = n())

ggplot(key_counts, aes(x = key, y = count)) +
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


  ggplot(key_counts, aes(x = key, y = count)) +
  geom_col(fill = "steelblue") +
  coord_polar() +
  labs(title = "Circular Distribution of Keys", x = "", y = "Count")

ggplot(key_counts_long, aes(x = variable, y = value)) +
  geom_col(width = 1, fill = "steelblue") +
  scale_x_discrete(NULL, expand = c(0, 0), limits = key_counts_long$variable) +
  scale_y_continuous(NULL, expand = c(0, 0)) +
  geom_hline(yintercept = 1:max(key_counts_long$value), linetype = "dotted") +
  ggtitle("Circular Distribution of Keys") +
  geom_segment(x = 0.5:length(unique(key_counts_long$variable)), y = 0, xend = 0.5:length(unique(key_counts_long$variable)), yend = max(key_counts_long$value)) +
  theme(
    axis.text = element_blank()
  ) +
  annotate(geom = "text", label = unique(key_counts_long$variable), x = rep(3, length(unique(key_counts_long$variable))), y = seq(0.7, length(unique(key_counts_long$variable)) * 1 + 0.7, length.out = length(unique(key_counts_long$variable))), size = 3) +
  coord_polar()


ggplot(key_counts, aes(x = key, y = count)) +
  geom_col(width = 1, fill = "steelblue") +
  scale_y_continuous(NULL, expand = c(0, 0)) +
  geom_hline(yintercept = c(1000, 2000, 3000), linetype = "dotted") +
  geom_segment(x = 0.5:4.5, y = 0, xend = 0.5:4.5, yend = 4) +
  annotate(geom = "text",
           label = c("1st-25th", "25th-50th", "50th-75th", "75th-99th"),
           x = rep(3, 4),
           y = c(0.7, 1.7, 2.7, 3.7),
           size = 3) +
  coord_polar() 

ggplot(correlation3, aes(x = Var1, y = Var2, fill = Freq)) + 
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), space = "Lab", 
                       name = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "Numeric Metric Correlation Heatmap", x = "", y = "")
