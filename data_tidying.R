# Data Tidying ----
# Stat 301-1

# load data & packages ----
library(tidyverse)
spotify_data <- read_csv("data/spotify_data.csv")

# data overview ----
skimr::skim_without_charts(spotify_data)
spotify_data %>%
  summarize(across(everything(), ~ n_distinct(.)))

summary_stats <- skim(spotify_data) %>%
  filter(n_missing > 0) %>%
  select(skim_variable, n_missing, complete_rate) %>%
  rename(
    Variable = skim_variable,
    `Missing Values` = n_missing,
    `Complete Rate` = complete_rate
  )

# Display the table in HTML format
kable(summary_stats, caption = "Missingness of Spotify Dataset")

# make some variables categorical
spotify_data <- spotify_data %>%
  mutate(
    key = factor(key, levels = c(-1:11), labels = c("N/A", "C", "C#/Db", "D", "D#/Eb", "E", "F", "F#/Gb", "G", "G#/Ab", "A", "A#/Bb", "B")),
    mode = factor(mode, levels = c(0, 1), labels = c("Minor", "Major")),
    time_signature = factor(time_signature),
    track_genre = factor(track_genre)
         )

# lengthen dataset so each featured artist appears on a separate line

spotify_longer <- spotify_data %>%
  separate_rows(artists, sep = ";")

# reduce genres into broader categories
unique(spotify_data$track_genre)

genre_mapping <- c(
  "acoustic" = "Country/Folk",
  "afrobeat" = "World Music",
  "alt-rock" = "Rock/Metal",
  "alternative" = "Pop/Contemporary",
  "ambient" = "Ambient/Niche",
  "anime" = "Theatrical/Film",
  "black-metal" = "Rock/Metal",
  "bluegrass" = "Country/Folk",
  "blues" = "Classical/Jazz",
  "brazil" = "World Music",
  "breakbeat" = "Electronic/Dance",
  "british" = "World Music",
  "cantopop" = "World Music",
  "chicago-house" = "Electronic/Dance",
  "children" = "Ambient/Niche",
  "chill" = "Ambient/Niche",
  "classical" = "Classical/Jazz",
  "club" = "Electronic/Dance",
  "comedy" = "Theatrical/Film",
  "country" = "Country/Folk",
  "dance" = "Electronic/Dance",
  "dancehall" = "Electronic/Dance",
  "death-metal" = "Rock/Metal",
  "deep-house" = "Electronic/Dance",
  "detroit-techno" = "Electronic/Dance",
  "disco" = "Electronic/Dance",
  "disney" = "Theatrical/Film",
  "drum-and-bass" = "Electronic/Dance",
  "dub" = "Electronic/Dance",
  "dubstep" = "Electronic/Dance",
  "edm" = "Electronic/Dance",
  "electro" = "Electronic/Dance",
  "electronic" = "Electronic/Dance",
  "emo" = "Rock/Metal",
  "folk" = "Country/Folk",
  "forro" = "World Music",
  "french" = "World Music",
  "funk" = "Hip Hop/RNB",
  "garage" = "Rock/Metal",
  "german" = "World Music",
  "gospel" = "Hip Hop/RNB",
  "goth" = "Rock/Metal",
  "grindcore" = "Rock/Metal",
  "groove" = "Hip Hop/RNB",
  "grunge" = "Rock/Metal",
  "guitar" = "Classical/Jazz",
  "happy" = "Ambient/Niche",
  "hard-rock" = "Rock/Metal",
  "hardcore" = "Rock/Metal",
  "hardstyle" = "Rock/Metal",
  "heavy-metal" = "Rock/Metal",
  "hip-hop" = "Hip Hop/RNB",
  "honky-tonk" = "Country/Folk",
  "house" = "Electronic/Dance",
  "idm" = "Electronic/Dance",
  "indian" = "World Music",
  "indie-pop" = "Pop/Contemporary",
  "indie" = "Pop/Contemporary",
  "industrial" = "Rock/Metal",
  "iranian" = "World Music",
  "j-dance" = "World Music",
  "j-idol" = "World Music",
  "j-pop" = "World Music",
  "j-rock" = "World Music",
  "jazz" = "Classical/Jazz",
  "k-pop" = "World Music",
  "kids" = "Ambient/Niche",
  "latin" = "World Music",
  "latino" = "World Music",
  "malay" = "World Music",
  "mandopop" = "World Music",
  "metal" = "Rock/Metal",
  "metalcore" = "Rock/Metal",
  "minimal-techno" = "Electronic/Dance",
  "mpb" = "World Music",
  "new-age" = "Classical/Jazz",
  "opera" = "Classical/Jazz",
  "pagode" = "World Music",
  "party" = "Electronic/Dance",
  "piano" = "Classical/Jazz",
  "pop-film" = "Pop/Contemporary",
  "pop" = "Pop/Contemporary",
  "power-pop" = "Pop/Contemporary",
  "progressive-house" = "Electronic/Dance",
  "psych-rock" = "Rock/Metal",
  "punk-rock" = "Rock/Metal",
  "punk" = "Rock/Metal",
  "r-n-b" = "Hip Hop/RNB",
  "reggae" = "Hip Hop/RNB",
  "reggaeton" = "Hip Hop/RNB",
  "rock-n-roll" = "Rock/Metal",
  "rock" = "Rock/Metal",
  "rockabilly" = "Rock/Metal",
  "romance" = "World Music",
  "sad" = "Pop/Contemporary",
  "salsa" = "World Music",
  "samba" = "World Music",
  "sertanejo" = "World Music",
  "show-tunes" = "Theatrical/Film",
  "singer-songwriter" = "Pop/Contemporary",
  "ska" = "Rock/Metal",
  "sleep" = "Ambient/Niche",
  "songwriter" = "Pop/Contemporary",
  "soul" = "Hip Hop/RNB",
  "spanish" = "World Music",
  "study" = "Ambient/Niche",
  "swedish" = "World Music",
  "synth-pop" = "Pop/Contemporary",
  "tango" = "World Music",
  "techno" = "Electronic/Dance",
  "trance" = "Electronic/Dance",
  "trip-hop" = "Hip Hop/RNB",
  "turkish" = "World Music",
  "world-music" = "World Music"  
)

spotify_data <- spotify_data %>%
  mutate(broad_genre = recode(track_genre, !!!genre_mapping))

unique(spotify_data$broad_genre)




# lskdfjlaskdjflksajdfjkadsjfklasdjlfjasdklfjlakdj COME BACK TO THIS
ggplot(spotify_data, aes(x = broad_genre, y = popularity)) +
  geom_boxplot() +
  labs(title = "Track Popularity by Genre", x = "Genre", y = "Popularity") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))


ggplot(spotify_data, aes(x = energy)) +
  geom_histogram(binwidth = 0.05, fill = "skyblue", color = "black") +
  facet_wrap(~ broad_genre) +
  labs(title = "Energy Distribution by Genre", x = "Energy", y = "Count") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

