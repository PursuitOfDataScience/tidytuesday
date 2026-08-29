# TidyTuesday 2026-08-25 -- Country Music Lyrics
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-08-25
# 484 country songs that reached the top 30 between 2013 and 2019.

library(tidyverse)
library(scales)
library(ggrepel)

## ---- shared house style -----------------------------------------------------
theme_tt <- function(base_size = 13, grid = "xy", dark = FALSE) {
  ink   <- if (dark) "grey92" else "grey12"
  ink2  <- if (dark) "grey72" else "grey35"
  ink3  <- if (dark) "grey58" else "grey55"
  paper <- if (dark) "#14161C" else "white"
  line  <- if (dark) "grey27"  else "grey90"
  th <- theme_minimal(base_size = base_size) +
    theme(
      plot.title            = element_text(face = "bold", size = rel(1.45), colour = ink),
      plot.subtitle         = element_text(size = rel(0.95), colour = ink2,
                                           margin = margin(t = 4, b = 14)),
      plot.caption          = element_text(size = rel(0.7), colour = ink3, hjust = 0,
                                           margin = margin(t = 14)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.title.x          = element_text(colour = ink2, margin = margin(t = 8)),
      axis.title.y          = element_text(colour = ink2, margin = margin(r = 8)),
      axis.text             = element_text(colour = ink2),
      strip.text            = element_text(colour = ink, face = "bold", size = rel(0.9)),
      legend.position       = "top",
      legend.justification  = "left",
      legend.box            = "vertical",
      legend.box.just       = "left",
      legend.title          = element_text(colour = ink2, size = rel(0.85)),
      legend.text           = element_text(colour = ink2),
      panel.grid.minor      = element_blank(),
      panel.grid.major      = element_line(colour = line, linewidth = 0.3),
      plot.background       = element_rect(fill = paper, colour = NA),
      panel.background      = element_rect(fill = paper, colour = NA),
      plot.margin           = margin(20, 24, 16, 20)
    )
  if (grid == "x")    th <- th + theme(panel.grid.major.y = element_blank())
  if (grid == "y")    th <- th + theme(panel.grid.major.x = element_blank())
  if (grid == "none") th <- th + theme(panel.grid.major = element_blank())
  th
}
theme_set(theme_tt())
cbar <- function(title = NULL, w = 11)
  guide_colourbar(title = title, barwidth = unit(w, "lines"), barheight = unit(0.5, "lines"),
                  title.position = "top")

src  <- "Source: TidyTuesday 2026-08-25 - country music lyrics corpus"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-08-25/"
denim <- "#2A4D69"; whiskey <- "#B5651D"; dust <- "#C8963E"; pine <- "#4F772D"

songs     <- read_csv(paste0(base, "country_lyrics.csv"),      show_col_types = FALSE)
writers   <- read_csv(paste0(base, "top_all_writers.csv"),     show_col_types = FALSE)
primary   <- read_csv(paste0(base, "top_primary_writers.csv"), show_col_types = FALSE)
producers <- read_csv(paste0(base, "top_producers.csv"),       show_col_types = FALSE)

songs <- songs |>
  mutate(words = str_count(lyrics, "\\S+"),
         n_writers = str_count(writers, ",") + 1)

# ---- Plot 1: the artists of the top 30 -----------------------------------------
p1_dat <- songs |>
  count(artist, entered_top_30_in) |>
  mutate(total = sum(n), .by = artist) |>
  filter(artist %in% head(unique(artist[order(-total)]), 22)) |>
  mutate(artist = fct_reorder(artist, total))

p1 <- ggplot(p1_dat, aes(n, artist, fill = factor(entered_top_30_in))) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "inferno", direction = -1, end = 0.9,
                       name = "Year entered the top 30") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Who had the most country hits, 2013-2019",
    subtitle = "Songs entering the top 30",
    x = "Songs", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: the words of country music ------------------------------------------
stop_words <- c("the", "a", "i", "you", "and", "to", "it", "my", "in", "of",
  "me", "on", "that", "we", "your", "like", "all", "just", "up", "for", "with",
  "but", "got", "out", "so", "know", "she", "her", "he", "is", "this", "was",
  "when", "be", "do", "if", "no", "can", "get", "im", "you're", "aint", "yeah",
  "oh", "gonna", "wanna", "cause", "em", "its", "there", "what", "some", "down",
  "back", "one", "now", "let", "them", "they", "little", "well", "will", "an")

p2_dat <- songs |>
  transmute(word = str_split(str_to_lower(lyrics), "[^a-z']+")) |>
  unnest(word) |>
  mutate(word = str_remove_all(word, "'")) |>
  filter(nchar(word) > 2, !word %in% stop_words) |>
  count(word, sort = TRUE) |>
  slice_head(n = 28) |>
  mutate(word = fct_reorder(word, n))

p2 <- ggplot(p2_dat, aes(n, word, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#E7D3B5", dust, whiskey), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The vocabulary of a country hit",
    subtitle = "Most frequent words across 484 songs",
    x = "Times sung", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.4, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 3: the country song checklist --------------------------------------------
tropes <- c("truck", "beer", "whiskey", "dirt road", "tailgate", "jesus",
            "mama", "hometown", "moonlight", "denim", "boots", "tractor",
            "river", "radio", "front porch", "small town", "sunset", "creek")

low     <- str_to_lower(songs$lyrics)
n_songs <- nrow(songs)

p3_dat <- tibble(trope = tropes) |>
  mutate(hits = map_int(trope, ~ sum(str_detect(low, fixed(.x)))),
         share = hits / n_songs,
         trope = fct_reorder(str_to_title(trope), hits))

p3 <- ggplot(p3_dat, aes(share, trope)) +
  geom_segment(aes(x = 0, xend = share, yend = trope), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = hits, colour = share)) +
  scale_colour_gradientn(colours = c("#CBD9C0", pine, "#22371A"),
                         guide = "none") +
  scale_size_area(max_size = 8, name = "Songs mentioning it") +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The country song checklist",
    subtitle = "Share of the 484 songs that mention each word",
    x = "Share of songs", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: how many people write a hit ---------------------------------------------
p4 <- songs |>
  filter(!is.na(n_writers)) |>
  count(entered_top_30_in, n_writers) |>
  mutate(share = n / sum(n), .by = entered_top_30_in) |>
  ggplot(aes(entered_top_30_in, share, fill = factor(n_writers))) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.92,
                       name = "Credited writers") +
  scale_x_continuous(breaks = 2013:2019, expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Country songwriting is a committee sport",
    subtitle = "Share of each year's hits by number of credited writers",
    x = NULL, y = "Share of songs", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the writers and the producers --------------------------------------------
reorder_within <- function(x, by, within) {
  factor(paste(x, within, sep = "___"),
         levels = unique(paste(x, within, sep = "___")[order(within, by)]))
}

p5_dat <- bind_rows(
  writers |> slice_max(song_count, n = 18, with_ties = FALSE) |>
    transmute(name = writer, song_count, role = "Credited writer"),
  producers |> slice_max(song_count, n = 18, with_ties = FALSE) |>
    transmute(name = producer, song_count, role = "Producer")
)

p5 <- ggplot(p5_dat, aes(song_count, reorder_within(name, song_count, role),
                         fill = role)) +
  geom_col(width = 0.72) +
  facet_wrap(~role, scales = "free") +
  scale_fill_manual(values = c(`Credited writer` = denim, Producer = whiskey),
                    guide = "none") +
  scale_y_discrete(labels = function(x) str_remove(x, "___.*$")) +
  scale_x_continuous(breaks = pretty_breaks(4), expand = expansion(c(0, 0.08))) +
  labs(
    title    = "The people behind the hits",
    subtitle = "Songs credited to each writer and each producer",
    x = "Songs", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.8, height = 6.4, dpi = 300, bg = "white")
