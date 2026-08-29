# TidyTuesday 2025-11-18 -- The Sherlock Holmes Canon
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-11-18
# 65,958 lines of text across the 48 Sherlock Holmes stories and novels.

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

src <- "Source: TidyTuesday 2025-11-18 - the Sherlock Holmes canon"
fog <- "#4A5759"; gas <- "#E9A03C"; ink <- "#22333B"; blood <- "#A4243B"

holmes <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-11-18/holmes.csv",
  show_col_types = FALSE
) |>
  mutate(text = replace_na(text, ""),
         words = str_count(text, "\\S+"),
         dialogue = str_detect(text, '"'))

# ---- Plot 1: how long each story is ------------------------------------------------
p1_dat <- holmes |>
  summarise(words = sum(words), lines = n(), .by = book) |>
  mutate(book = fct_reorder(str_trunc(book, 44), words))

p1 <- ggplot(p1_dat, aes(words, book, fill = words)) +
  geom_col(width = 0.74) +
  scale_fill_viridis_c(option = "cividis", direction = -1, guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The Sherlock Holmes canon, by length",
    subtitle = "Words in each story or novel",
    x = "Words", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.62)))

ggsave("plot1.png", p1, width = 9, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 2: dialogue and narration --------------------------------------------------
p2_dat <- holmes |>
  filter(words > 0) |>
  summarise(dialogue = mean(dialogue), words = sum(words), .by = book) |>
  mutate(book = fct_reorder(str_trunc(book, 40), dialogue))

p2 <- ggplot(p2_dat, aes(dialogue, book)) +
  geom_segment(aes(x = min(dialogue), xend = dialogue, yend = book),
               colour = "grey85", linewidth = 0.8) +
  geom_point(aes(size = words, colour = dialogue)) +
  scale_colour_gradientn(colours = c(fog, gas), guide = "none") +
  scale_size_area(max_size = 6, labels = comma, name = "Words in the story") +
  scale_x_continuous(labels = percent, expand = expansion(c(0.01, 0.06))) +
  labs(
    title    = "How much of each story is spoken aloud",
    subtitle = "Share of non-empty lines containing a quotation mark",
    x = "Share of lines with dialogue", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.62)))

ggsave("plot2.png", p2, width = 9, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 3: who is named, and how often --------------------------------------------
people <- c("Holmes", "Watson", "Lestrade", "Mycroft", "Moriarty", "Mrs. Hudson",
            "Gregson", "Baker Street", "Scotland Yard", "Irene Adler", "Mary",
            "Toby", "Baskerville", "Stapleton", "Moran")

p3_dat <- tibble(who = people) |>
  mutate(n = map_int(who, ~ sum(str_count(holmes$text, fixed(.x))))) |>
  filter(n > 0) |>
  mutate(who = fct_reorder(who, n))

p3 <- ggplot(p3_dat, aes(n, who)) +
  geom_segment(aes(x = 1, xend = n, yend = who), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_viridis_c(option = "cividis", direction = -1, trans = "log10",
                         guide = "none") +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.07))) +
  labs(
    title    = "The names of the canon",
    subtitle = "Times each name appears in the text, log scale",
    x = "Mentions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: the shape of a story ------------------------------------------------------
p4_dat <- holmes |>
  filter(words > 0) |>
  mutate(pos = line_num / max(line_num), .by = book) |>
  mutate(bin = cut(pos, seq(0, 1, 0.05), labels = FALSE, include.lowest = TRUE)) |>
  summarise(dialogue = mean(dialogue), words = mean(words), .by = c(book, bin)) |>
  summarise(dialogue = mean(dialogue), words = mean(words), .by = bin) |>
  mutate(pos = bin / 20)

p4 <- ggplot(p4_dat, aes(pos, dialogue)) +
  geom_col(aes(fill = words), width = 0.045) +
  scale_fill_viridis_c(option = "inferno", direction = -1, end = 0.9,
                       guide = cbar("Mean words per line")) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Dialogue through the arc of a story",
    subtitle = "Share of lines containing speech, averaged across all 48 texts",
    x = "Position through the story", y = "Share of lines with dialogue",
    caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the words Conan Doyle reaches for ------------------------------------------
stop_words <- c("the", "and", "of", "to", "a", "i", "in", "that", "it", "was",
  "he", "you", "his", "is", "my", "have", "had", "with", "for", "as", "not",
  "but", "at", "him", "we", "on", "me", "there", "be", "which", "this", "said",
  "from", "were", "one", "so", "all", "by", "no", "they", "her", "she", "an",
  "would", "what", "when", "are", "if", "has", "been", "will", "who", "them",
  "then", "up", "out", "or", "do", "very", "our", "your", "some", "into",
  "could", "am", "did", "any", "more", "than", "now", "may", "how", "upon")

p5_dat <- holmes |>
  transmute(word = str_split(str_to_lower(text), "[^a-z']+")) |>
  unnest(word) |>
  filter(nchar(word) > 2, !word %in% stop_words) |>
  count(word, sort = TRUE) |>
  slice_head(n = 26) |>
  mutate(word = fct_reorder(word, n))

p5 <- ggplot(p5_dat, aes(n, word, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#D8DCDD", fog, ink), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The vocabulary of Baker Street",
    subtitle = "Most frequent words after removing common function words",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.4, height = 7, dpi = 300, bg = "white")
