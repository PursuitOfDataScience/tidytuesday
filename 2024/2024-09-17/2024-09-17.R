# TidyTuesday 2024-09-17 -- Shakespeare Dialogue
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-09-17
# Every line of Hamlet, Macbeth and Romeo and Juliet.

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

src  <- "Source: TidyTuesday 2024-09-17 - shakespeare.mit.edu (via Nicola Rennie)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-09-17/"
ppal <- c(Hamlet = "#4C3B4D", Macbeth = "#A44A3F", `Romeo and Juliet` = "#2A6F97")

# Facet-local ordering helper (same idea as tidytext::reorder_within).
reorder_within <- function(x, by, within) {
  factor(paste(x, within, sep = "___"),
         levels = unique(paste(x, within, sep = "___")[order(within, by)]))
}

read_play <- function(f, nm) read_csv(paste0(base, f), show_col_types = FALSE) |>
  mutate(play = nm)

plays <- bind_rows(
  read_play("hamlet.csv",       "Hamlet"),
  read_play("macbeth.csv",      "Macbeth"),
  read_play("romeo_juliet.csv", "Romeo and Juliet")
) |>
  filter(character != "[stage direction]") |>
  mutate(words = str_count(dialogue, "\\S+"),
         act   = factor(act, paste("Act", c("I", "II", "III", "IV", "V"))),
         play  = factor(play, names(ppal)))

# ---- Plot 1: who does the talking ---------------------------------------------
p1_dat <- plays |>
  summarise(words = sum(words), .by = c(play, character)) |>
  mutate(share = words / sum(words), .by = play) |>
  slice_max(words, n = 10, by = play, with_ties = FALSE)

p1 <- ggplot(p1_dat, aes(words, reorder_within(character, words, play), fill = play)) +
  geom_col(width = 0.72) +
  facet_wrap(~play, scales = "free", ncol = 3) +
  scale_fill_manual(values = ppal, guide = "none") +
  scale_y_discrete(labels = function(x) str_remove(x, "___.*$")) +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     breaks = pretty_breaks(3), expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Who speaks the most words",
    subtitle = "Ten biggest speaking parts in each play",
    x = "Words spoken", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 11, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the rhythm of the acts ------------------------------------------
p2 <- plays |>
  summarise(words = sum(words), .by = c(play, act)) |>
  mutate(share = words / sum(words), .by = play) |>
  ggplot(aes(act, share, colour = play, group = play)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  scale_colour_manual(values = ppal, name = NULL) +
  scale_y_continuous(labels = percent, limits = c(0, NA)) +
  labs(
    title    = "Where the words fall across five acts",
    subtitle = "Share of each play's spoken words in each act",
    x = NULL, y = "Share of the play's words", caption = src
  )

ggsave("plot2.png", p2, width = 8.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: how long is a speech ---------------------------------------------
p3 <- plays |>
  filter(words > 0, words <= 200) |>
  ggplot(aes(words, fill = play)) +
  geom_histogram(binwidth = 4, boundary = 0, colour = "white", linewidth = 0.15) +
  facet_wrap(~play, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = ppal, guide = "none") +
  scale_x_continuous(breaks = seq(0, 200, 25)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Most lines are short",
    subtitle = "Words per speech, capped at 200",
    x = "Words in the speech", y = "Speeches", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the play as a strip ----------------------------------------------
p4_dat <- plays |>
  filter(!is.na(line_number)) |>
  mutate(top = fct_lump_n(character, 6, w = words, other_level = "Everyone else", ties.method = "first"),
         .by = play) |>
  mutate(pos = line_number / max(line_number), .by = play)

p4 <- ggplot(p4_dat, aes(pos, fct_rev(play), colour = top)) +
  geom_point(shape = "|", size = 4, alpha = 0.8) +
  facet_wrap(~play, ncol = 1, scales = "free_y") +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0.01, 0)) +
  guides(colour = guide_legend(nrow = 3, override.aes = list(shape = 15, size = 4))) +
  labs(
    title    = "Who is on stage, and when",
    subtitle = "Each tick is one speech, placed by position through the play",
    x = "Position through the play", y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_blank())

ggsave("plot4.png", p4, width = 10, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 5: the words Shakespeare reaches for -------------------------------
stop_words <- c("the", "and", "to", "of", "i", "a", "my", "in", "you", "that",
  "is", "not", "it", "with", "his", "this", "for", "but", "he", "your", "be",
  "as", "so", "him", "have", "will", "me", "our", "we", "what", "are", "on",
  "all", "thou", "thy", "thee", "shall", "her", "she", "no", "do", "by", "if",
  "or", "come", "let", "from", "was", "they", "their", "them", "would", "at",
  "which", "there", "than", "then", "now", "more", "when", "how", "us", "an",
  "hath", "up", "did", "were", "who", "yet", "well", "may", "make", "am")

p5_dat <- plays |>
  transmute(play, word = str_split(str_to_lower(dialogue), "[^a-z']+")) |>
  unnest(word) |>
  filter(nchar(word) > 2, !word %in% stop_words) |>
  count(play, word) |>
  slice_max(n, n = 12, by = play, with_ties = FALSE)

p5 <- ggplot(p5_dat, aes(n, reorder_within(word, n, play), fill = play)) +
  geom_col(width = 0.7) +
  facet_wrap(~play, scales = "free", ncol = 3) +
  scale_fill_manual(values = ppal, guide = "none") +
  scale_y_discrete(labels = function(x) str_remove(x, "___.*$")) +
  scale_x_continuous(breaks = pretty_breaks(3), expand = expansion(c(0, 0.1))) +
  labs(
    title    = "The words each play repeats",
    subtitle = "Most frequent words after removing common function words",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 10.4, height = 5.4, dpi = 300, bg = "white")
