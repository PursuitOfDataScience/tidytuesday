# TidyTuesday 2025-01-14 -- posit::conf Talks
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-01-14
# The 2023 and 2024 posit::conf programmes.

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

src  <- "Source: TidyTuesday 2025-01-14 - posit::conf 2023 and 2024 programmes"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-14/"
blue <- "#447099"; orange <- "#EE6331"; teal <- "#419599"; grey <- "#404041"

c23 <- read_csv(paste0(base, "conf2023.csv"), show_col_types = FALSE)
c24 <- read_csv(paste0(base, "conf2024.csv"), show_col_types = FALSE)

talks <- bind_rows(
  transmute(c23, year = 2023, title = session_title, speaker = speaker_name,
            track = block_track_title, text = session_abstract),
  transmute(c24, year = 2024, title = talk_title, speaker = speaker_name,
            track = track, text = description)
)

# ---- Plot 1: the tracks of each conference -----------------------------------
p1_dat <- talks |>
  count(year, track) |>
  mutate(track = fct_reorder(str_trunc(track, 40), n, sum))

p1 <- ggplot(p1_dat, aes(n, track, fill = factor(year))) +
  geom_col(position = position_dodge2(preserve = "single"), width = 0.78) +
  scale_fill_manual(values = c(`2023` = blue, `2024` = orange), name = NULL) +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.05))) +
  labs(
    title    = "What posit::conf talked about",
    subtitle = "Talks in each track, 2023 and 2024",
    x = "Talks", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.75)))

ggsave("plot1.png", p1, width = 9.6, height = 8, dpi = 300, bg = "white")

# ---- Plot 2: the shape of the 2023 schedule ----------------------------------
p2_dat <- c23 |>
  mutate(start = as_datetime(session_start),
         day = as_date(session_date),
         clock = as.numeric(hms::as_hms(start)) / 3600,
         end = clock + session_length / 60)

p2 <- ggplot(p2_dat, aes(y = fct_rev(fct_reorder(str_trunc(block_track_title, 34),
                                                 clock, min)))) +
  geom_segment(aes(x = clock, xend = end, yend = after_stat(y),
                   colour = session_type), linewidth = 3, lineend = "round",
               alpha = 0.85) +
  facet_wrap(~format(day, "%A %d %B"), ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c(regular = blue, lightning = orange,
                                 keynote = teal), name = NULL,
                      labels = str_to_sentence) +
  scale_x_continuous(breaks = seq(13, 23, 1),
                     labels = function(x) sprintf("%02d:00", x)) +
  labs(
    title    = "Two days of posit::conf 2023",
    subtitle = "Every session, placed by start time (UTC)",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.68)))

ggsave("plot2.png", p2, width = 10, height = 8, dpi = 300, bg = "white")

# ---- Plot 3: who sends the speakers ------------------------------------------
p3_dat <- c23 |>
  mutate(org = str_squish(str_remove(speaker_affiliation, ",.*$")),
         org = if_else(str_detect(org, regex("posit", ignore_case = TRUE)),
                       "Posit", org)) |>
  count(org) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(org = fct_reorder(str_trunc(org, 30), n))

p3 <- ggplot(p3_dat, aes(n, org)) +
  geom_segment(aes(x = 0, xend = n, yend = org), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_gradient(low = "#A9C1D9", high = blue, guide = "none") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Where the 2023 speakers came from",
    subtitle = "Speakers by affiliation",
    x = "Speakers", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: the vocabulary of a talk abstract -------------------------------
stop_words <- c("the", "and", "to", "of", "a", "in", "for", "with", "is", "we",
  "that", "this", "you", "on", "it", "as", "are", "our", "how", "will", "be",
  "can", "an", "from", "by", "your", "at", "or", "have", "has", "these", "their",
  "they", "them", "was", "were", "but", "not", "more", "than", "into", "using",
  "use", "used", "about", "also", "such", "when", "what", "which", "who", "if",
  "there", "then", "some", "all", "its", "his", "her", "i", "s", "t", "over")

p4_dat <- talks |>
  filter(!is.na(text)) |>
  transmute(year, word = str_split(str_to_lower(text), "[^a-z']+")) |>
  unnest(word) |>
  filter(nchar(word) > 2, !word %in% stop_words) |>
  count(year, word) |>
  slice_max(n, n = 15, by = year, with_ties = FALSE)

reorder_within <- function(x, by, within) {
  factor(paste(x, within, sep = "___"),
         levels = unique(paste(x, within, sep = "___")[order(within, by)]))
}

p4 <- ggplot(p4_dat, aes(n, reorder_within(word, n, year), fill = factor(year))) +
  geom_col(width = 0.72) +
  facet_wrap(~year, scales = "free") +
  scale_fill_manual(values = c(`2023` = blue, `2024` = orange), guide = "none") +
  scale_y_discrete(labels = function(x) str_remove(x, "___.*$")) +
  scale_x_continuous(breaks = pretty_breaks(4), expand = expansion(c(0, 0.1))) +
  labs(
    title    = "The words in a posit::conf abstract",
    subtitle = "Most frequent words in the session descriptions",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: how long a talk runs ---------------------------------------------
p5 <- c23 |>
  count(session_type, session_length) |>
  mutate(session_type = fct_reorder(str_to_sentence(session_type), n, sum)) |>
  ggplot(aes(factor(session_length), n, fill = session_type)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = n), position = position_stack(vjust = 0.5),
            colour = "white", size = 3.4, fontface = "bold") +
  scale_fill_manual(values = c(Regular = blue, Lightning = orange,
                               Keynote = teal), name = NULL) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Three lengths of talk",
    subtitle = "Sessions at posit::conf 2023 by scheduled minutes",
    x = "Scheduled length (minutes)", y = "Sessions", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 8.4, height = 5, dpi = 300, bg = "white")
