# TidyTuesday 2026-06-23 -- Papal Encyclicals
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-06-23
# 213 encyclicals since 1878, plus the full text of two on labour and society.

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

src  <- "Source: TidyTuesday 2026-06-23 - papal encyclicals"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-06-23/"
gold <- "#C8963E"; papal <- "#7B2D26"; ink <- "#2F3E46"; stone <- "#8A8D91"
epal <- c(`Rerum Novarum` = papal, `Magnifica Humanitas` = "#2A6F97")

enc   <- read_csv(paste0(base, "encyclicals.csv"),          show_col_types = FALSE)
papal_e <- read_csv(paste0(base, "papal_encyclicals.csv"),  show_col_types = FALSE)
scrip <- read_csv(paste0(base, "scripture_references.csv"), show_col_types = FALSE)

# ---- Plot 1: a century and a half of encyclicals -----------------------------------
p1 <- papal_e |>
  count(year, pope) |>
  mutate(pope = fct_reorder(pope, year, min)) |>
  ggplot(aes(year, n, fill = pope)) +
  geom_col(width = 0.9) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(breaks = seq(1880, 2020, 20)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Encyclicals published each year since 1878",
    subtitle = "Coloured by the pope who issued them",
    x = NULL, y = "Encyclicals", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: the popes and their output ---------------------------------------------
p2_dat <- papal_e |>
  summarise(encyclicals = n(), first = min(year), last = max(year),
            start = first(pontificate_start), end = first(pontificate_end),
            country = first(birth_country), .by = pope) |>
  mutate(years = as.numeric(coalesce(end, as_date("2026-06-23")) - start) / 365.25,
         pope = fct_reorder(pope, start))

p2 <- ggplot(p2_dat, aes(y = pope)) +
  geom_segment(aes(x = start, xend = coalesce(end, as_date("2026-06-23")),
                   yend = pope, colour = country), linewidth = 2.6,
               lineend = "round") +
  geom_text(aes(x = start, label = paste0(encyclicals, " encyclicals"),
                hjust = if_else(start > as_date("1975-01-01"), 1.05, -0.05)),
            size = 3, colour = "grey30") +
  scale_colour_viridis_d(option = "mako", direction = -1, end = 0.9, name = NULL) +
  scale_x_date(date_breaks = "20 years", date_labels = "%Y") +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Eleven pontificates, 1878 to today",
    subtitle = "Length of each pontificate and how many encyclicals it produced",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: the shape of two documents -----------------------------------------------
p3 <- enc |>
  ggplot(aes(paragraph, word_count, colour = encyclical)) +
  geom_line(linewidth = 0.5, alpha = 0.7) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.3, se = FALSE,
              linewidth = 1.2) +
  facet_wrap(~encyclical, scales = "free_x", ncol = 1) +
  scale_colour_manual(values = epal, guide = "none") +
  labs(
    title    = "Paragraph length through two encyclicals",
    subtitle = "Words in each numbered paragraph",
    x = "Paragraph number", y = "Words", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: what scripture they quote --------------------------------------------------
p4_dat <- scrip |>
  count(book, testament, encyclical) |>
  mutate(total = sum(n), .by = book) |>
  mutate(book = fct_reorder(book, total))

p4 <- ggplot(p4_dat, aes(n, book, fill = encyclical)) +
  geom_col(width = 0.72) +
  facet_grid(rows = vars(testament), scales = "free_y", space = "free_y") +
  scale_fill_manual(values = epal, name = NULL) +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Which books of the Bible are cited",
    subtitle = "Scripture references in the two full-text encyclicals",
    x = "References", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.2, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: the vocabulary of the two texts ----------------------------------------------
stop_words <- c("the", "of", "and", "to", "in", "is", "that", "not", "it", "for",
  "be", "which", "as", "by", "with", "are", "or", "this", "but", "from", "have",
  "all", "they", "their", "has", "who", "so", "we", "may", "can", "must", "its",
  "on", "at", "an", "if", "was", "them", "these", "such", "when", "there",
  "been", "any", "more", "into", "our", "his", "he", "one", "no", "should",
  "would", "will", "shall", "those", "other", "than", "also", "himself")

p5_dat <- enc |>
  transmute(encyclical, word = str_split(str_to_lower(text), "[^a-z']+")) |>
  unnest(word) |>
  filter(nchar(word) > 3, !word %in% stop_words) |>
  count(encyclical, word) |>
  mutate(share = n / sum(n), .by = encyclical) |>
  slice_max(share, n = 14, by = encyclical, with_ties = FALSE)

reorder_within <- function(x, by, within) {
  factor(paste(x, within, sep = "___"),
         levels = unique(paste(x, within, sep = "___")[order(within, by)]))
}

p5 <- ggplot(p5_dat, aes(share, reorder_within(word, share, encyclical),
                         fill = encyclical)) +
  geom_col(width = 0.72) +
  facet_wrap(~encyclical, scales = "free") +
  scale_fill_manual(values = epal, guide = "none") +
  scale_y_discrete(labels = function(x) str_remove(x, "___.*$")) +
  scale_x_continuous(labels = label_percent(accuracy = 0.1),
                     breaks = pretty_breaks(3), expand = expansion(c(0, 0.1))) +
  labs(
    title    = "The words each encyclical leans on",
    subtitle = "Share of the document's words, after removing common function words",
    x = "Share of words", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.6, height = 5.6, dpi = 300, bg = "white")
