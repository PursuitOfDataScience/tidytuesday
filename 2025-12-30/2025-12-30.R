# TidyTuesday 2025-12-30 -- Christmas Novels
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-12-30
# 42 public-domain Christmas novels from Project Gutenberg, with their full text.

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

src  <- "Source: TidyTuesday 2025-12-30 - Project Gutenberg Christmas novels"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-12-30/"
holly <- "#0B6E4F"; berry <- "#C1121F"; gold <- "#E9A03C"; snow <- "#A8C6E8"

novels  <- read_csv(paste0(base, "christmas_novels.csv"),        show_col_types = FALSE)
authors <- read_csv(paste0(base, "christmas_novel_authors.csv"), show_col_types = FALSE)
txt     <- read_csv(paste0(base, "christmas_novel_text.csv"),    show_col_types = FALSE) |>
  mutate(text = replace_na(text, ""), words = str_count(text, "\\S+"))

books <- novels |>
  distinct(gutenberg_id, .keep_all = TRUE) |>
  mutate(title = str_squish(str_replace_all(title, "[\r\n]+", " "))) |>
  left_join(authors, by = "gutenberg_author_id") |>
  left_join(summarise(txt, words = sum(words), lines = n(), .by = gutenberg_id),
            by = "gutenberg_id")

# ---- Plot 1: how long each novel is -----------------------------------------------
p1 <- books |>
  filter(!is.na(words)) |>
  mutate(title = fct_reorder(str_trunc(title, 46), words)) |>
  ggplot(aes(words, title, fill = birthdate)) +
  geom_col(width = 0.74) +
  scale_fill_viridis_c(option = "viridis", direction = -1,
                       guide = cbar("Author's year of birth")) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Forty Christmas novels, by length",
    subtitle = "Words in each Project Gutenberg text",
    x = "Words", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.78)))

ggsave("plot1.png", p1, width = 9.4, height = 11.2, dpi = 300, bg = "white")

# ---- Plot 2: the Christmas vocabulary -----------------------------------------------
stop_words <- c("the", "and", "of", "to", "a", "in", "i", "he", "it", "was",
  "that", "his", "with", "her", "for", "you", "as", "she", "had", "is", "not",
  "but", "at", "on", "him", "be", "have", "my", "me", "they", "all", "so",
  "were", "this", "by", "which", "there", "one", "from", "or", "an", "we",
  "their", "when", "them", "no", "up", "out", "would", "who", "if", "said",
  "what", "been", "will", "are", "little", "then", "into", "do", "very", "your",
  "could", "did", "more", "now", "some", "about", "how", "any", "than", "upon")

p2_dat <- txt |>
  transmute(word = str_split(str_to_lower(text), "[^a-z']+")) |>
  unnest(word) |>
  filter(nchar(word) > 2, !word %in% stop_words) |>
  count(word, sort = TRUE) |>
  slice_head(n = 26) |>
  mutate(word = fct_reorder(word, n))

p2 <- ggplot(p2_dat, aes(n, word, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#CBE4D4", holly, "#053B2A"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The words of a Christmas novel",
    subtitle = "Most frequent words across all forty texts",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: where Christmas appears in the book -------------------------------------
p3_dat <- txt |>
  mutate(pos = row_number() / n(), .by = gutenberg_id) |>
  mutate(bin = cut(pos, seq(0, 1, 0.05), labels = FALSE, include.lowest = TRUE),
         xmas = str_detect(str_to_lower(text), "christmas")) |>
  summarise(rate = mean(xmas), .by = c(gutenberg_id, bin)) |>
  summarise(rate = mean(rate), .by = bin) |>
  mutate(pos = bin / 20)

p3 <- ggplot(p3_dat, aes(pos, rate)) +
  geom_col(aes(fill = rate), width = 0.045) +
  scale_fill_gradientn(colours = c("#CBE4D4", holly, berry), guide = "none") +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Where the word Christmas falls in the book",
    subtitle = "Share of lines mentioning Christmas, averaged across all forty texts",
    x = "Position through the book", y = "Share of lines", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 4: the authors --------------------------------------------------------------
p4_dat <- authors |>
  filter(!is.na(birthdate)) |>
  left_join(count(novels, gutenberg_author_id, name = "books"),
            by = "gutenberg_author_id") |>
  mutate(lifespan = deathdate - birthdate,
         author = fct_reorder(str_trunc(author, 30), birthdate))

p4 <- ggplot(p4_dat, aes(y = author)) +
  geom_segment(aes(x = birthdate, xend = deathdate, yend = author,
                   colour = lifespan), linewidth = 1.8, lineend = "round") +
  geom_point(aes(x = birthdate, size = books), colour = berry) +
  scale_colour_viridis_c(option = "viridis", direction = -1,
                         guide = cbar("Lifespan (years)")) +
  scale_size_area(max_size = 5, breaks = c(1, 2, 3), name = "Novels in the set") +
  scale_x_continuous(breaks = seq(1800, 1980, 20)) +
  labs(
    title    = "The lives of the Christmas novelists",
    subtitle = "Birth to death for each author in the collection",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.7)))

ggsave("plot4.png", p4, width = 9.2, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: length against line length ------------------------------------------------
p5_dat <- txt |>
  filter(words > 0) |>
  summarise(words = sum(words), lines = n(), mean_line = mean(words),
            .by = gutenberg_id) |>
  left_join(distinct(novels, gutenberg_id, .keep_all = TRUE), by = "gutenberg_id")

p5 <- ggplot(p5_dat, aes(words, mean_line)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = lines, size = lines), alpha = 0.9) +
  geom_text_repel(aes(label = str_trunc(title, 26)), size = 2.8, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 6,
                  seed = 3, max.overlaps = 18, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "mako", direction = -1, labels = comma,
                         guide = cbar("Lines of text")) +
  scale_size_area(max_size = 7, guide = "none") +
  scale_x_continuous(labels = comma) +
  labs(
    title    = "Book length against line length",
    subtitle = "Mean words per line of text in each novel",
    x = "Words in the book", y = "Mean words per line", caption = src
  )

ggsave("plot5.png", p5, width = 9.4, height = 6.2, dpi = 300, bg = "white")
