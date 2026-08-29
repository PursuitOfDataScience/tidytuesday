# TidyTuesday 2023-10-31 -- Horror Legends
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-10-31
# 253 Snopes fact-checks of scary urban legends, 1997-2023.

library(tidyverse)
library(scales)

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

theme_set(theme_tt(dark = TRUE))

src <- "Source: TidyTuesday 2023-10-31 - Snopes horror legends (via Jonathan Kitt)"
ink <- "grey92"
pal <- c("Debunked" = "#E4572E", "Legend" = "#8367C7", "True" = "#31C48D",
         "Mixed / unclear" = "#F7B32B")

horror <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-10-31/horror_articles.csv",
  show_col_types = FALSE
) |>
  mutate(
    verdict = case_when(
      rating %in% c("false", "mostly false", "probably false", "miscaptioned") ~ "Debunked",
      rating == "legend"                                                       ~ "Legend",
      rating %in% c("true", "partly true", "was true; now outdated")           ~ "True",
      TRUE                                                                     ~ "Mixed / unclear"
    ),
    verdict = factor(verdict, names(pal)),
    year    = year(published),
    month   = month(published, label = TRUE)
  )

# ---- Plot 1: the verdicts Snopes handed down ---------------------------------
p1 <- horror |>
  count(rating, verdict) |>
  mutate(rating = fct_reorder(str_to_sentence(rating), n)) |>
  ggplot(aes(n, rating, fill = verdict)) +
  geom_col(width = 0.68) +
  geom_text(aes(label = n), hjust = -0.35, colour = ink, size = 3.6) +
  scale_fill_manual(values = pal, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.12))) +
  labs(
    title    = "Most horror legends do not survive a fact-check",
    subtitle = "Snopes verdicts on 253 scary claims, 1997-2023",
    x = "Articles", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot1.png", p1, width = 8.4, height = 5.6, dpi = 300, bg = "#14161C")

# ---- Plot 2: the fact-checking calendar --------------------------------------
p2_dat <- horror |> count(year, month) |> complete(year = full_seq(horror$year, 1), month, fill = list(n = 0))

p2 <- ggplot(p2_dat, aes(year, fct_rev(month), fill = n)) +
  geom_tile(colour = "#14161C", linewidth = 0.5) +
  scale_fill_gradientn(colours = c("#22252E", "#5C3D7A", "#B3453C", "#F7B32B"),
                       guide = cbar("Articles published")) +
  scale_x_continuous(breaks = seq(1998, 2022, 4), expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "A horror desk that burned bright, then went quiet",
    subtitle = "Articles per month; almost half of them landed between 1999 and 2001",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot2.png", p2, width = 9.6, height = 5.4, dpi = 300, bg = "#14161C")

# ---- Plot 3: a coxcomb of the horror season ----------------------------------
p3 <- horror |>
  count(month, verdict) |>
  ggplot(aes(month, n, fill = verdict)) +
  geom_col(width = 1, colour = "#14161C", linewidth = 0.4) +
  coord_polar(start = -pi / 12) +
  scale_fill_manual(values = pal, name = NULL) +
  scale_y_continuous(breaks = seq(10, 50, 10)) +
  labs(
    title    = "There is no single scary season",
    subtitle = "Articles by month, stacked by verdict - March leads, not October",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "xy", dark = TRUE) +
  theme(axis.text.y = element_text(size = rel(0.7), colour = "grey55"),
        panel.grid.major = element_line(colour = "grey27", linewidth = 0.25))

ggsave("plot3.png", p3, width = 7.6, height = 7.4, dpi = 300, bg = "#14161C")

# ---- Plot 4: who writes the ghost stories ------------------------------------
p4_dat <- horror |>
  mutate(author = fct_lump_n(author, 6, other_level = "12 other bylines", ties.method = "first")) |>
  count(author, verdict) |>
  mutate(total = sum(n), .by = author) |>
  mutate(author = fct_reorder(author, total))

p4 <- ggplot(p4_dat, aes(n, author, fill = verdict)) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = pal, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.04))) +
  labs(
    title    = "Two bylines carry the Snopes horror desk",
    subtitle = "Articles per author, split by verdict",
    x = "Articles", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot4.png", p4, width = 8.6, height = 5.2, dpi = 300, bg = "#14161C")

# ---- Plot 5: the vocabulary of a scary claim ---------------------------------
stop_words <- c(letters, "the", "a", "an", "and", "or", "of", "to", "in", "is", "was",
  "were", "are", "that", "this", "it", "its", "for", "on", "at", "as", "by", "with",
  "from", "has", "have", "had", "be", "been", "not", "no", "but", "his", "her", "he",
  "she", "they", "their", "them", "you", "your", "who", "which", "what", "when",
  "will", "can", "if", "into", "after", "out", "up", "one", "two", "s", "t", "photo",
  "photograph", "video", "image", "shows", "show", "real", "over", "about", "so",
  "than", "then", "there", "these", "those", "other", "such", "being", "during")

p5_dat <- horror |>
  transmute(verdict, word = str_split(str_to_lower(claim), "[^a-z']+")) |>
  unnest(word) |>
  filter(nchar(word) > 2, !word %in% stop_words) |>
  count(word, sort = TRUE) |>
  slice_head(n = 24) |>
  mutate(word = fct_reorder(word, n))

p5 <- ggplot(p5_dat, aes(n, word)) +
  geom_segment(aes(x = 0, xend = n, yend = word), colour = "grey30", linewidth = 0.8) +
  geom_point(aes(colour = n), size = 4.2) +
  scale_colour_gradientn(colours = c("#8367C7", "#E4572E", "#F7B32B"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The words a horror legend is built from",
    subtitle = "Most frequent words in the 253 fact-checked claims",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot5.png", p5, width = 8, height = 7.2, dpi = 300, bg = "#14161C")
