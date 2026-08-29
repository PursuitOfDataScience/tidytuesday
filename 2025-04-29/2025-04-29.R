# TidyTuesday 2025-04-29 -- useR! 2025 Programme
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-04-29
# 128 accepted talks, posters and tutorials at useR! 2025 in Durham, NC.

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

src <- "Source: TidyTuesday 2025-04-29 - useR! 2025 programme (Nicola Rennie)"
rblue <- "#276DC3"; rgrey <- "#8A9199"; leaf <- "#4F772D"; plum <- "#7B4B94"

user <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-04-29/user2025.csv",
  show_col_types = FALSE
)

# ---- Plot 1: the sessions of useR! 2025 ---------------------------------------
p1_dat <- user |>
  count(session) |>
  mutate(session = fct_reorder(session, n))

p1 <- ggplot(p1_dat, aes(n, session, fill = n)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = n), hjust = -0.3, size = 3.2, colour = "grey35") +
  scale_fill_gradient(low = "#BBD2ED", high = rblue, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.1))) +
  labs(
    title    = "The useR! 2025 programme",
    subtitle = "Accepted contributions per session",
    x = "Contributions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: the conference timetable -----------------------------------------
p2_dat <- user |>
  mutate(kind = case_when(
    session %in% c("Virtual", "Virtual Lightning") ~ "Virtual",
    session == "Poster"                            ~ "Poster",
    session == "Lightning"                         ~ "Lightning",
    session == "Tutorial"                          ~ "Tutorial",
    TRUE                                           ~ "Regular talk")) |>
  count(date, room, kind) |>
  mutate(room = fct_reorder(room, n, sum),
         kind = factor(kind, c("Regular talk", "Lightning", "Poster",
                               "Tutorial", "Virtual")))

p2 <- ggplot(p2_dat, aes(n, room, fill = kind)) +
  geom_col(width = 0.74) +
  facet_wrap(~format(date, "%a %d %b"), ncol = 1, scales = "free_y") +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Where and when useR! happens",
    subtitle = "Contributions by day, room and kind of session",
    x = "Contributions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.8, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 3: the keywords authors chose ---------------------------------------
p3_dat <- user |>
  filter(!is.na(keywords)) |>
  separate_longer_delim(keywords, ",") |>
  mutate(kw = str_squish(str_to_lower(keywords))) |>
  filter(kw != "") |>
  count(kw) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(kw = fct_reorder(kw, n))

p3 <- ggplot(p3_dat, aes(n, kw)) +
  geom_segment(aes(x = 0, xend = n, yend = kw), colour = "grey85", linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradient(low = "#B7D4B1", high = leaf, guide = "none") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.07))) +
  labs(
    title    = "What useR! 2025 is about",
    subtitle = "Author-supplied keywords across 128 contributions",
    x = "Contributions using the keyword", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: how long the abstracts run ----------------------------------------
p4_dat <- user |>
  mutate(words = str_count(content, "\\S+"),
         session = fct_lump_n(session, 8, other_level = "Other sessions", ties.method = "first")) |>
  mutate(session = fct_reorder(session, words, median))

p4 <- ggplot(p4_dat, aes(words, session, fill = session)) +
  geom_boxplot(width = 0.55, outlier.shape = NA, alpha = 0.55, linewidth = 0.4,
               colour = "grey30") +
  geom_jitter(height = 0.14, size = 1.9, alpha = 0.6, colour = "grey25") +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.9, guide = "none") +
  labs(
    title    = "How long an abstract runs",
    subtitle = "Words in the submitted description, by session",
    x = "Words in the abstract", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: who is speaking ----------------------------------------------------
p5_dat <- user |>
  mutate(org = str_extract(speakers, "\\(([^)]+)\\)"),
         org = str_squish(str_remove_all(coalesce(org, "(Not stated)"), "[()]")),
         org = str_remove(org, ",.*$")) |>
  count(org) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(org = fct_reorder(str_trunc(org, 34), n))

p5 <- ggplot(p5_dat, aes(n, org, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradient(low = "#D5C3E2", high = plum, guide = "none") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The institutions on the programme",
    subtitle = "Contributions by the first speaker's stated affiliation",
    x = "Contributions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 5.8, dpi = 300, bg = "white")
