# TidyTuesday 2025-07-08 -- The xkcd Colour Survey
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-07-08
# 1,058,211 colour namings by 152,401 respondents, plus the 949 ranked colour names.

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

src  <- "Source: TidyTuesday 2025-07-08 - xkcd Colour Survey (Randall Munroe)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-07-08/"

answers <- read_csv(paste0(base, "answers.csv"),     show_col_types = FALSE)
ranks   <- read_csv(paste0(base, "color_ranks.csv"), show_col_types = FALSE)
users   <- read_csv(paste0(base, "users.csv"),       show_col_types = FALSE)

rgb_of <- function(hex) {
  m <- col2rgb(hex)
  tibble(r = m[1, ], g = m[2, ], b = m[3, ])
}
hsv_of <- function(hex) {
  m <- rgb2hsv(col2rgb(hex))
  tibble(h = m[1, ] * 360, s = m[2, ], v = m[3, ])
}

ranks <- bind_cols(ranks, hsv_of(ranks$hex))

# ---- Plot 1: the 949 named colours, laid out by hue ---------------------------
p1_dat <- ranks |>
  arrange(h, s) |>
  mutate(i = row_number() - 1, col = i %% 30, row = 31 - i %/% 30)

p1 <- ggplot(p1_dat, aes(col, row, fill = hex)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  scale_fill_identity() +
  coord_equal() +
  labs(
    title    = "Every colour the survey named",
    subtitle = "949 names, ordered by hue then saturation",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), axis.ticks = element_blank())

ggsave("plot1.png", p1, width = 8, height = 9, dpi = 300, bg = "white")

# ---- Plot 2: where the named colours sit ---------------------------------------
p2_lab <- ranks |> filter(rank <= 24)

p2 <- ggplot(ranks, aes(h, s)) +
  geom_point(aes(colour = hex, size = v), alpha = 0.9) +
  geom_text_repel(data = p2_lab, aes(label = color), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.14, box.padding = 0.5, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_identity() +
  scale_size_area(max_size = 5, name = "Value (brightness)") +
  scale_x_continuous(breaks = seq(0, 360, 60),
                     labels = function(x) paste0(x, "°")) +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "The colour wheel of the survey",
    subtitle = "Hue against saturation; the 24 highest-ranked names are labelled",
    x = "Hue", y = "Saturation", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: how popular is each rank ------------------------------------------
p3_named <- answers |>
  inner_join(select(ranks, hex, color), by = "hex") |>
  count(color, hex, name = "n") |>
  slice_max(n, n = 26, with_ties = FALSE) |>
  mutate(color = fct_reorder(color, n))

p3 <- ggplot(p3_named, aes(n, color, fill = hex)) +
  geom_col(width = 0.74, colour = "grey40", linewidth = 0.2) +
  scale_fill_identity() +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The exact hex codes people picked most",
    subtitle = "Times a survey answer matched one of the 949 canonical colour codes",
    x = "Answers", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: who took the survey ------------------------------------------------
p4_dat <- users |>
  mutate(monitor = factor(monitor, c("LCD", "CRT", "monitor-other")),
         chromo = case_when(y_chromosome == 1 ~ "Has a Y chromosome",
                            y_chromosome == 0 ~ "No Y chromosome",
                            TRUE ~ "Not stated"),
         cb = case_when(colorblind == 1 ~ "Colourblind",
                        colorblind == 0 ~ "Not colourblind",
                        TRUE ~ "Not stated")) |>
  count(monitor, chromo, cb)

p4 <- ggplot(p4_dat, aes(n, monitor, fill = cb)) +
  geom_col(width = 0.72) +
  facet_wrap(~chromo, ncol = 1) +
  scale_fill_manual(values = c(Colourblind = "#E76F51",
                               `Not colourblind` = "#2A9D8F",
                               `Not stated` = "grey72"), name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Who answered the colour survey",
    subtitle = "Respondents by monitor type, self-reported chromosome and colour vision",
    x = "Respondents", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: how many colours each person named --------------------------------
p5_dat <- answers |>
  count(user_id, name = "answers") |>
  left_join(users, by = "user_id") |>
  mutate(cb = case_when(colorblind == 1 ~ "Colourblind",
                        colorblind == 0 ~ "Not colourblind",
                        TRUE ~ "Not stated"))

p5 <- ggplot(p5_dat, aes(answers, fill = cb)) +
  geom_histogram(bins = 40, colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = c(Colourblind = "#E76F51",
                               `Not colourblind` = "#2A9D8F",
                               `Not stated` = "grey72"), name = NULL) +
  scale_x_log10(labels = comma) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Most people named a handful of colours",
    subtitle = "Answers given per respondent, log scale",
    x = "Answers given", y = "Respondents", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9, height = 5.2, dpi = 300, bg = "white")
