# TidyTuesday 2026-01-20 -- Astronomy Picture of the Day
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-01-20
# 6,888 NASA Astronomy Picture of the Day entries.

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

theme_set(theme_tt(dark = TRUE))
src   <- "Source: TidyTuesday 2026-01-20 - NASA Astronomy Picture of the Day"
night <- "#14161C"
star  <- c("#FFE082", "#F7B32B", "#E4572E", "#8367C7", "#4EA5D9")

apod <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-01-20/apod.csv",
  show_col_types = FALSE
) |>
  mutate(year = year(date), words = str_count(explanation, "\\S+"))

# ---- Plot 1: three decades of pictures ---------------------------------------------
p1 <- apod |>
  count(year, media_type) |>
  ggplot(aes(year, n, fill = media_type)) +
  geom_col(width = 0.85) +
  scale_fill_manual(values = c(image = "#4EA5D9", video = "#E4572E",
                               other = "#F7B32B"), name = NULL) +
  scale_x_continuous(breaks = seq(1996, 2026, 5)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Every Astronomy Picture of the Day",
    subtitle = "Entries per year by media type",
    x = NULL, y = "Entries", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot1.png", p1, width = 9.4, height = 5.2, dpi = 300, bg = night)

# ---- Plot 2: what the sky is made of ------------------------------------------------
objects <- c("galaxy", "nebula", "moon", "sun", "comet", "aurora", "eclipse",
             "mars", "jupiter", "saturn", "star cluster", "supernova",
             "black hole", "milky way", "meteor", "telescope", "rover",
             "spacecraft", "asteroid", "venus")

low <- str_to_lower(paste(apod$title, apod$explanation))
p2_dat <- tibble(object = objects) |>
  mutate(n = map_int(object, ~ sum(str_detect(low, fixed(.x))))) |>
  mutate(object = fct_reorder(str_to_sentence(object), n))

p2 <- ggplot(p2_dat, aes(n, object)) +
  geom_segment(aes(x = 0, xend = n, yend = object), colour = "grey32",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_gradientn(colours = rev(star), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "What the universe is made of, according to APOD",
    subtitle = "Entries mentioning each object in the title or explanation",
    x = "Entries", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot2.png", p2, width = 9, height = 6.4, dpi = 300, bg = night)

# ---- Plot 3: the astrophotographers ---------------------------------------------------
p3_dat <- apod |>
  filter(!is.na(copyright)) |>
  mutate(who = str_squish(str_replace_all(copyright, "\\s+", " "))) |>
  count(who) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(who = fct_reorder(str_trunc(who, 32), n))

p3 <- ggplot(p3_dat, aes(n, who, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#3D4A6B", "#4EA5D9", "#FFE082"),
                       guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The photographers behind the pictures",
    subtitle = "Entries credited to each name",
    x = "Entries", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot3.png", p3, width = 8.8, height = 6.4, dpi = 300, bg = night)

# ---- Plot 4: the explanations get longer? ---------------------------------------------
p4 <- apod |>
  filter(words > 20, words < 400) |>
  ggplot(aes(date, words)) +
  geom_point(aes(colour = media_type), size = 0.6, alpha = 0.35) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.2, se = FALSE,
              colour = "#FFE082", linewidth = 1.1) +
  scale_colour_manual(values = c(image = "#4EA5D9", video = "#E4572E",
                                 other = "#F7B32B"), name = NULL,
                      guide = guide_legend(override.aes = list(size = 3,
                                                               alpha = 1))) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  labs(
    title    = "How long an APOD explanation runs",
    subtitle = "Words in the caption of each entry",
    x = NULL, y = "Words", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot4.png", p4, width = 9.6, height = 5.4, dpi = 300, bg = night)

# ---- Plot 5: the calendar of the cosmos ------------------------------------------------
p5_dat <- apod |>
  mutate(month = month(date, label = TRUE)) |>
  count(year, month) |>
  filter(year >= 1996)

p5 <- ggplot(p5_dat, aes(year, fct_rev(month), fill = n)) +
  geom_tile(colour = night, linewidth = 0.5) +
  scale_fill_gradientn(colours = c("#22252E", "#3D4A6B", "#4EA5D9", "#FFE082"),
                       guide = cbar("Entries that month")) +
  scale_x_continuous(breaks = seq(1996, 2026, 5), expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "A picture (almost) every day",
    subtitle = "Entries per month since 1996",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot5.png", p5, width = 9.6, height = 5, dpi = 300, bg = night)
