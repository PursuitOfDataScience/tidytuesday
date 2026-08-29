# TidyTuesday 2024-07-23 -- American Idol
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-07-23
# Eighteen seasons of auditions, contestants, songs, eliminations and ratings.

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

src  <- "Source: TidyTuesday 2024-07-23 - {americanidol} package (kkakey)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-07-23/"
idol <- "#B5179E"; fox <- "#1D3557"; abc <- "#E76F51"; glow <- "#F4A261"

auditions   <- read_csv(paste0(base, "auditions.csv"),    show_col_types = FALSE)
eliminations<- read_csv(paste0(base, "eliminations.csv"), show_col_types = FALSE)
finalists   <- read_csv(paste0(base, "finalists.csv"),    show_col_types = FALSE)
ratings     <- read_csv(paste0(base, "ratings.csv"),      show_col_types = FALSE)
seasons     <- read_csv(paste0(base, "seasons.csv"),      show_col_types = FALSE)
songs       <- read_csv(paste0(base, "songs.csv"),        show_col_types = FALSE)

# ---- Plot 1: a television juggernaut, deflating ------------------------------
r <- ratings |>
  mutate(air = mdy(airdate), network = if_else(season >= 16, "ABC", "Fox")) |>
  filter(!is.na(air), !is.na(viewers_in_millions))

p1 <- ggplot(r, aes(air, viewers_in_millions)) +
  geom_point(aes(colour = network), size = 1.3, alpha = 0.55) +
  geom_smooth(aes(group = season, colour = network), method = "loess",
              formula = y ~ x, se = FALSE, linewidth = 0.9) +
  scale_colour_manual(values = c(Fox = fox, ABC = abc), name = NULL) +
  scale_x_date(date_breaks = "3 years", date_labels = "%Y") +
  scale_y_continuous(labels = label_number(suffix = "M")) +
  labs(
    title    = "American Idol's audience, episode by episode",
    subtitle = "US viewers per broadcast (554 episodes with a parseable air date); one line per season",
    x = NULL, y = "Viewers", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the shape of a season -------------------------------------------
p2_dat <- r |>
  summarise(first = max(viewers_in_millions), last = min(viewers_in_millions),
            median = median(viewers_in_millions), .by = season)

p2 <- ggplot(p2_dat, aes(y = factor(season, levels = 18:1))) +
  geom_segment(aes(x = last, xend = first, yend = factor(season, levels = 18:1)),
               colour = "grey82", linewidth = 1.2) +
  geom_point(aes(x = last, colour = "Least-watched episode"), size = 3) +
  geom_point(aes(x = first, colour = "Most-watched episode"), size = 3) +
  scale_colour_manual(values = c(`Least-watched episode` = glow,
                                 `Most-watched episode` = idol), name = NULL) +
  scale_x_continuous(labels = label_number(suffix = "M")) +
  labs(
    title    = "Best and worst night of every season",
    subtitle = "Range of US viewers within each season",
    x = "Viewers", y = "Season", caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.8, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: the songbook ----------------------------------------------------
p3_dat <- songs |>
  count(artist, sort = TRUE) |>
  slice_head(n = 22) |>
  mutate(artist = fct_reorder(artist, n))

p3 <- ggplot(p3_dat, aes(n, artist, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#F8C8DC", idol, "#4A0D67"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The artists Idol contestants cover most",
    subtitle = "Performances across 2,429 songs and eighteen seasons",
    x = "Performances", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: who survives ------------------------------------------------------
p4_dat <- eliminations |>
  filter(!is.na(gender), !is.na(place)) |>
  mutate(best = as.numeric(str_extract(place, "^\\d+"))) |>
  filter(!is.na(best))

p4 <- ggplot(p4_dat, aes(factor(season), best, colour = gender)) +
  geom_jitter(width = 0.22, height = 0, size = 1.9, alpha = 0.7) +
  stat_summary(fun = median, geom = "crossbar", width = 0.55, linewidth = 0.35,
               position = position_dodge(width = 0.6)) +
  scale_colour_manual(values = c(Female = idol, Male = fox), name = NULL) +
  scale_y_reverse(breaks = c(1, 5, 10, 20, 30, 40, 50)) +
  labs(
    title    = "How far contestants get, by season",
    subtitle = "Best recorded finishing place; bars mark the median for each group",
    x = "Season", y = "Finishing place (1 = winner)", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: the audition trail -----------------------------------------------
p5_dat <- auditions |>
  filter(!is.na(tickets_to_hollywood)) |>
  mutate(city = str_remove(audition_city, ",.*$"))

p5_lab <- slice_max(p5_dat, tickets_to_hollywood, n = 8, with_ties = FALSE)

p5 <- ggplot(p5_dat, aes(season, tickets_to_hollywood)) +
  geom_jitter(aes(colour = tickets_to_hollywood), width = 0.18, size = 3,
              alpha = 0.85) +
  geom_text_repel(data = p5_lab, aes(label = city), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 5,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "magma", direction = -1, end = 0.9,
                         guide = cbar("Golden tickets handed out")) +
  scale_x_continuous(breaks = 1:18) +
  labs(
    title    = "Golden tickets, city by city",
    subtitle = "Contestants sent to Hollywood from each audition stop",
    x = "Season", y = "Tickets to Hollywood", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.4, height = 5.8, dpi = 300, bg = "white")
