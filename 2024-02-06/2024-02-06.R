# TidyTuesday 2024-02-06 -- World Heritage Sites
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-02-06
# A deliberately tiny table: UNESCO World Heritage sites in Norway, Denmark
# and Sweden in 2004 and 2022.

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

src <- "Source: TidyTuesday 2024-02-06 - UNESCO World Heritage sites (via 1 dataset, 100 visualizations)"
npal <- c(Norway = "#BA0C2F", Denmark = "#C8102E", Sweden = "#006AA7")
npal <- c(Norway = "#00205B", Denmark = "#C8102E", Sweden = "#FECC02")

heritage <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-02-06/heritage.csv",
  show_col_types = FALSE
)

long <- heritage |>
  pivot_longer(-country, names_to = "year", values_to = "sites") |>
  mutate(year = as.integer(year))

# ---- Plot 1: eighteen years, three countries ---------------------------------
p1 <- ggplot(long, aes(year, sites, colour = country, group = country)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 4.5) +
  geom_text(aes(label = sites), colour = "white", size = 2.9, fontface = "bold") +
  geom_text_repel(data = filter(long, year == 2022), aes(label = country),
                  nudge_x = 1.6, hjust = 0, direction = "y", size = 4,
                  segment.colour = NA, seed = 2) +
  scale_colour_manual(values = npal, guide = "none") +
  scale_x_continuous(breaks = c(2004, 2022), limits = c(2001, 2027)) +
  scale_y_continuous(limits = c(0, 17), breaks = seq(0, 16, 4)) +
  labs(
    title    = "Scandinavia's World Heritage list, 2004 and 2022",
    subtitle = "Number of inscribed UNESCO sites",
    x = NULL, y = "World Heritage sites", caption = src
  )

ggsave("plot1.png", p1, width = 8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: one square per site ---------------------------------------------
waffle <- long |>
  uncount(sites) |>
  mutate(i = row_number() - 1, .by = c(country, year)) |>
  mutate(col = i %% 4, row = i %/% 4)

p2 <- ggplot(waffle, aes(col, row, fill = country)) +
  geom_tile(colour = "white", linewidth = 1.6, width = 0.92, height = 0.92) +
  facet_grid(rows = vars(year), cols = vars(country), switch = "y") +
  scale_fill_manual(values = npal, guide = "none") +
  coord_equal() +
  labs(
    title    = "One square, one heritage site",
    subtitle = "Four squares to a row; each square is one inscribed site",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), strip.placement = "outside",
        panel.spacing = unit(1.1, "lines"))

ggsave("plot2.png", p2, width = 8.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: growth, absolute and relative -----------------------------------
p3_dat <- heritage |>
  rename(y2004 = `2004`, y2022 = `2022`) |>
  mutate(added = y2022 - y2004,
         growth = y2022 / y2004 - 1,
         country = fct_reorder(country, added))

p3 <- ggplot(p3_dat, aes(added, country, fill = country)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = paste0("+", added, "  (", percent(growth, accuracy = 1), ")")),
            hjust = -0.12, size = 3.9, colour = "grey25") +
  scale_fill_manual(values = npal, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.35)), breaks = pretty_breaks(5)) +
  labs(
    title    = "Sites added between 2004 and 2022",
    subtitle = "Absolute gain, with the percentage increase in brackets",
    x = "Sites added", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.4, height = 4.4, dpi = 300, bg = "white")

# ---- Plot 4: who holds the Scandinavian share --------------------------------
p4_dat <- long |>
  mutate(share = sites / sum(sites), .by = year)

p4 <- ggplot(p4_dat, aes(factor(year), share, fill = country)) +
  geom_col(width = 0.6, colour = "white", linewidth = 1) +
  geom_text(aes(label = percent(share, accuracy = 1)),
            position = position_stack(vjust = 0.5), colour = "white",
            fontface = "bold", size = 4) +
  scale_fill_manual(values = npal, name = NULL) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Sweden's shrinking slice",
    subtitle = "Each country's share of all Scandinavian World Heritage sites",
    x = NULL, y = "Share of the three-country total", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 7.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: a slope of ranks and counts -------------------------------------
p5_dat <- long |>
  mutate(lab = paste0(country, ": ", sites))

p5 <- ggplot(p5_dat, aes(factor(year), sites, group = country, colour = country)) +
  geom_segment(data = tibble(y = seq(0, 16, 4)), aes(x = 1, xend = 2, y = y, yend = y),
               inherit.aes = FALSE, colour = "grey92", linewidth = 0.4) +
  geom_line(linewidth = 1.6, lineend = "round") +
  geom_point(size = 5) +
  geom_text_repel(aes(label = lab), size = 3.6, direction = "y",
                  nudge_x = ifelse(p5_dat$year == 2004, -0.14, 0.14),
                  hjust = ifelse(p5_dat$year == 2004, 1, 0),
                  segment.colour = NA, seed = 6) +
  scale_colour_manual(values = npal, guide = "none") +
  scale_x_discrete(expand = expansion(c(0.45, 0.45))) +
  scale_y_continuous(limits = c(0, 17)) +
  labs(
    title    = "Denmark doubles its list",
    subtitle = "World Heritage sites in 2004 and 2022",
    x = NULL, y = "World Heritage sites", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 7.6, height = 5.8, dpi = 300, bg = "white")
