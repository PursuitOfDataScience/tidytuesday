# TidyTuesday 2024-12-31 -- James Beard Awards
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-12-31
# Five decades of James Beard Foundation award nominees and winners.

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

src  <- "Source: TidyTuesday 2024-12-31 - James Beard Foundation awards"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-12-31/"
copper <- "#B87333"; slate <- "#33415C"; sage <- "#5B8266"; wine <- "#7B2D26"

book    <- read_csv(paste0(base, "book.csv"),                show_col_types = FALSE)
media   <- read_csv(paste0(base, "broadcast_media.csv"),     show_col_types = FALSE)
journal <- read_csv(paste0(base, "journalism.csv"),          show_col_types = FALSE)
lead    <- read_csv(paste0(base, "leadership.csv"),          show_col_types = FALSE)
rest    <- read_csv(paste0(base, "restaurant_and_chef.csv"), show_col_types = FALSE)

apal <- c(Book = copper, `Broadcast media` = slate, Journalism = sage,
          Leadership = "#E9A03C", `Restaurant and chef` = wine)

all_awards <- bind_rows(
  transmute(book,    year, rank, area = "Book"),
  transmute(media,   year, rank, area = "Broadcast media"),
  transmute(journal, year, rank, area = "Journalism"),
  transmute(lead,    year, rank, area = "Leadership"),
  transmute(rest,    year, rank, area = "Restaurant and chef")
) |>
  mutate(area = factor(area, names(apal)))

# ---- Plot 1: the awards grow --------------------------------------------------
p1 <- all_awards |>
  count(year, area) |>
  ggplot(aes(year, n, fill = area)) +
  geom_area(colour = "white", linewidth = 0.25) +
  scale_fill_manual(values = apal, name = NULL) +
  scale_x_continuous(breaks = seq(1970, 2020, 10), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Fifty years of James Beard awards",
    subtitle = "Nominees, semifinalists and winners recorded each year",
    x = NULL, y = "Entries", caption = src
  )

ggsave("plot1.png", p1, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: the cities that cook ----------------------------------------------
p2_dat <- rest |>
  filter(!is.na(city)) |>
  count(city, rank) |>
  mutate(total = sum(n), .by = city) |>
  filter(city %in% head(unique(city[order(-total)]), 20)) |>
  mutate(city = fct_reorder(str_trunc(city, 30), total),
         rank = factor(rank, c("Winner", "Nominee", "Semifinalist")))

p2 <- ggplot(p2_dat, aes(n, city, fill = rank)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Winner = wine, Nominee = copper,
                               Semifinalist = "grey72"), name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Where the restaurant nominations go",
    subtitle = "Restaurant and chef entries by city",
    x = "Entries", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.2, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: the most-decorated names ------------------------------------------
p3_dat <- all_awards |>
  bind_cols(name = c(book$name, media$name, journal$name, lead$name, rest$name)) |>
  filter(!is.na(name)) |>
  summarise(wins = sum(rank == "Winner", na.rm = TRUE), entries = n(),
            .by = c(name, area)) |>
  summarise(wins = sum(wins), entries = sum(entries),
            area = area[which.max(entries)], .by = name) |>
  slice_max(entries, n = 24, with_ties = FALSE) |>
  mutate(name = fct_reorder(str_trunc(name, 28), entries))

p3 <- ggplot(p3_dat, aes(entries, name)) +
  geom_segment(aes(x = 0, xend = entries, yend = name), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = area, size = wins)) +
  scale_colour_manual(values = apal, name = NULL) +
  scale_size_area(max_size = 7, name = "Wins") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "The names that keep appearing",
    subtitle = "Total entries across all award programmes",
    x = "Entries", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: the odds of winning ------------------------------------------------
p4_dat <- all_awards |>
  filter(!is.na(rank)) |>
  count(year, area, rank) |>
  mutate(share = n / sum(n), .by = c(year, area)) |>
  filter(rank == "Winner")

p4 <- ggplot(p4_dat, aes(year, share, colour = area)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.5) +
  facet_wrap(~area, ncol = 2) +
  scale_colour_manual(values = apal, guide = "none") +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  labs(
    title    = "What share of entries actually win",
    subtitle = "Winners as a share of all recorded entries in each programme",
    x = NULL, y = "Share of entries that won", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: who broadcasts the food -------------------------------------------
p5_dat <- media |>
  filter(!is.na(affiliation)) |>
  count(affiliation) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(affiliation = fct_reorder(str_trunc(affiliation, 30), n))

p5 <- ggplot(p5_dat, aes(n, affiliation, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#B7C2D8", slate, "#151E33"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The networks behind the nominations",
    subtitle = "Broadcast-media entries by affiliation",
    x = "Entries", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 6.2, dpi = 300, bg = "white")
