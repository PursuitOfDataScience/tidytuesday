# TidyTuesday 2024-04-23 -- Objects Launched into Space
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-04-23
# Our World in Data / UN Office for Outer Space Affairs, annual launches 1957-2023.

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
src   <- "Source: TidyTuesday 2024-04-23 - Our World in Data / UN Office for Outer Space Affairs"
night <- "#14161C"

space <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-04-23/outer_space_objects.csv",
  show_col_types = FALSE
)

world     <- space |> filter(Entity == "World")
countries <- space |> filter(Entity != "World", !is.na(Code))

cpal <- c(`United States` = "#F7B32B", China = "#E4572E", Russia = "#5AAA95",
          `United Kingdom` = "#8367C7", Japan = "#4EA5D9", France = "#D183C9",
          India = "#9DBF9E", `Everyone else` = "grey55")

# ---- Plot 1: the satellite boom ----------------------------------------------
p1 <- ggplot(world, aes(Year, num_objects)) +
  geom_area(fill = "#F7B32B", alpha = 0.16) +
  geom_line(colour = "#F7B32B", linewidth = 1.2) +
  scale_x_continuous(breaks = seq(1960, 2020, 10), expand = c(0, 0)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Objects launched into space each year",
    subtitle = "Satellites, probes, landers and crewed spacecraft registered worldwide",
    x = NULL, y = "Objects launched", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot1.png", p1, width = 9, height = 5.4, dpi = 300, bg = night)

# ---- Plot 2: who is doing the launching --------------------------------------
p2_dat <- countries |>
  mutate(who = if_else(Entity %in% names(cpal), Entity, "Everyone else")) |>
  summarise(n = sum(num_objects), .by = c(Year, who)) |>
  mutate(share = n / sum(n), .by = Year) |>
  mutate(who = factor(who, names(cpal)))

p2 <- ggplot(p2_dat, aes(Year, share, fill = who)) +
  geom_area(colour = night, linewidth = 0.2) +
  scale_fill_manual(values = cpal, name = NULL) +
  scale_x_continuous(breaks = seq(1960, 2020, 10), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Whose objects are up there",
    subtitle = "Share of each year's launches by launching state",
    x = NULL, y = "Share of the year's objects", caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot2.png", p2, width = 9.6, height = 5.6, dpi = 300, bg = night)

# ---- Plot 3: the all-time table ----------------------------------------------
p3_dat <- countries |>
  summarise(total = sum(num_objects), first = min(Year), .by = Entity) |>
  slice_max(total, n = 22, with_ties = FALSE) |>
  mutate(Entity = fct_reorder(Entity, total))

p3 <- ggplot(p3_dat, aes(total, Entity)) +
  geom_segment(aes(x = 1, xend = total, yend = Entity), colour = "grey32",
               linewidth = 0.9) +
  geom_point(aes(colour = first), size = 4.2) +
  scale_colour_viridis_c(option = "plasma", direction = -1,
                         guide = cbar("Year of first launch")) +
  scale_x_log10(labels = comma) +
  labs(
    title    = "Everything each country has ever launched",
    subtitle = "Cumulative objects registered, 1957-2023, log scale",
    x = "Objects launched (all years)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot3.png", p3, width = 9, height = 6.8, dpi = 300, bg = night)

# ---- Plot 4: the space age, decade by decade ---------------------------------
p4_dat <- countries |>
  mutate(decade = 10 * (Year %/% 10)) |>
  summarise(n = sum(num_objects), .by = c(Entity, decade)) |>
  mutate(total = sum(n), .by = Entity) |>
  filter(Entity %in% head(unique(Entity[order(-total)]), 18))

p4 <- ggplot(p4_dat, aes(factor(decade), fct_reorder(Entity, total), fill = n)) +
  geom_tile(colour = night, linewidth = 0.7) +
  scale_fill_viridis_c(option = "inferno", trans = "log10", labels = comma,
                       guide = cbar("Objects launched in the decade")) +
  scale_x_discrete(expand = c(0, 0), labels = function(x) paste0(x, "s")) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Seven decades of launches",
    subtitle = "Objects registered per decade by the 18 most active states",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot4.png", p4, width = 9, height = 6.4, dpi = 300, bg = night)

# ---- Plot 5: everything ever launched, running total -------------------------
p5_dat <- world |> arrange(Year) |> mutate(cum = cumsum(num_objects))
p5_lab <- p5_dat |> filter(Year %in% c(1969, 1990, 2010, 2019, 2023))

p5 <- ggplot(p5_dat, aes(Year, cum)) +
  geom_area(fill = "#4EA5D9", alpha = 0.18) +
  geom_line(colour = "#4EA5D9", linewidth = 1.2) +
  geom_point(data = p5_lab, colour = "#F7B32B", size = 2.8) +
  geom_text_repel(data = p5_lab, aes(label = paste0(Year, ": ", comma(cum))),
                  size = 3.2, colour = "grey85", bg.color = night, bg.r = 0.14,
                  nudge_x = -6, nudge_y = 2200, seed = 3, segment.colour = "grey45") +
  scale_x_continuous(breaks = seq(1960, 2020, 10)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Everything humanity has put into orbit",
    subtitle = "Running total of registered objects since 1957",
    x = NULL, y = "Objects launched to date", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot5.png", p5, width = 9, height = 5.6, dpi = 300, bg = night)
