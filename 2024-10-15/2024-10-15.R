# TidyTuesday 2024-10-15 -- Southern Resident Killer Whale Encounters
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-10-15
# 775 encounters logged by the Center for Whale Research, 2017-2024.

library(tidyverse)
library(scales)
library(maps)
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

src  <- "Source: TidyTuesday 2024-10-15 - Center for Whale Research (via Jadey Ryan)"
deep <- "#0B2545"; wave <- "#134074"; foam <- "#8DA9C4"; kelp <- "#3E7C59"

orcas <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-10-15/orcas.csv",
  show_col_types = FALSE
) |>
  mutate(mins = as.numeric(str_extract(duration, "^-?\\d+")) / 60,
         pod  = case_when(
           str_detect(pods_or_ecotype, regex("transient|bigg", ignore_case = TRUE)) ~ "Bigg's / transient",
           str_detect(pods_or_ecotype, "J") & str_detect(pods_or_ecotype, "K|L") ~ "Two or three pods",
           str_detect(pods_or_ecotype, "^J") ~ "J pod",
           str_detect(pods_or_ecotype, "^K") ~ "K pod",
           str_detect(pods_or_ecotype, "^L") ~ "L pod",
           TRUE ~ "Other / unclear"))

ppal <- c(`J pod` = "#134074", `K pod` = "#3E7C59", `L pod` = "#C1666B",
          `Two or three pods` = "#8367C7", `Bigg's / transient` = "#E9A03C",
          `Other / unclear` = "grey70")

# ---- Plot 1: where the whales were met ---------------------------------------
coast <- map_data("world", region = c("USA", "Canada")) |>
  filter(long > -128, long < -120, lat > 46.5, lat < 51)

p1 <- ggplot() +
  geom_polygon(data = coast, aes(long, lat, group = group), fill = "grey92",
               colour = "white", linewidth = 0.3) +
  geom_segment(data = filter(orcas, !is.na(begin_longitude), !is.na(end_longitude)),
               aes(begin_longitude, begin_latitude, xend = end_longitude,
                   yend = end_latitude, colour = pod), linewidth = 0.5, alpha = 0.6) +
  geom_point(data = filter(orcas, !is.na(begin_longitude)),
             aes(begin_longitude, begin_latitude, colour = pod), size = 1.1,
             alpha = 0.8) +
  coord_map("albers", lat0 = 47, lat1 = 50, xlim = c(-125.8, -122.1),
            ylim = c(47.7, 50.2)) +
  scale_colour_manual(values = ppal, name = NULL) +
  guides(colour = guide_legend(nrow = 3, override.aes = list(size = 3, alpha = 1))) +
  labs(
    title    = "Eight years of orca encounters",
    subtitle = "Salish Sea; each line runs from the start of an encounter to its end",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 7.6, height = 9.4, dpi = 300, bg = "white")

# ---- Plot 2: the season of the whale ------------------------------------------
p2_dat <- orcas |>
  filter(!is.na(date)) |>
  mutate(month = month(date, label = TRUE), yr = year(date)) |>
  count(yr, month) |>
  complete(yr = full_seq(na.omit(year(orcas$date)), 1), month, fill = list(n = 0))

p2 <- ggplot(p2_dat, aes(month, factor(yr), fill = n)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_gradientn(colours = c("#EEF3F8", foam, wave, deep),
                       guide = cbar("Encounters that month")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0)) +
  labs(
    title    = "When the research boat finds whales",
    subtitle = "Encounters per month, 2017 to 2024",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9, height = 4.8, dpi = 300, bg = "white")

# ---- Plot 3: how long an encounter lasts --------------------------------------
p3_dat <- orcas |> filter(!is.na(mins), mins > 0, mins < 600)

p3 <- ggplot(p3_dat, aes(mins, fct_reorder(pod, mins, median), fill = pod)) +
  geom_boxplot(width = 0.55, outlier.shape = NA, alpha = 0.6, linewidth = 0.4,
               colour = "grey30") +
  geom_jitter(height = 0.14, size = 1.1, alpha = 0.4, colour = "grey25") +
  scale_fill_manual(values = ppal, guide = "none") +
  scale_x_continuous(breaks = seq(0, 600, 100)) +
  labs(
    title    = "How long the team stays with the whales",
    subtitle = "Encounter duration in minutes, by pod or ecotype",
    x = "Minutes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 4: the shifting mix of pods -----------------------------------------
p4 <- orcas |>
  filter(!is.na(year)) |>
  count(year, pod) |>
  mutate(share = n / sum(n), .by = year) |>
  ggplot(aes(year, share, fill = pod)) +
  geom_area(colour = "white", linewidth = 0.25) +
  scale_fill_manual(values = ppal, name = NULL) +
  scale_x_continuous(breaks = 2017:2024, expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Bigg's whales take over the log book",
    subtitle = "Share of each year's encounters by pod or ecotype",
    x = NULL, y = "Share of encounters", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the boats and the people -----------------------------------------
p5_dat <- orcas |>
  filter(!is.na(vessel)) |>
  count(vessel) |>
  slice_max(n, n = 14, with_ties = FALSE) |>
  mutate(vessel = fct_reorder(vessel, n))

p5 <- ggplot(p5_dat, aes(n, vessel)) +
  geom_segment(aes(x = 0, xend = n, yend = vessel), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.8) +
  scale_colour_gradient(low = foam, high = deep, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The boats that did the looking",
    subtitle = "Encounters logged from each research vessel",
    x = "Encounters", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.4, height = 5.4, dpi = 300, bg = "white")
