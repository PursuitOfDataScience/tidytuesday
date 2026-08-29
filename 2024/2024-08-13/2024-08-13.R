# TidyTuesday 2024-08-13 -- World's Fairs
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-08-13
# 70 BIE-recognised expositions, 1851-2021.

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

src <- "Source: TidyTuesday 2024-08-13 - Wikipedia, List of world expositions"
brass <- "#B08968"; iron <- "#354F52"; glass <- "#84A98C"; velvet <- "#6D2E46"
kpal <- c(`World Expo` = "#6D2E46", `Specialised Expo` = "#84A98C")

fairs <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-08-13/worlds_fairs.csv",
  show_col_types = FALSE
) |>
  mutate(months = (end_year * 12 + end_month) - (start_year * 12 + start_month),
         label = paste0(city, " ", start_year))

# ---- Plot 1: 170 years of expositions ----------------------------------------
p1_lab <- bind_rows(slice_max(fairs, visitors, n = 7, with_ties = FALSE),
                    slice_min(filter(fairs, !is.na(visitors)), visitors, n = 3,
                              with_ties = FALSE))

p1 <- fairs |>
  filter(!is.na(visitors)) |>
  ggplot(aes(start_year, visitors)) +
  geom_segment(aes(xend = start_year, yend = 0), colour = "grey85", linewidth = 0.5) +
  geom_point(aes(colour = category, size = attending_countries), alpha = 0.9) +
  geom_text_repel(data = p1_lab, aes(label = label), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_manual(values = kpal, name = NULL) +
  scale_size_area(max_size = 8, name = "Countries attending") +
  scale_x_continuous(breaks = seq(1850, 2020, 20)) +
  scale_y_continuous(labels = label_number(suffix = "M"),
                     expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Every world's fair, and how many came",
    subtitle = "Visitors in millions, 1851-2021",
    x = NULL, y = "Visitors", caption = src
  )

ggsave("plot1.png", p1, width = 9.8, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: the host nations ------------------------------------------------
p2_dat <- fairs |>
  count(country, category) |>
  mutate(total = sum(n), .by = country) |>
  mutate(country = fct_reorder(country, total))

p2 <- ggplot(p2_dat, aes(n, country, fill = category)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = kpal, name = NULL) +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Who hosts a world's fair",
    subtitle = "Expositions held in each country",
    x = "Expositions hosted", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: money in, people out ---------------------------------------------
p3_dat <- fairs |> filter(!is.na(cost), !is.na(visitors))

p3 <- ggplot(p3_dat, aes(cost, visitors)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = iron, fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = start_year, size = area), alpha = 0.9) +
  geom_text_repel(aes(label = label), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 5,
                  seed = 4, max.overlaps = 14, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "cividis", guide = cbar("Year of the fair")) +
  scale_size_area(max_size = 8, name = "Site area (hectares)") +
  scale_x_log10(labels = label_dollar(suffix = "M")) +
  scale_y_continuous(labels = label_number(suffix = "M")) +
  labs(
    title    = "Cost against attendance",
    subtitle = "Reported cost (millions of US dollars, log scale) and visitors",
    x = "Cost", y = "Visitors", caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: how long a fair runs ---------------------------------------------
p4_dat <- fairs |>
  filter(months > 0, months < 30) |>
  mutate(era = cut(start_year, breaks = c(1850, 1900, 1940, 1980, 2025),
                   labels = c("1851-1900", "1901-1940", "1941-1980", "1981-2021")))

p4 <- ggplot(p4_dat, aes(factor(months), fill = era)) +
  geom_bar(width = 0.78) +
  scale_fill_manual(values = c("#6D2E46", "#B08968", "#84A98C", "#354F52"),
                    name = NULL) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "A world's fair lasts about six months",
    subtitle = "Length of each exposition in whole months",
    x = "Months open", y = "Expositions", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 8.8, height = 5, dpi = 300, bg = "white")

# ---- Plot 5: the calendar of expositions -------------------------------------
p5 <- fairs |>
  count(start_month, category) |>
  complete(start_month = 1:12, category, fill = list(n = 0)) |>
  mutate(mlab = month(start_month, label = TRUE)) |>
  ggplot(aes(mlab, n, fill = category)) +
  geom_col(width = 1, colour = "white", linewidth = 0.4) +
  coord_polar(start = -pi / 12) +
  scale_fill_manual(values = kpal, name = NULL) +
  labs(
    title    = "Fairs open in spring",
    subtitle = "Opening month of every exposition",
    x = NULL, y = "Expositions", caption = src
  ) +
  theme_tt() +
  theme(axis.text.y = element_text(size = rel(0.7), colour = "grey55"))

ggsave("plot5.png", p5, width = 7.6, height = 7.4, dpi = 300, bg = "white")
