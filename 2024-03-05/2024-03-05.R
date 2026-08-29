# TidyTuesday 2024-03-05 -- Trash Wheel Collection Data
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-03-05
# 993 dumpster loads hauled out of Baltimore's harbour by four Trash Wheels.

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

src <- "Source: TidyTuesday 2024-03-05 - Mr. Trash Wheel Baltimore Healthy Harbor"
wpal <- c(`Mister Trash Wheel` = "#1B7A8C", `Professor Trash Wheel` = "#E4572E",
          `Captain Trash Wheel` = "#F3A712", `Gwynnda Trash Wheel` = "#7B4B94")

tw <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-03-05/trashwheel.csv",
  show_col_types = FALSE
) |>
  mutate(date = mdy(Date),
         Name = factor(Name, names(wpal))) |>
  filter(!is.na(date))

# ---- Plot 1: the running total ------------------------------------------------
p1 <- tw |>
  arrange(date) |>
  mutate(cum = cumsum(Weight), .by = Name) |>
  ggplot(aes(date, cum, colour = Name)) +
  geom_step(linewidth = 1.1) +
  scale_colour_manual(values = wpal, name = NULL) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(labels = label_number(suffix = " t"),
                     expand = expansion(c(0, 0.05))) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Tonnes of rubbish pulled from Baltimore harbour",
    subtitle = "Cumulative weight hauled by each Trash Wheel",
    x = NULL, y = "Cumulative weight collected", caption = src
  )

ggsave("plot1.png", p1, width = 9, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: rubbish has a season --------------------------------------------
p2 <- tw |>
  mutate(month = month(date, label = TRUE)) |>
  ggplot(aes(month, Weight, fill = month)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.7, linewidth = 0.35, colour = "grey30") +
  geom_jitter(width = 0.16, size = 0.9, alpha = 0.3, colour = "grey25") +
  scale_fill_viridis_d(option = "viridis", guide = "none") +
  labs(
    title    = "How heavy is one dumpster load?",
    subtitle = "Weight of every individual load, by month of collection",
    x = NULL, y = "Weight of one load (tonnes)", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: what is actually in there ---------------------------------------
items <- c(PlasticBottles = "Plastic bottles", Polystyrene = "Polystyrene",
           CigaretteButts = "Cigarette butts", GlassBottles = "Glass bottles",
           PlasticBags = "Plastic bags", Wrappers = "Wrappers",
           SportsBalls = "Sports balls")

p3_dat <- tw |>
  select(Name, all_of(names(items))) |>
  pivot_longer(-Name, names_to = "item", values_to = "n") |>
  summarise(n = sum(n, na.rm = TRUE), .by = c(Name, item)) |>
  mutate(share = n / sum(n), .by = Name) |>
  mutate(item = fct_reorder(items[item], n, sum))

p3 <- ggplot(p3_dat, aes(share, Name, fill = item)) +
  geom_col(width = 0.66, colour = "white", linewidth = 0.3) +
  scale_fill_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Cigarette butts dominate every wheel's haul",
    subtitle = "Share of all counted items, by category and by wheel",
    x = "Share of items counted", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 9.6, height = 5, dpi = 300, bg = "white")

# ---- Plot 4: ten years, month by month ---------------------------------------
p4_dat <- tw |>
  mutate(month = month(date, label = TRUE)) |>
  summarise(t = sum(Weight), .by = c(Year, month)) |>
  complete(Year = full_seq(tw$Year, 1), month, fill = list(t = 0))

p4 <- ggplot(p4_dat, aes(factor(Year), fct_rev(month), fill = t)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_viridis_c(option = "mako", direction = -1,
                       labels = label_number(suffix = " t"),
                       guide = cbar("Weight collected that month")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "The harbour clean-up calendar",
    subtitle = "Total tonnage across all wheels, by month and year",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 8.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: rubbish into electricity -----------------------------------------
p5 <- tw |>
  filter(HomesPowered > 0) |>
  ggplot(aes(Weight, HomesPowered)) +
  geom_point(aes(colour = Name), alpha = 0.65, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey25", linewidth = 0.9,
              fill = "grey85") +
  scale_colour_manual(values = wpal, name = NULL) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "A dumpster of trash is a day of electricity",
    subtitle = "Homes powered for a day by incinerating each load, against the load's weight",
    x = "Weight of the load (tonnes)", y = "Homes powered for a day", caption = src
  )

ggsave("plot5.png", p5, width = 8.8, height = 5.6, dpi = 300, bg = "white")
