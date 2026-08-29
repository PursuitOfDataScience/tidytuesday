# TidyTuesday 2026-03-17 -- Norwegian Salmon Farming Losses
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-03-17
# Monthly fish losses and mortality rates in Norwegian aquaculture, 2020-2025.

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

src  <- "Source: TidyTuesday 2026-03-17 - Norwegian Directorate of Fisheries"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-03-17/"
sea <- "#1B7A8C"; fish <- "#E76F51"; kelp <- "#4F772D"; ice <- "#A8C6E8"
spal <- c(salmon = "#E76F51", rainbowtrout = "#1B7A8C")
slab <- c(salmon = "Atlantic salmon", rainbowtrout = "Rainbow trout")

losses <- read_csv(paste0(base, "monthly_losses_data.csv"),    show_col_types = FALSE)
mort   <- read_csv(paste0(base, "monthly_mortality_data.csv"), show_col_types = FALSE)

# ---- Plot 1: the national loss curve ------------------------------------------------
p1 <- losses |>
  filter(geo_group == "country") |>
  select(species, date, dead, discarded, escaped, other) |>
  pivot_longer(-c(species, date), names_to = "cause", values_to = "fish") |>
  mutate(cause = factor(cause, c("dead", "discarded", "other", "escaped"),
                        c("Dead", "Discarded", "Other", "Escaped"))) |>
  ggplot(aes(date, fish, fill = cause)) +
  geom_area(colour = "white", linewidth = 0.2) +
  facet_wrap(~slab[species], ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c(Dead = fish, Discarded = sea, Other = kelp,
                               Escaped = "#E9C46A"), name = NULL) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Fish lost from Norwegian farms each month",
    subtitle = "National totals by cause of loss",
    x = NULL, y = "Fish lost", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 2: the seasonal pattern -----------------------------------------------------
p2_dat <- losses |>
  filter(geo_group == "country") |>
  mutate(month = month(date, label = TRUE), year = year(date))

p2 <- ggplot(p2_dat, aes(month, losses, colour = factor(year), group = year)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.5) +
  facet_wrap(~slab[species], ncol = 1, scales = "free_y") +
  scale_colour_viridis_d(option = "mako", direction = -1, end = 0.9,
                         name = NULL) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Losses peak in the autumn",
    subtitle = "Monthly national losses by year",
    x = NULL, y = "Fish lost", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: mortality rate by region ---------------------------------------------------
p3_dat <- mort |>
  filter(geo_group == "area") |>
  mutate(region = fct_reorder(region, median, .fun = stats::median))

p3 <- ggplot(p3_dat, aes(median, region, fill = species)) +
  geom_boxplot(width = 0.62, outlier.shape = NA, alpha = 0.6, linewidth = 0.35,
               colour = "grey30", position = position_dodge(width = 0.72)) +
  scale_fill_manual(values = spal, labels = slab, name = NULL) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "Monthly mortality rate by production area",
    subtitle = "Median monthly mortality reported in each area",
    x = "Monthly mortality rate", y = "Production area", caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.2, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the national mortality band -------------------------------------------------
p4 <- mort |>
  filter(geo_group == "country") |>
  ggplot(aes(date, median, colour = species, fill = species)) +
  geom_ribbon(aes(ymin = q1, ymax = q3), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1.1) +
  scale_colour_manual(values = spal, labels = slab, name = NULL) +
  scale_fill_manual(values = spal, guide = "none") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "National monthly mortality",
    subtitle = "Median with the interquartile band across farms",
    x = NULL, y = "Monthly mortality rate", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: where the losses are concentrated --------------------------------------------
p5_dat <- losses |>
  filter(geo_group == "county") |>
  summarise(losses = sum(losses), .by = c(region, species)) |>
  mutate(total = sum(losses), .by = region) |>
  mutate(region = fct_reorder(region, total))

p5 <- ggplot(p5_dat, aes(losses, region, fill = species)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = spal, labels = slab, name = NULL) +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Total losses by county, 2020-2025",
    subtitle = "Fish lost across the whole period",
    x = "Fish lost", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.2, height = 5.6, dpi = 300, bg = "white")
