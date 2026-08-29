# TidyTuesday 2024-07-02 -- TidyTuesday's Own Datasets
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-07-02
# Metadata on 324 TidyTuesday weeks, 644 files and 7,897 variables.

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

src  <- "Source: TidyTuesday 2024-07-02 - {ttmeta}, TidyTuesday's own metadata"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-07-02/"
tt1 <- "#4E598C"; tt2 <- "#F9C22E"; tt3 <- "#E36414"; tt4 <- "#53917E"

datasets  <- read_csv(paste0(base, "tt_datasets.csv"),  show_col_types = FALSE)
summary_  <- read_csv(paste0(base, "tt_summary.csv"),   show_col_types = FALSE)
urls      <- read_csv(paste0(base, "tt_urls.csv"),      show_col_types = FALSE)
variables <- read_csv(paste0(base, "tt_variables.csv"), show_col_types = FALSE)

# ---- Plot 1: six years of Tuesdays -------------------------------------------
p1_dat <- datasets |>
  count(year, week) |>
  complete(year = 2018:2024, week = 1:52, fill = list(n = 0))

p1 <- ggplot(p1_dat, aes(week, factor(year), fill = factor(n))) +
  geom_tile(colour = "white", linewidth = 0.6) +
  scale_fill_manual(values = c(`0` = "grey93", `1` = "#BFCBE8", `2` = tt1,
                               `3` = "#33406B", `4` = "#232C4A", `5` = "#141A2C",
                               `6` = "#0A0D16", `7` = "#050710"),
                    name = "Files released that week") +
  scale_x_continuous(breaks = seq(1, 52, 5), expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Every TidyTuesday week since 2018",
    subtitle = "Number of data files released in each ISO week",
    x = "Week of the year", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot1.png", p1, width = 10, height = 4.6, dpi = 300, bg = "white")

# ---- Plot 2: the shape of a TidyTuesday dataset ------------------------------
p2_lab <- bind_rows(slice_max(datasets, observations, n = 6, with_ties = FALSE),
                    slice_max(datasets, variables, n = 5, with_ties = FALSE))

p2 <- ggplot(datasets, aes(observations, variables)) +
  geom_point(aes(colour = factor(year)), size = 2, alpha = 0.7) +
  geom_text_repel(data = p2_lab, aes(label = dataset_name), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, max.overlaps = Inf, seed = 3,
                  segment.colour = "grey65") +
  scale_x_log10(labels = comma) +
  scale_y_log10() +
  scale_colour_viridis_d(option = "turbo", end = 0.9, name = NULL) +
  guides(colour = guide_legend(nrow = 1, override.aes = list(size = 3))) +
  labs(
    title    = "Rows against columns, dataset by dataset",
    subtitle = "Every file TidyTuesday has published, on log scales",
    x = "Observations", y = "Variables", caption = src
  )

ggsave("plot2.png", p2, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: where the data comes from ---------------------------------------
p3_dat <- urls |>
  filter(type == "source") |>
  count(domain) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(domain = fct_reorder(domain, n))

p3 <- ggplot(p3_dat, aes(n, domain)) +
  geom_segment(aes(x = 0, xend = n, yend = domain), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradient(low = "#B9C4E0", high = tt1, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The domains TidyTuesday pulls from",
    subtitle = "Source links by domain across 324 weeks",
    x = "Source links", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: what a TidyTuesday column looks like ----------------------------
p4 <- variables |>
  count(year, class) |>
  mutate(share = n / sum(n), .by = year) |>
  mutate(class = fct_reorder(class, n, sum)) |>
  ggplot(aes(factor(year), share, fill = class)) +
  geom_col(width = 0.72, colour = "white", linewidth = 0.3) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.92, name = NULL) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The column types of TidyTuesday",
    subtitle = "Share of variables in each class, by year",
    x = NULL, y = "Share of variables", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the column names that keep coming back --------------------------
p5_dat <- variables |>
  mutate(v = str_to_lower(variable)) |>
  count(v) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(v = fct_reorder(v, n))

p5 <- ggplot(p5_dat, aes(n, v, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#9FD3C7", tt4, "#254441"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The most common column name in TidyTuesday",
    subtitle = "Variable names across all 644 published files, lower-cased",
    x = "Times the name appears", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.4, height = 6.8, dpi = 300, bg = "white")
