# TidyTuesday 2024-05-28 -- Lisa's Vegetable Garden
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-05-28
# Two seasons of planting, harvesting and seed spending in one Minnesota garden.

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

src  <- "Source: TidyTuesday 2024-05-28 - Lisa Lendway's garden data ({gardenR})"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-05-28/"
leaf <- "#4F772D"; soil <- "#7F5539"; tomato <- "#C1121F"; sky <- "#457B9D"

h20 <- read_csv(paste0(base, "harvest_2020.csv"),  show_col_types = FALSE)
h21 <- read_csv(paste0(base, "harvest_2021.csv"),  show_col_types = FALSE)
p20 <- read_csv(paste0(base, "planting_2020.csv"), show_col_types = FALSE)
p21 <- read_csv(paste0(base, "planting_2021.csv"), show_col_types = FALSE)
s20 <- read_csv(paste0(base, "spending_2020.csv"), show_col_types = FALSE)
s21 <- read_csv(paste0(base, "spending_2021.csv"), show_col_types = FALSE)

harvest  <- bind_rows(mutate(h20, season = "2020"), mutate(h21, season = "2021"))
planting <- bind_rows(mutate(p20, season = "2020"), mutate(p21, season = "2021"))
spending <- bind_rows(mutate(s20, season = "2020"),
                      mutate(s21, season = "2021", eggplant_item_number = NA_real_))

ypal <- c(`2020` = leaf, `2021` = soil)

# ---- Plot 1: the yield table --------------------------------------------------
p1_dat <- harvest |>
  summarise(kg = sum(weight) / 1000, .by = c(vegetable, season)) |>
  mutate(total = sum(kg), .by = vegetable) |>
  filter(vegetable %in% head(unique(vegetable[order(-total)]), 20)) |>
  mutate(vegetable = fct_reorder(vegetable, total))

p1 <- ggplot(p1_dat, aes(kg, vegetable, fill = season)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.68) +
  scale_fill_manual(values = ypal, name = NULL) +
  scale_x_continuous(labels = label_number(suffix = " kg"),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Two seasons of vegetables, weighed",
    subtitle = "Total harvest per crop in each year",
    x = "Harvested weight", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.8, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 2: the shape of a growing season -----------------------------------
p2_dat <- harvest |>
  mutate(doy = yday(date)) |>
  arrange(doy) |>
  mutate(cum = cumsum(weight) / 1000, .by = season)

p2 <- ggplot(p2_dat, aes(doy, cum, colour = season)) +
  geom_step(linewidth = 1.2) +
  scale_colour_manual(values = ypal, name = NULL) +
  scale_x_continuous(breaks = yday(as.Date(paste0("2021-", 5:11, "-01"))),
                     labels = month.abb[5:11]) +
  scale_y_continuous(labels = label_number(suffix = " kg"),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The season builds slowly, then all at once",
    subtitle = "Cumulative harvest weight through the year",
    x = NULL, y = "Harvest to date", caption = src
  )

ggsave("plot2.png", p2, width = 8.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: what ripens when -------------------------------------------------
p3_dat <- harvest |>
  mutate(month = month(date, label = TRUE)) |>
  summarise(kg = sum(weight) / 1000, .by = c(vegetable, month)) |>
  mutate(total = sum(kg), .by = vegetable) |>
  filter(vegetable %in% head(unique(vegetable[order(-total)]), 20))

p3 <- ggplot(p3_dat, aes(month, fct_reorder(vegetable, total), fill = kg)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_viridis_c(option = "viridis", direction = -1, trans = "sqrt",
                       labels = label_number(suffix = " kg"),
                       guide = cbar("Harvested in the month")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "The harvest calendar",
    subtitle = "Weight picked in each month, both seasons combined",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 8.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: seeds in, vegetables out ----------------------------------------
p4_dat <- planting |>
  summarise(seeds = sum(number_seeds_planted, na.rm = TRUE), .by = vegetable) |>
  inner_join(summarise(harvest, kg = sum(weight) / 1000, .by = vegetable),
             by = "vegetable") |>
  filter(seeds > 0, kg > 0)

p4 <- ggplot(p4_dat, aes(seeds, kg)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(size = kg), colour = leaf, alpha = 0.85) +
  geom_text_repel(aes(label = vegetable), size = 3.1, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 4,
                  max.overlaps = Inf, seed = 5, segment.colour = "grey65") +
  scale_size_area(max_size = 9, guide = "none") +
  scale_x_log10() +
  scale_y_log10(labels = label_number(suffix = " kg")) +
  labs(
    title    = "Seeds planted against weight harvested",
    subtitle = "Both seasons combined; both axes on log scales",
    x = "Seeds planted", y = "Harvest weight", caption = src
  )

ggsave("plot4.png", p4, width = 9, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: what the seeds cost ----------------------------------------------
p5_dat <- spending |>
  filter(!is.na(brand)) |>
  summarise(spend = sum(price_with_tax), packets = n(), .by = c(brand, season)) |>
  mutate(total = sum(spend), .by = brand) |>
  mutate(brand = fct_reorder(brand, total))

p5 <- ggplot(p5_dat, aes(spend, brand, fill = season)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = if_else(spend >= 0.05 * max(total), as.character(packets), "")),
            position = position_stack(vjust = 0.5),
            colour = "white", size = 3, fontface = "bold") +
  scale_fill_manual(values = ypal, name = NULL) +
  scale_x_continuous(labels = label_dollar(), expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Where the seed money went",
    subtitle = "Spend with tax by supplier; numbers inside the bars are packets bought",
    x = "Spend", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.6, height = 5.2, dpi = 300, bg = "white")
