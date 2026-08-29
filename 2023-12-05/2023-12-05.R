# TidyTuesday 2023-12-05 -- Life Expectancy
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-12-05
# Our World in Data / UN WPP + Human Mortality Database, 1543-2021.

library(tidyverse)
library(scales)
library(ggridges)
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

src  <- "Source: TidyTuesday 2023-12-05 - Our World in Data life expectancy"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-12-05/"

life     <- read_csv(paste0(base, "life_expectancy.csv"),                show_col_types = FALSE)
by_age   <- read_csv(paste0(base, "life_expectancy_different_ages.csv"), show_col_types = FALSE)
by_sex   <- read_csv(paste0(base, "life_expectancy_female_male.csv"),    show_col_types = FALSE)

countries <- life |> filter(!is.na(Code), !str_starts(Code, "OWID"))

# ---- Plot 1: the world catches up --------------------------------------------
regions <- c("World", "Africa", "Asia", "Americas", "Europe", "Oceania")
rpal <- c(World = "#111111", Africa = "#E4572E", Asia = "#F3A712",
          Americas = "#2E86AB", Europe = "#3B7A57", Oceania = "#8367C7")

p1_dat <- life |> filter(Entity %in% regions, Year >= 1950)
p1_lab <- p1_dat |> slice_max(Year, n = 1, by = Entity)

p1 <- ggplot(p1_dat, aes(Year, LifeExpectancy, colour = Entity)) +
  geom_line(aes(linewidth = Entity == "World")) +
  geom_text_repel(data = p1_lab, aes(label = Entity), hjust = 0, direction = "y",
                  nudge_x = 2.5, size = 3.6, seed = 3, segment.colour = NA) +
  scale_colour_manual(values = rpal, guide = "none") +
  scale_linewidth_manual(values = c(`FALSE` = 0.9, `TRUE` = 1.7), guide = "none") +
  scale_x_continuous(limits = c(1950, 2036), breaks = seq(1950, 2020, 10)) +
  labs(
    title    = "Seven decades of steadily longer lives",
    subtitle = "Period life expectancy at birth, 1950-2021",
    x = NULL, y = "Life expectancy at birth (years)", caption = src
  )

ggsave("plot1.png", p1, width = 9, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the distribution of countries closes up -------------------------
p2_dat <- countries |>
  filter(Year %in% c(1950, 1970, 1990, 2010, 2021)) |>
  mutate(Year = factor(Year, levels = rev(c(1950, 1970, 1990, 2010, 2021))))

p2 <- ggplot(p2_dat, aes(LifeExpectancy, Year, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 2.1, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.005) +
  scale_fill_viridis_c(option = "viridis", guide = cbar("Life expectancy (years)")) +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  labs(
    title    = "A long tail of early death is disappearing",
    subtitle = "Distribution of national life expectancy across countries, five snapshot years",
    x = "Life expectancy at birth (years)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: Sweden's 271-year record ----------------------------------------
p3_dat <- by_age |>
  filter(Entity == "Sweden") |>
  pivot_longer(starts_with("LifeExpectancy"), names_to = "from", values_to = "years") |>
  # OWID reports these as the total age a person of that age can expect to reach.
  mutate(age = as.integer(str_remove(from, "LifeExpectancy"))) |>
  rename(total = years) |>
  filter(!is.na(total))

p3_lab <- p3_dat |> slice_max(Year, n = 1, by = age)

p3 <- ggplot(p3_dat, aes(Year, total, colour = factor(age), group = age)) +
  geom_line(linewidth = 0.85) +
  geom_text_repel(data = p3_lab, aes(label = paste0("from age ", age)), hjust = 0,
                  direction = "y", nudge_x = 4, size = 3.3, seed = 5, segment.colour = NA) +
  scale_colour_viridis_d(option = "plasma", end = 0.9, guide = "none") +
  scale_x_continuous(limits = c(1751, 2055), breaks = seq(1760, 2020, 40)) +
  labs(
    title    = "Sweden: the age you could expect to reach, 1751-2021",
    subtitle = "The total age a Swede of each age could expect to reach; surviving childhood used to be the hard part",
    x = NULL, y = "Expected age at death (years)", caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: the biggest gains since 1950 ------------------------------------
p4_dat <- countries |>
  filter(Year %in% c(1950, 2021)) |>
  select(Entity, Year, LifeExpectancy) |>
  pivot_wider(names_from = Year, values_from = LifeExpectancy, names_prefix = "y") |>
  drop_na() |>
  mutate(gain = y2021 - y1950) |>
  slice_max(gain, n = 22) |>
  mutate(Entity = fct_reorder(Entity, gain))

p4 <- ggplot(p4_dat, aes(y = Entity)) +
  geom_segment(aes(x = y1950, xend = y2021, yend = Entity), colour = "grey80", linewidth = 1.2) +
  geom_point(aes(x = y1950, colour = "1950"), size = 3.2) +
  geom_point(aes(x = y2021, colour = "2021"), size = 3.2) +
  scale_colour_manual(values = c(`1950` = "#C1666B", `2021` = "#1B4079"), name = NULL) +
  scale_x_continuous(breaks = seq(20, 85, 10)) +
  labs(
    title    = "Where the gains were largest",
    subtitle = "The 22 countries that added the most years of life expectancy between 1950 and 2021",
    x = "Life expectancy at birth (years)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: how far women outlive men ---------------------------------------
gap21 <- by_sex |>
  filter(Year == 2021, !is.na(Code), !str_starts(Code, "OWID")) |>
  select(Entity, gap = LifeExpectancyDiffFM)

p5_dat <- bind_rows(slice_max(gap21, gap, n = 14), slice_min(gap21, gap, n = 14)) |>
  mutate(Entity = fct_reorder(Entity, gap),
         side = if_else(gap >= 0, "Women live longer", "Men live longer"))

p5 <- ggplot(p5_dat, aes(gap, Entity, fill = side)) +
  geom_col(width = 0.72) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  scale_fill_manual(values = c(`Women live longer` = "#B5446E",
                               `Men live longer` = "#3E7CB1"), name = NULL) +
  labs(
    title    = "How far women outlive men",
    subtitle = "Female minus male life expectancy in 2021; the 14 widest and 14 narrowest gaps",
    x = "Difference in life expectancy (years)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 7.4, dpi = 300, bg = "white")
