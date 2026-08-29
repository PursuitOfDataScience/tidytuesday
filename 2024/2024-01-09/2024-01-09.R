# TidyTuesday 2024-01-09 -- NHL Player Births
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-01-09
# Birth records for 8,474 NHL players, 106 seasons of rosters, and Canadian
# monthly live births 1991-2022 as a baseline.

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

src  <- "Source: TidyTuesday 2024-01-09 - NHL API player data + Statistics Canada births"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-01-09/"

births   <- read_csv(paste0(base, "nhl_player_births.csv"),      show_col_types = FALSE)
rosters  <- read_csv(paste0(base, "nhl_rosters.csv"),            show_col_types = FALSE)
teams    <- read_csv(paste0(base, "nhl_teams.csv"),              show_col_types = FALSE)
can      <- read_csv(paste0(base, "canada_births_1991_2022.csv"), show_col_types = FALSE)

ice <- "#1D3557"; puck <- "#E63946"; steel <- "#457B9D"

# ---- Plot 1: the relative age effect -----------------------------------------
nhl_m <- births |>
  count(month = birth_month) |>
  mutate(share = n / sum(n), who = "NHL players")

can_m <- can |>
  summarise(n = sum(births), .by = month) |>
  mutate(share = n / sum(n), who = "Canadian babies (1991-2022)")

p1_dat <- bind_rows(nhl_m, can_m) |>
  mutate(mlab = month(month, label = TRUE))

p1 <- ggplot(p1_dat, aes(mlab, share, fill = who)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.7) +
  scale_fill_manual(values = c(`NHL players` = puck,
                               `Canadian babies (1991-2022)` = steel), name = NULL) +
  scale_y_continuous(labels = label_percent(accuracy = 1),
                     expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Born in January, drafted to the NHL",
    subtitle = "Share of births by calendar month: NHL players against the Canadian population",
    x = NULL, y = "Share of births", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: has the effect always been there? -------------------------------
p2_dat <- births |>
  filter(birth_year >= 1900, birth_year <= 1999) |>
  mutate(decade = 10 * (birth_year %/% 10)) |>
  count(decade, birth_month) |>
  mutate(index = n / mean(n) - 1, .by = decade) |>
  mutate(mlab = month(birth_month, label = TRUE))

p2 <- ggplot(p2_dat, aes(mlab, factor(decade), fill = index)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_gradient2(low = ice, mid = "grey95", high = puck, midpoint = 0,
                       labels = label_percent(), guide = cbar("Births vs. an even month")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "The birth-month bias has been there for a century",
    subtitle = "Excess or shortfall of NHL births in each month, relative to an even spread within the decade",
    x = NULL, y = "Decade of birth", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: the league stops being Canadian ---------------------------------
p3_dat <- rosters |>
  mutate(start = season %/% 10000,
         country = fct_lump_n(birth_country, 7, other_level = "Elsewhere", ties.method = "first")) |>
  count(start, country) |>
  mutate(share = n / sum(n), .by = start) |>
  mutate(country = fct_reorder(country, share, .fun = last))

p3 <- ggplot(p3_dat, aes(start, share, fill = country)) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c(CAN = "#E63946", USA = "#1D3557", SWE = "#F4A261",
                               RUS = "#2A9D8F", CZE = "#8367C7", FIN = "#457B9D",
                               SVK = "#A8DADC", Elsewhere = "grey70"), name = NULL) +
  scale_x_continuous(breaks = seq(1920, 2020, 20), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Where NHL rosters come from",
    subtitle = "Share of all roster spots by the player's country of birth, 1917-18 to 2023-24",
    x = "Season (start year)", y = "Share of roster spots", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: players keep getting bigger -------------------------------------
p4_dat <- rosters |>
  mutate(start = season %/% 10000) |>
  filter(!is.na(height_in_centimeters), !is.na(weight_in_kilograms)) |>
  summarise(Height = mean(height_in_centimeters),
            Weight = mean(weight_in_kilograms), .by = c(start, position_type)) |>
  pivot_longer(c(Height, Weight), names_to = "measure", values_to = "value") |>
  mutate(measure = factor(measure, c("Height", "Weight"),
                          c("Mean height (cm)", "Mean weight (kg)")))

p4 <- ggplot(p4_dat, aes(start, value, colour = position_type)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~measure, scales = "free_y", ncol = 1) +
  scale_colour_manual(values = c(forwards = puck, defensemen = ice, goalies = "#F4A261"),
                      name = NULL) +
  scale_x_continuous(breaks = seq(1920, 2020, 20)) +
  labs(
    title    = "A century of bigger hockey players",
    subtitle = "Roster averages by season and position group",
    x = "Season (start year)", y = NULL, caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 5: the cities that feed the league ---------------------------------
p5_dat <- births |>
  count(birth_city, birth_country) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(birth_city = fct_reorder(birth_city, n))

p5 <- ggplot(p5_dat, aes(n, birth_city, fill = birth_country)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(CAN = puck, USA = ice, SWE = "#F4A261",
                               RUS = "#2A9D8F", CZE = "#8367C7", FIN = "#457B9D"),
                    name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The 22 cities that have produced the most NHL players",
    subtitle = "Players by city of birth, all seasons",
    x = "Players born there", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 6.8, dpi = 300, bg = "white")
