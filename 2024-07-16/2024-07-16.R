# TidyTuesday 2024-07-16 -- English Women's Football
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-07-16
# 2,298 matches, 4,596 team appearances and 258 final standings, 2011-2024.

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

src  <- "Source: TidyTuesday 2024-07-16 - English Women's Football (Rob Clapp)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-07-16/"
pitch <- "#2A6041"; kit <- "#C1121F"; away <- "#3E7CB1"; chalk <- "#E9C46A"

apps      <- read_csv(paste0(base, "ewf_appearances.csv"), show_col_types = FALSE)
matches   <- read_csv(paste0(base, "ewf_matches.csv"),     show_col_types = FALSE)
standings <- read_csv(paste0(base, "ewf_standings.csv"),   show_col_types = FALSE)

tierlab <- c(`1` = "Tier 1 (WSL)", `2` = "Tier 2 (Championship)")

# Clubs were renamed from "Ladies" to "Women" partway through; treat them as one club.
club_of <- function(x) str_squish(str_remove(x, "\\s+(Women|Ladies|LFC|WFC|Women's)$"))
standings <- standings |> mutate(club = club_of(team_name))

# ---- Plot 1: the crowds arrive ------------------------------------------------
p1_dat <- matches |> filter(!is.na(attendance), attendance > 0)
p1_lab <- slice_max(p1_dat, attendance, n = 6, with_ties = FALSE)

p1 <- ggplot(p1_dat, aes(date, attendance)) +
  geom_point(aes(colour = factor(tier)), size = 1.4, alpha = 0.45) +
  geom_smooth(aes(colour = factor(tier)), method = "loess", formula = y ~ x,
              span = 0.4, se = FALSE, linewidth = 1.1) +
  geom_text_repel(data = p1_lab, aes(label = str_trunc(match_name, 34)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.6, force = 6, seed = 4, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_manual(values = c(`1` = kit, `2` = away), labels = tierlab, name = NULL) +
  scale_y_log10(labels = comma) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(
    title    = "Attendances at English women's league football",
    subtitle = "Every match with a recorded crowd, log scale",
    x = NULL, y = "Attendance", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: goals per game ---------------------------------------------------
p2_dat <- matches |>
  mutate(goals = home_team_score + away_team_score,
         season = fct_inorder(season))

p2 <- ggplot(p2_dat, aes(season, goals, fill = factor(tier))) +
  geom_violin(alpha = 0.4, colour = NA, scale = "width",
              position = position_dodge(width = 0.8)) +
  stat_summary(aes(colour = factor(tier)), fun = mean, geom = "point", size = 2,
               position = position_dodge(width = 0.8)) +
  scale_fill_manual(values = c(`1` = kit, `2` = away), labels = tierlab, name = NULL) +
  scale_colour_manual(values = c(`1` = kit, `2` = away), guide = "none") +
  scale_y_continuous(breaks = seq(0, 14, 2)) +
  labs(
    title    = "Goals in a match, season by season",
    subtitle = "Distribution of combined goals; dots mark the mean",
    x = NULL, y = "Goals in the match", caption = src
  ) +
  theme_tt(grid = "y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plot2.png", p2, width = 9.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: does home advantage survive? -------------------------------------
p3_dat <- matches |>
  summarise(home = mean(home_team_win), away = mean(away_team_win),
            draw = mean(draw), n = n(), .by = c(season, tier)) |>
  pivot_longer(c(home, away, draw), names_to = "outcome", values_to = "share") |>
  mutate(outcome = factor(outcome, c("home", "draw", "away"),
                          c("Home win", "Draw", "Away win")),
         season = fct_inorder(season))

p3 <- ggplot(p3_dat, aes(season, share, fill = outcome)) +
  geom_col(width = 0.78) +
  geom_hline(yintercept = 0.5, colour = "white", linetype = "22", linewidth = 0.5) +
  facet_wrap(~factor(tier, labels = tierlab), ncol = 1) +
  scale_fill_manual(values = c(`Home win` = pitch, Draw = chalk,
                               `Away win` = away), name = NULL) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Home wins, draws and away wins",
    subtitle = "Share of each season's matches by result",
    x = NULL, y = "Share of matches", caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plot3.png", p3, width = 9.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: the league table over time --------------------------------------
p4_dat <- standings |>
  filter(tier == 1) |>
  mutate(season = fct_inorder(season)) |>
  add_count(club) |>
  filter(n >= 7)

p4_end <- p4_dat |> slice_max(as.integer(season), n = 1, by = club)

p4 <- ggplot(p4_dat, aes(season, position, group = club, colour = club)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.4) +
  geom_text_repel(data = filter(p4_end, season == last(levels(p4_dat$season))),
                  aes(label = club), size = 3.1, hjust = 0, nudge_x = 0.3,
                  direction = "y", seed = 6, segment.colour = NA,
                  max.overlaps = Inf, box.padding = 0.12) +
  geom_text_repel(data = filter(p4_end, season != last(levels(p4_dat$season))),
                  aes(label = club), size = 3.1, hjust = 1, nudge_x = -0.3,
                  direction = "y", seed = 6, segment.colour = "grey70",
                  bg.color = "white", bg.r = 0.14, max.overlaps = Inf) +
  scale_y_reverse(breaks = 1:12) +
  scale_x_discrete(expand = expansion(c(0.03, 0.3))) +
  scale_colour_viridis_d(option = "turbo", end = 0.92, guide = "none") +
  labs(
    title    = "Top-tier finishing positions",
    subtitle = "Clubs with at least seven seasons in tier one",
    x = NULL, y = "Final league position", caption = src
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plot4.png", p4, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: attack against defence -------------------------------------------
p5_dat <- standings |>
  summarise(gf = sum(goals_for), ga = sum(goals_against), pts = sum(points),
            seasons = n(), .by = club) |>
  filter(seasons >= 4) |>
  mutate(gf_pg = gf / (seasons * 1), ga_pg = ga / (seasons * 1))

p5 <- ggplot(p5_dat, aes(gf / seasons, ga / seasons)) +
  geom_abline(slope = 1, colour = "grey78", linetype = "22") +
  geom_point(aes(size = seasons, colour = pts / seasons), alpha = 0.9) +
  geom_text_repel(aes(label = club), size = 2.9, colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.5, force = 5, seed = 7, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "viridis", direction = -1,
                         guide = cbar("Points per season")) +
  scale_size_area(max_size = 8, name = "Seasons recorded") +
  labs(
    title    = "Goals scored against goals conceded",
    subtitle = "Season averages for clubs with at least four recorded seasons",
    x = "Goals for, per season", y = "Goals against, per season", caption = src
  )

ggsave("plot5.png", p5, width = 9.4, height = 6.6, dpi = 300, bg = "white")
