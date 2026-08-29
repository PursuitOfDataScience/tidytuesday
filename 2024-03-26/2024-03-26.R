# TidyTuesday 2024-03-26 -- NCAA Men's March Madness
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-03-26
# 2024 public bracket picks, and the tournament record of 236 programmes.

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

src  <- "Source: TidyTuesday 2024-03-26 - Nishaan Amin, Kaggle March Madness data"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-03-26/"
court <- "#B5651D"; net <- "#1D3557"; hot <- "#E63946"; cool <- "#457B9D"

picks <- read_csv(paste0(base, "public-picks.csv"), show_col_types = FALSE)
teams <- read_csv(paste0(base, "team-results.csv"), show_col_types = FALSE)

rounds <- c(R64 = "Round of 64", R32 = "Round of 32", S16 = "Sweet 16",
            E8 = "Elite 8", F4 = "Final 4", FINALS = "Final")

picks_long <- picks |>
  select(TEAM, all_of(names(rounds))) |>
  pivot_longer(-TEAM, names_to = "round", values_to = "pct") |>
  mutate(pct = parse_number(pct) / 100,
         round = factor(rounds[round], rounds))

# ---- Plot 1: what the crowd believed in 2024 ---------------------------------
p1_dat <- picks_long |>
  mutate(score = sum(pct), .by = TEAM) |>
  filter(TEAM %in% head(unique(TEAM[order(-score)]), 28))

p1 <- ggplot(p1_dat, aes(round, fct_reorder(TEAM, score), fill = pct)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "inferno", direction = -1, labels = percent,
                       trans = "sqrt", breaks = c(0.05, 0.25, 0.6, 0.95),
                       guide = cbar("Share of public brackets picking the team to get this far")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "How far the public thought each team would go",
    subtitle = "2024 bracket picks, 28 most-backed teams",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

ggsave("plot1.png", p1, width = 9.2, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 2: the collapse of belief ------------------------------------------
p2_dat <- picks_long |>
  mutate(score = sum(pct), .by = TEAM) |>
  mutate(highlight = TEAM %in% head(unique(TEAM[order(-score)]), 6))

p2 <- ggplot(p2_dat, aes(round, pct, group = TEAM)) +
  geom_line(data = filter(p2_dat, !highlight), colour = "grey86", linewidth = 0.5) +
  geom_line(data = filter(p2_dat, highlight), aes(colour = TEAM), linewidth = 1.1) +
  geom_text_repel(data = filter(p2_dat, highlight, round == "Final"),
                  aes(label = TEAM, colour = TEAM), hjust = 0, nudge_x = 0.25,
                  direction = "y", size = 3.4, seed = 5, segment.colour = NA) +
  scale_colour_viridis_d(option = "turbo", end = 0.9, guide = "none") +
  scale_y_continuous(labels = percent) +
  scale_x_discrete(expand = expansion(c(0.03, 0.28))) +
  labs(
    title    = "Every bracket narrows to almost nobody",
    subtitle = "Share of public brackets sending each of the 64 teams to each round",
    x = NULL, y = "Share of brackets", caption = src
  )

ggsave("plot2.png", p2, width = 9.4, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: who beats their seed, and who does not --------------------------
p3_lab <- bind_rows(
  slice_max(teams, PASE, n = 6, with_ties = FALSE),
  slice_min(teams, PASE, n = 6, with_ties = FALSE),
  slice_max(teams, PAKE, n = 4, with_ties = FALSE),
  slice_min(teams, PAKE, n = 4, with_ties = FALSE)
) |> distinct(TEAM, .keep_all = TRUE)

p3 <- ggplot(teams, aes(PAKE, PASE)) +
  geom_hline(yintercept = 0, colour = "grey80", linewidth = 0.4) +
  geom_vline(xintercept = 0, colour = "grey80", linewidth = 0.4) +
  geom_point(aes(size = GAMES, colour = PASE), alpha = 0.8) +
  geom_text_repel(data = p3_lab, aes(label = TEAM), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.55, force = 4,
                  max.overlaps = Inf, seed = 6, segment.colour = "grey65") +
  scale_colour_gradient2(low = cool, mid = "grey80", high = hot, midpoint = 0,
                         guide = cbar("Wins above seed expectation")) +
  scale_size_area(max_size = 6, name = "Tournament games played") +
  labs(
    title    = "Performance against expectation",
    subtitle = "PAKE (against Kenpom's expectation) versus PASE (against seed expectation), all-time",
    x = "Performance against Kenpom expectation", y = "Performance against seed expectation",
    caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: the programmes that go deepest ----------------------------------
p4_dat <- teams |>
  slice_max(GAMES, n = 22, with_ties = FALSE) |>
  select(TEAM, R64, R32, S16, E8, F4, F2, CHAMP) |>
  pivot_longer(-TEAM, names_to = "stage", values_to = "n") |>
  mutate(stage = factor(stage, c("R64", "R32", "S16", "E8", "F2", "F4", "CHAMP"),
                        c("Round of 64", "Round of 32", "Sweet 16", "Elite 8",
                          "Final", "Final 4", "Champion"))) |>
  mutate(tot = sum(n), .by = TEAM)

p4 <- ggplot(p4_dat, aes(n, fct_reorder(TEAM, tot), fill = stage)) +
  geom_col(width = 0.74) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.92, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.04))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The blue bloods of March",
    subtitle = "Times each programme has reached every stage of the tournament",
    x = "Appearances at that stage", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: experience against win rate -------------------------------------
p5 <- teams |>
  filter(GAMES >= 5) |>
  ggplot(aes(GAMES, WINPERCENT)) +
  geom_hline(yintercept = 0.5, colour = "grey80", linetype = "22") +
  geom_point(aes(colour = CHAMP > 0), size = 2.4, alpha = 0.8) +
  geom_smooth(method = "loess", formula = y ~ x, colour = net, fill = "grey86",
              linewidth = 0.9) +
  geom_text_repel(data = filter(teams, CHAMP >= 2), aes(label = TEAM), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 4, max.overlaps = Inf, seed = 7,
                  segment.colour = "grey65") +
  scale_colour_manual(values = c(`TRUE` = hot, `FALSE` = "grey65"), name = NULL,
                      labels = c(`TRUE` = "Has won the title", `FALSE` = "Never won it")) +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "Show up often, win often",
    subtitle = "Tournament win rate against games played; programmes with at least five games",
    x = "Tournament games played", y = "Win rate", caption = src
  )

ggsave("plot5.png", p5, width = 9.2, height = 6, dpi = 300, bg = "white")
