# TidyTuesday 2024-08-06 -- Olympic Athletes
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-08-06
# 271,116 athlete-event records from Athens 1896 to Rio 2016.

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

src <- "Source: TidyTuesday 2024-08-06 - 120 years of Olympic history (Kaggle / RGriffin)"
gold <- "#D4AF37"; silver <- "#A8A9AD"; bronze <- "#A97142"
rings <- c(Summer = "#0081C8", Winter = "#00A651")

oly <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-08-06/olympics.csv",
  show_col_types = FALSE
)

# ---- Plot 1: the Games get bigger, and less male -----------------------------
p1_dat <- oly |>
  distinct(id, year, season, sex) |>
  count(year, season, sex) |>
  mutate(share_f = n / sum(n), .by = c(year, season)) |>
  filter(sex == "F")

p1_size <- oly |> distinct(id, year, season) |> count(year, season)

p1 <- ggplot(p1_dat, aes(year, share_f, colour = season)) +
  geom_hline(yintercept = 0.5, colour = "grey80", linetype = "22") +
  geom_line(linewidth = 0.9) +
  geom_point(data = left_join(p1_dat, p1_size, by = c("year", "season"),
                              suffix = c("", "_tot")),
             aes(size = n_tot)) +
  scale_colour_manual(values = rings, name = NULL) +
  scale_size_area(max_size = 7, labels = comma, name = "Athletes at the Games") +
  scale_y_continuous(labels = percent, limits = c(0, 0.55)) +
  scale_x_continuous(breaks = seq(1900, 2016, 20)) +
  labs(
    title    = "The Olympics inch towards parity",
    subtitle = "Women as a share of competing athletes, point size shows the size of the Games",
    x = NULL, y = "Share of athletes who are women", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the medal table -------------------------------------------------
p2_dat <- oly |>
  filter(!is.na(medal)) |>
  distinct(year, season, event, noc, medal) |>
  count(noc, medal) |>
  mutate(total = sum(n), .by = noc) |>
  filter(noc %in% head(unique(noc[order(-total)]), 22)) |>
  mutate(medal = factor(medal, c("Gold", "Silver", "Bronze")),
         noc = fct_reorder(noc, total))

p2 <- ggplot(p2_dat, aes(n, noc, fill = medal)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Gold = gold, Silver = silver, Bronze = bronze),
                    name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "All-time medal table",
    subtitle = "Medal events won, 1896-2016; team medals counted once",
    x = "Medals", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: the bodies each sport selects for -------------------------------
p3_dat <- oly |>
  filter(!is.na(height), !is.na(weight), year >= 1960) |>
  summarise(h = median(height), w = median(weight), n = n(),
            .by = c(sport, sex)) |>
  filter(n >= 250)

p3_lab <- p3_dat |>
  filter(sex == "M") |>
  filter(rank(h) <= 3 | rank(-h) <= 3 | rank(w) <= 3 | rank(-w) <= 3)

p3 <- ggplot(p3_dat, aes(h, w)) +
  geom_point(aes(colour = sex, size = n), alpha = 0.8) +
  geom_text_repel(data = p3_lab, aes(label = sport), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.55, force = 6,
                  seed = 4, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_manual(values = c(M = "#0081C8", `F` = "#EE334E"),
                      labels = c(M = "Men", `F` = "Women"), name = NULL) +
  scale_size_area(max_size = 8, labels = comma, name = "Athlete-events recorded") +
  labs(
    title    = "Every sport builds a different body",
    subtitle = "Median height and weight by sport and sex, Games since 1960",
    x = "Median height (cm)", y = "Median weight (kg)", caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: how old is an Olympian ------------------------------------------
p4_dat <- oly |>
  filter(!is.na(age)) |>
  summarise(q10 = quantile(age, 0.1), q25 = quantile(age, 0.25),
            med = median(age), q75 = quantile(age, 0.75),
            q90 = quantile(age, 0.9), .by = c(year, season))

p4 <- ggplot(p4_dat, aes(year, med, colour = season, fill = season)) +
  geom_ribbon(aes(ymin = q10, ymax = q90), alpha = 0.14, colour = NA) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.25, colour = NA) +
  geom_line(linewidth = 1) +
  facet_wrap(~season, ncol = 1) +
  scale_colour_manual(values = rings, guide = "none") +
  scale_fill_manual(values = rings, guide = "none") +
  scale_x_continuous(breaks = seq(1900, 2016, 20)) +
  labs(
    title    = "The age of the Olympic field",
    subtitle = "Median age with the middle 50% and middle 80% of athletes shaded",
    x = NULL, y = "Age (years)", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: the programme keeps growing -------------------------------------
p5_dat <- oly |>
  distinct(year, season, sport, event) |>
  count(year, season, sport) |>
  summarise(events = sum(n), sports = n_distinct(sport), .by = c(year, season))

p5 <- p5_dat |>
  pivot_longer(c(events, sports), names_to = "what", values_to = "n") |>
  mutate(what = factor(what, c("events", "sports"),
                       c("Medal events", "Sports on the programme"))) |>
  ggplot(aes(year, n, colour = season)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.6) +
  facet_wrap(~what, scales = "free_y") +
  scale_colour_manual(values = rings, name = NULL) +
  scale_x_continuous(breaks = seq(1900, 2016, 30)) +
  scale_y_continuous(expand = expansion(c(0.03, 0.05))) +
  labs(
    title    = "A programme that never stops expanding",
    subtitle = "Sports and medal events at each Games",
    x = NULL, y = NULL, caption = src
  )

ggsave("plot5.png", p5, width = 9.6, height = 5.4, dpi = 300, bg = "white")
