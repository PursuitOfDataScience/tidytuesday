# TidyTuesday 2023-11-07 -- US House Election Results, 1976-2022
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-11-07
# MIT Election Data and Science Lab, candidate-level returns for every US House race.

library(tidyverse)
library(scales)
library(maps)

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

src <- "Source: TidyTuesday 2023-11-07 - MIT Election Data + Science Lab, US House 1976-2022"
dem <- "#2E5EAA"; rep <- "#B4292E"; oth <- "#9E9E9E"

house_raw <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-11-07/house.csv",
  show_col_types = FALSE
)

# One row per candidate per race: fusion tickets list a candidate once per party line.
races <- house_raw |>
  filter(stage == "GEN", !special, totalvotes > 0, candidatevotes >= 0) |>
  mutate(side = case_when(party == "DEMOCRAT" ~ "Democrat",
                          party == "REPUBLICAN" ~ "Republican",
                          TRUE ~ "Other / independent")) |>
  summarise(votes = sum(candidatevotes),
            .by = c(year, state, state_po, district, totalvotes, candidate, side))

# ---- Plot 1: the national two-party pendulum ---------------------------------
national <- races |>
  summarise(votes = sum(votes), .by = c(year, side)) |>
  mutate(share = votes / sum(votes), .by = year)

p1 <- national |>
  mutate(side = factor(side, c("Democrat", "Republican", "Other / independent"))) |>
  ggplot(aes(year, share, colour = side)) +
  geom_hline(yintercept = 0.5, colour = "grey75", linetype = "22") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_colour_manual(values = c(Democrat = dem, Republican = rep,
                                 `Other / independent` = oth), name = NULL) +
  scale_x_continuous(breaks = seq(1976, 2022, 8)) +
  scale_y_continuous(labels = label_percent(), limits = c(0, 0.62),
                     breaks = seq(0, 0.6, 0.1)) +
  labs(
    title    = "Forty-six years of the national House vote",
    subtitle = "Share of all votes cast in general elections for the US House",
    x = "Election year", y = "Share of national vote", caption = src
  )

ggsave("plot1.png", p1, width = 9, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: who actually won the seats --------------------------------------
winners <- races |>
  slice_max(votes, n = 1, by = c(year, state, district), with_ties = FALSE) |>
  mutate(margin = votes / totalvotes)

p2 <- winners |>
  count(year, side) |>
  mutate(side = factor(side, c("Republican", "Other / independent", "Democrat"))) |>
  ggplot(aes(year, n, fill = side)) +
  geom_area(colour = "white", linewidth = 0.3) +
  geom_hline(yintercept = 218, colour = "grey20", linetype = "22", linewidth = 0.5) +
  annotate("text", x = 1977, y = 228, label = "218 seats = majority",
           hjust = 0, size = 3.3, colour = "grey25") +
  scale_fill_manual(values = c(Democrat = dem, Republican = rep,
                               `Other / independent` = oth), name = NULL,
                    breaks = c("Democrat", "Republican", "Other / independent")) +
  scale_x_continuous(breaks = seq(1976, 2022, 8), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(c(0, 0.03))) +
  labs(
    title    = "Seats won, election by election",
    subtitle = "Winner of every regular House district contest",
    x = "Election year", y = "Districts won", caption = src
  )

ggsave("plot2.png", p2, width = 9, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: races have stopped being close ----------------------------------
p3 <- winners |>
  filter(side != "Other / independent") |>
  ggplot(aes(factor(year), margin, fill = side, colour = side)) +
  geom_hline(yintercept = c(0.55, 1), colour = "grey85", linewidth = 0.3) +
  geom_violin(alpha = 0.35, linewidth = 0.35, width = 0.86, scale = "width",
              position = position_dodge(width = 0.86)) +
  stat_summary(fun = median, geom = "point", size = 1.5,
               position = position_dodge(width = 0.86)) +
  scale_fill_manual(values = c(Democrat = dem, Republican = rep), name = NULL) +
  scale_colour_manual(values = c(Democrat = dem, Republican = rep), name = NULL) +
  scale_y_continuous(labels = label_percent(), limits = c(0.3, 1.02)) +
  scale_x_discrete(breaks = seq(1976, 2022, 4)) +
  labs(
    title    = "How much of the vote a winner takes home",
    subtitle = "Distribution of the winning candidate's share of all votes cast in the district; dots mark medians",
    x = "Election year", y = "Winner's vote share", caption = src
  )

ggsave("plot3.png", p3, width = 10.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: races with no major-party challenger ----------------------------
contest <- races |>
  filter(side != "Other / independent") |>
  distinct(year, state, district, side) |>
  count(year, state, district, name = "major_parties") |>
  summarise(uncontested = mean(major_parties < 2), n = n(), .by = year)

p4 <- ggplot(contest, aes(year, uncontested)) +
  geom_col(aes(fill = uncontested), width = 1.5) +
  scale_fill_gradient(low = "#C9D6E8", high = "#1F3F66", guide = "none") +
  scale_x_continuous(breaks = seq(1976, 2022, 8)) +
  scale_y_continuous(labels = label_percent(), expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Seats where only one major party bothers to run",
    subtitle = "Share of district races missing either a Democrat or a Republican",
    x = "Election year", y = "Share of districts", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the 2022 map ----------------------------------------------------
state_2022 <- races |>
  filter(year == 2022, side != "Other / independent") |>
  summarise(votes = sum(votes), .by = c(state, side)) |>
  pivot_wider(names_from = side, values_from = votes, values_fill = 0) |>
  mutate(dem_share = Democrat / (Democrat + Republican),
         region = str_to_lower(state))

usa <- map_data("state")

p5 <- usa |>
  left_join(state_2022, by = "region") |>
  ggplot(aes(long, lat, group = group, fill = dem_share)) +
  geom_polygon(colour = "white", linewidth = 0.25) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5) +
  scale_fill_gradient2(low = rep, mid = "#F2F0EC", high = dem, midpoint = 0.5,
                       labels = label_percent(), limits = c(0.15, 0.85),
                       oob = squish, guide = cbar("Democratic share of the two-party vote, 2022")) +
  labs(
    title    = "The 2022 House vote, state by state",
    subtitle = "Statewide Democratic share of all Democratic + Republican House votes",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 9.4, height = 6.2, dpi = 300, bg = "white")
