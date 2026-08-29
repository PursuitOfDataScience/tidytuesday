# TidyTuesday 2025-06-10 -- US Federal Judges
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-06-10
# The Federal Judicial Center biographical directory: 3,532 judges, 4,202 appointments.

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

src  <- "Source: TidyTuesday 2025-06-10 - Federal Judicial Center biographical directory"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-06-10/"
dem <- "#2E5EAA"; rep <- "#B4292E"; other <- "#8A8D91"; ink <- "#22333B"

appt   <- read_csv(paste0(base, "judges_appointments.csv"), show_col_types = FALSE)
people <- read_csv(paste0(base, "judges_people.csv"),       show_col_types = FALSE)

appt <- appt |>
  mutate(commission = mdy(commission_date),
         year = year(commission)) |>
  left_join(people, by = "judge_id")

ppal <- c(Democratic = dem, Republican = rep, Federalist = "#7B4B94",
          `Jeffersonian Republican` = "#4F772D", Whig = "#E9A03C",
          Reassignment = other, `Democratic Republican` = "#2A9D8F")

# ---- Plot 1: two centuries of appointments -------------------------------------
p1 <- appt |>
  filter(!is.na(year), !is.na(president_party)) |>
  mutate(decade = 10 * (year %/% 10)) |>
  count(decade, president_party) |>
  ggplot(aes(decade, n, fill = president_party)) +
  geom_col(width = 9) +
  scale_fill_manual(values = ppal, name = NULL) +
  scale_x_continuous(breaks = seq(1790, 2020, 30)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Federal judicial appointments by decade",
    subtitle = "Commissioned judges, coloured by the appointing president's party",
    x = NULL, y = "Appointments", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: the bench slowly changes ------------------------------------------
p2_dat <- appt |>
  filter(!is.na(year), !is.na(gender)) |>
  mutate(decade = 10 * (year %/% 10)) |>
  summarise(women = mean(gender == "F"),
            nonwhite = mean(race != "White", na.rm = TRUE), n = n(),
            .by = decade) |>
  filter(n >= 20) |>
  pivot_longer(c(women, nonwhite)) |>
  mutate(name = factor(name, c("women", "nonwhite"),
                       c("Women", "Judges not recorded as White")))

p2 <- ggplot(p2_dat, aes(decade, value, colour = name)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = c(Women = "#B5179E",
                                 `Judges not recorded as White` = "#2A9D8F"),
                      name = NULL) +
  scale_x_continuous(breaks = seq(1790, 2020, 30)) +
  scale_y_continuous(labels = percent) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Who gets appointed to the federal bench",
    subtitle = "Share of each decade's appointments",
    x = NULL, y = "Share of appointments", caption = src
  )

ggsave("plot2.png", p2, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: the presidents who appointed the most ------------------------------
p3_dat <- appt |>
  filter(!is.na(president_party), president_party %in% c("Democratic", "Republican")) |>
  count(president_name, president_party) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(president_name = fct_reorder(president_name, n))

p3 <- ggplot(p3_dat, aes(n, president_name, fill = president_party)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = ppal, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Presidents who appointed the most judges",
    subtitle = "Commissions recorded in the directory",
    x = "Judges appointed", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: how a judgeship ends -------------------------------------------------
p4_dat <- appt |>
  filter(!is.na(termination_reason), !is.na(year)) |>
  mutate(era = cut(year, c(1780, 1850, 1900, 1950, 2000, 2030),
                   labels = c("1789-1850", "1851-1900", "1901-1950",
                              "1951-2000", "2001-"))) |>
  count(era, termination_reason) |>
  mutate(share = n / sum(n), .by = era) |>
  mutate(termination_reason = fct_reorder(str_trunc(termination_reason, 34),
                                          n, sum))

p4 <- ggplot(p4_dat, aes(share, era, fill = termination_reason)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "How a federal judgeship ends",
    subtitle = "Share of terminations by reason, by era of appointment",
    x = "Share of terminations", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: where the judges were born -------------------------------------------
p5_dat <- people |>
  filter(!is.na(birthplace_state)) |>
  count(birthplace_state) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(birthplace_state = fct_reorder(birthplace_state, n))

p5 <- ggplot(p5_dat, aes(n, birthplace_state)) +
  geom_segment(aes(x = 0, xend = n, yend = birthplace_state), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradient(low = "#B7C7DA", high = ink, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Where federal judges were born",
    subtitle = "Judges by state or territory of birth",
    x = "Judges", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.6, height = 6.4, dpi = 300, bg = "white")
