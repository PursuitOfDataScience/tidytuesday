# TidyTuesday 2024-06-18 -- US Federal Holidays
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-06-18
# The eleven US federal holidays, and nine that have been proposed.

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

src  <- "Source: TidyTuesday 2024-06-18 - Wikipedia, Federal holidays in the United States"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-06-18/"
navy <- "#1D3557"; flag <- "#C1121F"; sand <- "#E9C46A"

official <- read_csv(paste0(base, "federal_holidays.csv"),          show_col_types = FALSE)
proposed <- read_csv(paste0(base, "proposed_federal_holidays.csv"), show_col_types = FALSE)

# Turn "January 15-21" or "July 4" into a representative day of the year.
to_doy <- function(x) {
  m <- match(str_extract(x, "^[A-Za-z]+"), month.name)
  d <- as.integer(str_extract(x, "\\d+"))
  yday(as.Date(sprintf("2023-%02d-%02d", m, d)))
}

hol <- bind_rows(
  official |> mutate(status = "Federal holiday"),
  proposed |> mutate(status = "Proposed", year_established = NA_real_)
) |>
  mutate(doy = to_doy(date), month = month(as.Date(doy - 1, origin = "2023-01-01"),
                                           label = TRUE))

# ---- Plot 1: the calendar of days off ----------------------------------------
p1_dat <- hol |> mutate(row = if_else(status == "Federal holiday", 2, 1))

p1 <- ggplot(p1_dat, aes(doy, row, colour = status)) +
  geom_segment(aes(xend = doy, y = row - 0.24, yend = row + 0.24), linewidth = 0.5,
               alpha = 0.6) +
  geom_point(size = 3.4) +
  geom_text_repel(aes(label = str_trunc(official_name, 30)), size = 2.9,
                  direction = "y", box.padding = 0.4, force = 3, seed = 2,
                  max.overlaps = Inf, segment.colour = "grey70",
                  bg.color = "white", bg.r = 0.12) +
  scale_colour_manual(values = c(`Federal holiday` = navy, Proposed = flag),
                      guide = "none") +
  scale_x_continuous(breaks = yday(as.Date(paste0("2023-", 1:12, "-01"))),
                     labels = month.abb, limits = c(1, 366)) +
  scale_y_continuous(breaks = c(1, 2), labels = c("Proposed", "Federal holiday"),
                     limits = c(0.3, 2.7)) +
  labs(
    title    = "Where the holidays fall",
    subtitle = "Federal holidays (top) and proposed ones (bottom), placed on the calendar",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(face = "bold"))

ggsave("plot1.png", p1, width = 11.5, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: 150 years of adding days off ------------------------------------
p2_dat <- official |>
  arrange(year_established) |>
  mutate(n = row_number())

p2 <- ggplot(p2_dat, aes(year_established, n)) +
  geom_step(colour = navy, linewidth = 1.1) +
  geom_point(colour = flag, size = 2.8) +
  geom_text_repel(aes(label = official_name), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, direction = "y",
                  nudge_x = -3, hjust = 1, force = 4, seed = 4,
                  segment.colour = "grey70", max.overlaps = Inf) +
  scale_x_continuous(breaks = seq(1860, 2020, 20), limits = c(1855, 2035)) +
  scale_y_continuous(breaks = 1:11) +
  labs(
    title    = "The federal holiday calendar, built one act at a time",
    subtitle = "Cumulative number of federal holidays by year of establishment",
    x = NULL, y = "Federal holidays in force", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 3: fixed dates or floating Mondays ---------------------------------
p3 <- hol |>
  count(status, date_definition) |>
  mutate(date_definition = fct_reorder(str_to_sentence(date_definition), n, sum)) |>
  ggplot(aes(n, date_definition, fill = status)) +
  geom_col(width = 0.68) +
  scale_fill_manual(values = c(`Federal holiday` = navy, Proposed = flag), name = NULL) +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.06))) +
  labs(
    title    = "How each holiday is dated",
    subtitle = "Fixed calendar dates against floating weekdays",
    x = "Holidays", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 4.8, dpi = 300, bg = "white")

# ---- Plot 4: which months are crowded ----------------------------------------
p4_dat <- hol |>
  count(month, status) |>
  complete(month, status, fill = list(n = 0))

p4 <- ggplot(p4_dat, aes(month, n, fill = status)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.68) +
  scale_fill_manual(values = c(`Federal holiday` = navy, Proposed = flag), name = NULL) +
  scale_y_continuous(breaks = 0:4, expand = expansion(c(0, 0.1))) +
  labs(
    title    = "Nine months carry a federal holiday",
    subtitle = "Holidays per calendar month",
    x = NULL, y = "Holidays", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9, height = 4.8, dpi = 300, bg = "white")

# ---- Plot 5: how long the gap between holidays -------------------------------
p5_dat <- official |>
  mutate(doy = to_doy(date)) |>
  arrange(doy) |>
  mutate(next_doy = lead(doy, default = first(doy) + 365),
         gap = next_doy - doy,
         label = str_trunc(official_name, 34),
         label = fct_reorder(label, doy, .desc = TRUE))

p5 <- ggplot(p5_dat, aes(gap, label)) +
  geom_col(aes(fill = gap), width = 0.68) +
  geom_text(aes(label = paste0(gap, " days")), hjust = -0.12, size = 3.2,
            colour = "grey30") +
  scale_fill_gradient(low = sand, high = flag, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.16))) +
  labs(
    title    = "The wait until the next day off",
    subtitle = "Days from each federal holiday to the following one, in calendar order",
    x = "Days to the next holiday", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 5.2, dpi = 300, bg = "white")
