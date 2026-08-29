# TidyTuesday 2026-03-24 -- One Million Digits of Pi
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-03-24
# The first million decimal digits of pi.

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

src <- "Source: TidyTuesday 2026-03-24 - the first million digits of pi"
ink <- "#22333B"

pi_d <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-03-24/pi_digits.csv",
  show_col_types = FALSE
)

dpal <- setNames(viridisLite::turbo(10, end = 0.94), as.character(0:9))

# ---- Plot 1: are the digits uniform? ---------------------------------------------
p1_dat <- pi_d |>
  count(digit) |>
  mutate(share = n / sum(n))

p1 <- ggplot(p1_dat, aes(factor(digit), n, fill = factor(digit))) +
  geom_col(width = 0.74) +
  geom_hline(yintercept = nrow(pi_d) / 10, colour = "grey30", linetype = "22") +
  geom_text(aes(label = comma(n)), vjust = -0.6, size = 3.2, colour = "grey35") +
  scale_fill_manual(values = dpal, guide = "none") +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.1))) +
  labs(
    title    = "Each digit appears almost exactly one time in ten",
    subtitle = "Counts in the first million decimal digits; the dashed line is 100,000",
    x = "Digit", y = "Occurrences", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the running deviation --------------------------------------------------
p2_dat <- pi_d |>
  filter(digit_position <= 1e6) |>
  mutate(block = ceiling(digit_position / 1000)) |>
  count(block, digit) |>
  mutate(dev = n - 100) |>
  mutate(cum = cumsum(dev), .by = digit)

p2 <- ggplot(p2_dat, aes(block * 1000, cum, colour = factor(digit))) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "22") +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = dpal, name = "Digit") +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "A random walk of digits",
    subtitle = "Running excess of each digit over the expected one-in-ten rate",
    x = "Digit position", y = "Cumulative excess occurrences", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: which digit follows which ----------------------------------------------
p3_dat <- pi_d |>
  arrange(digit_position) |>
  mutate(next_digit = lead(digit)) |>
  filter(!is.na(next_digit)) |>
  count(digit, next_digit) |>
  mutate(dev = n - mean(n))

p3 <- ggplot(p3_dat, aes(factor(next_digit), factor(digit), fill = dev)) +
  geom_tile(colour = "white", linewidth = 0.9) +
  geom_text(aes(label = comma(n)), size = 3, colour = "grey20") +
  scale_fill_gradient2(low = "#2A6F97", mid = "grey95", high = "#A4243B",
                       midpoint = 0, guide = cbar("Deviation from the mean pair count")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0)) +
  coord_equal() +
  labs(
    title    = "Every pair of consecutive digits",
    subtitle = "Counts of each ordered pair, shaded by how far they stray from 11,111",
    x = "Second digit", y = "First digit", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 8.8, height = 9, dpi = 300, bg = "white")

# ---- Plot 4: the first ten thousand digits as a mosaic --------------------------------
p4_dat <- pi_d |>
  filter(digit_position <= 10000) |>
  mutate(col = (digit_position - 1) %% 100, row = 99 - (digit_position - 1) %/% 100)

p4 <- ggplot(p4_dat, aes(col, row, fill = factor(digit))) +
  geom_tile() +
  scale_fill_manual(values = dpal, name = "Digit") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  coord_equal() +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The first ten thousand digits of pi",
    subtitle = "Read left to right, top to bottom; one tile per digit",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot4.png", p4, width = 8, height = 9, dpi = 300, bg = "white")

# ---- Plot 5: how long until a digit repeats -------------------------------------------
p5_dat <- pi_d |>
  arrange(digit, digit_position) |>
  mutate(gap = digit_position - lag(digit_position), .by = digit) |>
  filter(!is.na(gap), gap <= 60)

p5 <- ggplot(p5_dat, aes(gap, fill = factor(digit))) +
  geom_histogram(binwidth = 1, colour = "white", linewidth = 0.1) +
  facet_wrap(~digit, nrow = 2) +
  scale_fill_manual(values = dpal, guide = "none") +
  scale_x_continuous(breaks = seq(0, 60, 20)) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.06))) +
  labs(
    title    = "How far apart the same digit falls",
    subtitle = "Gap to the next occurrence of the same digit, capped at 60 places",
    x = "Gap in digit positions", y = "Occurrences", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.8, height = 5.6, dpi = 300, bg = "white")
