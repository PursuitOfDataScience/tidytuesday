# TidyTuesday 2024-07-09 -- David Robinson's TidyTuesday Functions
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-07-09
# Every function call in 112 of David Robinson's TidyTuesday screencast scripts.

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

src <- "Source: TidyTuesday 2024-07-09 - functions used in David Robinson's screencasts"
ink <- "#1D3461"; pop <- "#F26419"; sea <- "#2F9C95"; grape <- "#7B2D8E"

drob <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-07-09/drob_funs.csv",
  show_col_types = FALSE
)

top_pkgs <- drob |> count(pkgs, sort = TRUE) |> slice_head(n = 8) |> pull(pkgs)
ppal <- setNames(c("#1D3461", "#F26419", "#2F9C95", "#7B2D8E", "#E3B505",
                   "#C1436A", "#4C9F70", "#8D8D92"), top_pkgs)

# ---- Plot 1: the functions he reaches for ------------------------------------
p1_dat <- drob |>
  count(funs, pkgs, sort = TRUE) |>
  slice_head(n = 28) |>
  mutate(pkg = if_else(pkgs %in% top_pkgs, pkgs, "other"),
         funs = fct_reorder(funs, n))

p1 <- ggplot(p1_dat, aes(n, funs, fill = pkg)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(ppal, other = "grey70"), name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The 28 functions David Robinson types most",
    subtitle = "Calls counted across 112 screencast scripts",
    x = "Times called", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.4, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 2: the packages behind them ----------------------------------------
p2_dat <- drob |>
  count(pkgs) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(share = n / nrow(drob), pkgs = fct_reorder(pkgs, n))

p2 <- ggplot(p2_dat, aes(share, pkgs)) +
  geom_segment(aes(x = 0, xend = share, yend = pkgs), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = share), size = 4.6) +
  scale_colour_gradient(low = "#A8C0D8", high = ink, guide = "none") +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Where those calls come from",
    subtitle = "Share of all 13,901 calls attributed to each package",
    x = "Share of all function calls", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 3: a very long tail --------------------------------------------------
p3_dat <- drob |>
  count(funs, sort = TRUE) |>
  mutate(rank = row_number(), cum = cumsum(n) / sum(n))

p3_lab <- p3_dat |> filter(rank %in% c(1, 5, 20, 100, 300, nrow(p3_dat)))

p3 <- ggplot(p3_dat, aes(rank, n)) +
  geom_line(colour = ink, linewidth = 1) +
  geom_point(data = p3_lab, colour = pop, size = 2.8) +
  geom_text_repel(data = p3_lab, aes(label = paste0(funs, "()")), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.5, force = 4, seed = 2, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_x_log10() +
  scale_y_log10(labels = comma) +
  labs(
    title    = "A handful of functions do most of the work",
    subtitle = "Call count against usage rank, both axes on log scales",
    x = "Rank of the function", y = "Times called", caption = src
  )

ggsave("plot3.png", p3, width = 9, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: how big is a screencast script ----------------------------------
p4_dat <- drob |>
  summarise(calls = n(), distinct_funs = n_distinct(funs), .by = contents)

p4 <- ggplot(p4_dat, aes(calls, distinct_funs)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(colour = sea, size = 2.8, alpha = 0.85) +
  geom_text_repel(data = slice_max(p4_dat, calls, n = 6, with_ties = FALSE),
                  aes(label = str_remove(contents, "\\.Rmd$")), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 5, seed = 5, max.overlaps = Inf,
                  segment.colour = "grey65") +
  labs(
    title    = "Longer scripts use a wider vocabulary",
    subtitle = "Distinct functions against total calls, one point per screencast file",
    x = "Function calls in the script", y = "Distinct functions used", caption = src
  )

ggsave("plot4.png", p4, width = 9, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: package mix, script by script -----------------------------------
p5_dat <- drob |>
  mutate(pkg = if_else(pkgs %in% top_pkgs, pkgs, "other")) |>
  count(contents, pkg) |>
  mutate(share = n / sum(n), total = sum(n), .by = contents) |>
  filter(contents %in% head(unique(contents[order(-total)]), 40))

p5 <- ggplot(p5_dat, aes(share, fct_reorder(contents, total), fill = pkg)) +
  geom_col(width = 0.85) +
  scale_fill_manual(values = c(ppal, other = "grey70"), name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Every screencast is mostly ggplot and dplyr",
    subtitle = "Package mix of the 40 longest scripts",
    x = "Share of the script's calls", y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_text(size = rel(0.55)))

ggsave("plot5.png", p5, width = 9.8, height = 7.6, dpi = 300, bg = "white")
