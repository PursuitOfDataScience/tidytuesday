# TidyTuesday 2024-04-02 -- Du Bois Visualization Challenge 2024, Week 10
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-04-02
# Occupations of Black college graduates, from W.E.B. Du Bois's 1900 Paris exhibit.
# Plots use the Du Bois palette: crimson, gold, tan, brown, green and black on parchment.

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

src   <- "Source: TidyTuesday 2024-04-02 - Du Bois Visualization Challenge 2024, week 10"
paper <- "#E9DCC9"
dubois <- c("Teachers" = "#DC143C", "Ministers" = "#00AA00", "Government Service" = "#4682B4",
            "Business" = "#D2B48C", "Other Professions" = "#FFD700", "House Wives" = "#654321")

theme_dubois <- function(grid = "xy", ...) {
  th <- theme_tt(grid = grid, ...) +
    theme(plot.background  = element_rect(fill = paper, colour = NA),
          panel.background = element_rect(fill = paper, colour = NA),
          plot.title       = element_text(face = "bold", colour = "#2B1B12"),
          plot.subtitle    = element_text(colour = "#5A4636"),
          plot.caption     = element_text(colour = "#7A6A58"),
          axis.text        = element_text(colour = "#5A4636"),
          axis.title       = element_text(colour = "#5A4636"))
  if (grid != "none")
    th <- th + theme(panel.grid.major = element_line(colour = "#D3C3AA", linewidth = 0.3))
  if (grid == "x") th <- th + theme(panel.grid.major.y = element_blank())
  if (grid == "y") th <- th + theme(panel.grid.major.x = element_blank())
  th + theme(axis.ticks = element_blank())
}

occ <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-04-02/dubois_week10.csv",
  show_col_types = FALSE
) |>
  mutate(Occupation = factor(Occupation, names(dubois)),
         share = Percentage / 100)

# ---- Plot 1: the original ranking --------------------------------------------
p1 <- occ |>
  mutate(Occupation = fct_reorder(Occupation, Percentage)) |>
  ggplot(aes(Percentage, Occupation, fill = Occupation)) +
  geom_col(width = 0.62, colour = "#2B1B12", linewidth = 0.3) +
  geom_text(aes(label = paste0(Percentage, "%")), hjust = -0.18, size = 3.9,
            colour = "#2B1B12") +
  scale_fill_manual(values = dubois, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.16))) +
  labs(
    title    = "Occupations of Black college graduates, 1900",
    subtitle = "Share of graduates in each occupation, from Du Bois's Paris exhibit",
    x = "Share of graduates (%)", y = NULL, caption = src
  ) +
  theme_dubois(grid = "x")

ggsave("plot1.png", p1, width = 8.4, height = 5, dpi = 300, bg = paper)

# ---- Plot 2: Du Bois drew pies -----------------------------------------------
p2_dat <- occ |>
  arrange(desc(Percentage)) |>
  mutate(Occupation = fct_inorder(Occupation),
         end = cumsum(share), start = lag(end, default = 0),
         mid = (start + end) / 2)

p2 <- ggplot(p2_dat, aes(x = 1.35, y = share, fill = Occupation)) +
  geom_col(width = 0.9, colour = paper, linewidth = 1.2) +
  geom_text(aes(x = 1.35, y = 1 - mid, label = paste0(Percentage, "%")),
            colour = "white", size = 3.5, fontface = "bold") +
  coord_polar(theta = "y", direction = -1) +
  xlim(0.3, 1.85) +
  scale_fill_manual(values = dubois, name = NULL) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The same figures, drawn as a ring",
    subtitle = "Each segment is one occupation's share of Black college graduates",
    x = NULL, y = NULL, caption = src
  ) +
  theme_dubois(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot2.png", p2, width = 8, height = 6.4, dpi = 300, bg = paper)

# ---- Plot 3: one square per graduate in a hundred ----------------------------
p3_dat <- occ |>
  mutate(n = round(Percentage)) |>
  uncount(n) |>
  mutate(i = row_number() - 1) |>
  mutate(col = i %% 10, row = 9 - i %/% 10)

p3 <- ggplot(p3_dat, aes(col, row, fill = Occupation)) +
  geom_tile(colour = paper, linewidth = 1.4, width = 0.94, height = 0.94) +
  scale_fill_manual(values = dubois, name = NULL) +
  coord_equal() +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "One hundred graduates",
    subtitle = "Each square is one graduate in a hundred",
    x = NULL, y = NULL, caption = src
  ) +
  theme_dubois(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot3.png", p3, width = 7.4, height = 8.6, dpi = 300, bg = paper)

# ---- Plot 4: the long tail ----------------------------------------------------
p4 <- occ |>
  mutate(Occupation = fct_reorder(Occupation, Percentage)) |>
  ggplot(aes(Percentage, Occupation)) +
  geom_segment(aes(x = 1.5, xend = Percentage, yend = Occupation, colour = Occupation),
               linewidth = 2, lineend = "round") +
  geom_point(aes(colour = Occupation), size = 8) +
  geom_text(aes(label = Percentage), colour = "white", size = 3, fontface = "bold") +
  scale_colour_manual(values = dubois, guide = "none") +
  scale_x_log10(limits = c(1.5, 75), breaks = c(2, 5, 10, 20, 50),
                labels = function(x) paste0(x, "%")) +
  labs(
    title    = "Teaching dwarfs everything else",
    subtitle = "Same shares on a logarithmic axis, so the small professions stay readable",
    x = "Share of graduates (log scale)", y = NULL, caption = src
  ) +
  theme_dubois(grid = "x")

ggsave("plot4.png", p4, width = 8.4, height = 5, dpi = 300, bg = paper)

# ---- Plot 5: the whole profession in one bar ---------------------------------
p5 <- p2_dat |>
  ggplot(aes(x = share, y = "1900", fill = Occupation)) +
  geom_col(width = 0.45, colour = paper, linewidth = 1.2) +
  geom_text(aes(label = if_else(share >= 0.1,
                                paste0(Occupation, "\n", Percentage, "%"), "")),
            position = position_stack(vjust = 0.5), colour = "white",
            size = 3.1, fontface = "bold", lineheight = 0.95) +
  scale_fill_manual(values = dubois, name = NULL) +
  guides(fill = guide_legend(nrow = 2)) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "The whole graduating class, end to end",
    subtitle = "Every Black college graduate of 1900, sorted by occupation",
    x = "Share of graduates", y = NULL, caption = src
  ) +
  theme_dubois(grid = "none") +
  theme(axis.text.y = element_blank())

ggsave("plot5.png", p5, width = 11, height = 4.4, dpi = 300, bg = paper)
