# TidyTuesday 2024-02-20 -- R Consortium ISC Grants
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-02-20
# 85 grants awarded by the R Consortium Infrastructure Steering Committee, 2016-2023.

library(tidyverse)
library(scales)
library(ggrepel)
library(ggbeeswarm)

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

src <- "Source: TidyTuesday 2024-02-20 - R Consortium ISC grant programme"
rblue <- "#1F65B7"; rgrey <- "#5B6C7A"; rgold <- "#E9A03C"

isc <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-02-20/isc_grants.csv",
  show_col_types = FALSE
) |>
  mutate(cycle = if_else(group == 1, "Spring call", "Autumn call"))

# ---- Plot 1: money out of the door -------------------------------------------
p1 <- isc |>
  summarise(funded = sum(funded), grants = n(), .by = c(year, cycle)) |>
  ggplot(aes(year, funded, fill = cycle)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = grants), position = position_stack(vjust = 0.5),
            colour = "white", size = 3.3, fontface = "bold") +
  scale_fill_manual(values = c(`Spring call` = rblue, `Autumn call` = rgold), name = NULL) +
  scale_x_continuous(breaks = 2016:2023) +
  scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Eight years of ISC grants",
    subtitle = "Total awarded per funding round; numbers inside the bars are grant counts",
    x = NULL, y = "Awarded", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 8.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the size of an ISC grant ----------------------------------------
p2 <- isc |>
  filter(funded > 0) |>
  ggplot(aes(funded)) +
  geom_histogram(bins = 22, fill = rblue, colour = "white", linewidth = 0.3) +
  geom_vline(xintercept = median(isc$funded[isc$funded > 0]), colour = rgold,
             linewidth = 1) +
  annotate("text", x = median(isc$funded[isc$funded > 0]) * 1.08,
           y = Inf, vjust = 1.8, hjust = 0, size = 3.4, colour = rgold,
           label = paste0("median ", dollar(median(isc$funded[isc$funded > 0])))) +
  scale_x_continuous(labels = label_dollar(scale_cut = cut_short_scale())) +
  scale_y_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Most awards are small",
    subtitle = "Distribution of grant sizes across the 85 funded proposals",
    x = "Amount awarded", y = "Grants", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 8.6, height = 5, dpi = 300, bg = "white")

# ---- Plot 3: the repeat proposers --------------------------------------------
p3_dat <- isc |>
  summarise(total = sum(funded), grants = n(), .by = proposed_by) |>
  slice_max(total, n = 20, with_ties = FALSE) |>
  mutate(proposed_by = fct_reorder(proposed_by, total))

p3 <- ggplot(p3_dat, aes(total, proposed_by)) +
  geom_segment(aes(x = 0, xend = total, yend = proposed_by), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = grants), colour = rblue) +
  scale_size_area(max_size = 7, breaks = c(1, 3, 6), name = "Grants awarded") +
  scale_x_continuous(labels = label_dollar(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Who the ISC has funded most",
    subtitle = "Total awarded to each proposer, 2016-2023",
    x = "Total awarded", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: every grant, year by year ---------------------------------------
big <- isc |> slice_max(funded, n = 8, with_ties = FALSE)

p4 <- ggplot(isc, aes(factor(year), funded)) +
  geom_quasirandom(aes(colour = cycle), width = 0.28, size = 2.8, alpha = 0.9) +
  geom_text_repel(data = big, aes(label = str_trunc(title, 40)), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.6, force = 5, max.overlaps = Inf, seed = 3,
                  segment.colour = "grey65") +
  scale_colour_manual(values = c(`Spring call` = rblue, `Autumn call` = rgold), name = NULL) +
  scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale()),
                     expand = expansion(0.12)) +
  labs(
    title    = "Every ISC grant, plotted",
    subtitle = "One point per funded proposal; the eight largest are named",
    x = NULL, y = "Amount awarded", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9.8, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: what the R Consortium pays for ----------------------------------
stop_words <- c("the", "and", "for", "with", "this", "that", "will", "from", "are",
  "its", "into", "our", "can", "has", "have", "been", "was", "were", "such", "also",
  "these", "their", "which", "more", "than", "not", "but", "all", "any", "use",
  "used", "using", "one", "two", "project", "proposal", "aims", "aim", "provide",
  "based", "many", "would", "each", "other", "well", "make", "new", "how", "who",
  "when", "where", "very", "most", "some", "there", "them", "they", "you", "your")

p5_dat <- isc |>
  transmute(word = str_split(str_to_lower(summary), "[^a-z]+")) |>
  unnest(word) |>
  filter(nchar(word) > 2, !word %in% stop_words) |>
  count(word, sort = TRUE) |>
  slice_head(n = 24) |>
  mutate(word = fct_reorder(word, n))

p5 <- ggplot(p5_dat, aes(n, word, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradient(low = "#B7CDEA", high = rblue, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The language of an ISC proposal",
    subtitle = "Most frequent words in the 85 grant summaries",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.4, height = 6.8, dpi = 300, bg = "white")
