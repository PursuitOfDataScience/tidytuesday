# TidyTuesday 2026-02-24 -- Science Foundation Ireland Grants
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-02-24
# 7,269 SFI research awards, 2000-2024.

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

src <- "Source: TidyTuesday 2026-02-24 - Science Foundation Ireland grant register"
green <- "#169B62"; white <- "#8A8D91"; orange <- "#FF883E"; ink <- "#22333B"

sfi <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-02-24/sfi_grants.csv",
  show_col_types = FALSE
) |>
  mutate(start_year = year(start_date),
         months = as.numeric(end_date - start_date) / 30.44)

# ---- Plot 1: a quarter century of funding -----------------------------------------
p1 <- sfi |>
  filter(current_total_commitment > 0, start_year >= 2000, start_year <= 2024) |>
  summarise(total = sum(current_total_commitment), grants = n(),
            .by = start_year) |>
  ggplot(aes(start_year, total)) +
  geom_col(aes(fill = grants), width = 0.82) +
  scale_fill_viridis_c(option = "viridis", direction = -1,
                       guide = cbar("Grants starting that year")) +
  scale_x_continuous(breaks = seq(2000, 2024, 4)) +
  scale_y_continuous(labels = label_number(prefix = "€",
                                           scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Science Foundation Ireland commitments by start year",
    subtitle = "Total committed to grants beginning in each year",
    x = NULL, y = "Committed funding", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the institutions ----------------------------------------------------
p2_dat <- sfi |>
  filter(current_total_commitment > 0) |>
  summarise(total = sum(current_total_commitment), grants = n(),
            .by = research_body) |>
  slice_max(total, n = 22, with_ties = FALSE) |>
  mutate(research_body = fct_reorder(str_trunc(research_body, 40), total))

p2 <- ggplot(p2_dat, aes(total, research_body)) +
  geom_col(aes(fill = grants), width = 0.72) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       guide = cbar("Grants awarded")) +
  scale_x_continuous(labels = label_number(prefix = "€",
                                           scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Where SFI money goes",
    subtitle = "Total committed funding by research body",
    x = "Committed funding", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: the programmes ------------------------------------------------------
p3_dat <- sfi |>
  filter(!is.na(programme_name), current_total_commitment > 0) |>
  summarise(total = sum(current_total_commitment), grants = n(),
            median = median(current_total_commitment), .by = programme_name) |>
  slice_max(grants, n = 20, with_ties = FALSE) |>
  mutate(programme_name = fct_reorder(str_trunc(programme_name, 40), grants))

p3 <- ggplot(p3_dat, aes(grants, programme_name)) +
  geom_segment(aes(x = 0, xend = grants, yend = programme_name),
               colour = "grey85", linewidth = 0.9) +
  geom_point(aes(size = median, colour = median)) +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         trans = "log10",
                         labels = label_number(prefix = "€",
                                               scale_cut = cut_short_scale()),
                         guide = cbar("Median grant")) +
  scale_size_area(max_size = 8, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The busiest SFI programmes",
    subtitle = "Grants awarded, sized and coloured by the median award",
    x = "Grants", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: how big and how long ------------------------------------------------
p4_dat <- sfi |>
  filter(current_total_commitment > 1000, months > 0, months < 130)

p4 <- ggplot(p4_dat, aes(months, current_total_commitment)) +
  geom_hex(bins = 40) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       guide = cbar("Grants per cell")) +
  scale_x_continuous(breaks = seq(0, 120, 12)) +
  scale_y_log10(labels = label_number(prefix = "€",
                                      scale_cut = cut_short_scale())) +
  labs(
    title    = "Grant size against grant length",
    subtitle = "Committed funding on a log scale",
    x = "Months from start to end", y = "Committed funding", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: what the grants are about ---------------------------------------------
stop_words <- c("the", "and", "of", "for", "in", "to", "a", "on", "with", "an",
  "from", "by", "at", "as", "its", "new", "using", "based", "into", "sfi",
  "programme", "research", "study", "development", "supplement", "award")

p5_dat <- sfi |>
  filter(!is.na(proposal_title)) |>
  transmute(word = str_split(str_to_lower(proposal_title), "[^a-z]+")) |>
  unnest(word) |>
  filter(nchar(word) > 3, !word %in% stop_words) |>
  count(word, sort = TRUE) |>
  slice_head(n = 26) |>
  mutate(word = fct_reorder(word, n))

p5 <- ggplot(p5_dat, aes(n, word, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#BFE3CE", green, "#0A4A2E"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What Irish science proposes",
    subtitle = "Most frequent words in grant titles",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.6, height = 7, dpi = 300, bg = "white")
