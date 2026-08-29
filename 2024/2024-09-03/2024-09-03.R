# TidyTuesday 2024-09-03 -- Stack Overflow Annual Developer Survey 2024
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-09-03
# 65,437 single-response answers, with a crosswalk from codes to labels.

library(tidyverse)
library(scales)
library(ggridges)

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

src  <- "Source: TidyTuesday 2024-09-03 - Stack Overflow Annual Developer Survey 2024"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-09-03/"
so <- "#F48024"; ink <- "#242729"; sky <- "#3E7CB1"; leaf <- "#4F772D"

resp <- read_csv(paste0(base, "stackoverflow_survey_single_response.csv"),
                 show_col_types = FALSE)
qs   <- read_csv(paste0(base, "stackoverflow_survey_questions.csv"),
                 show_col_types = FALSE)
cw   <- read_csv(paste0(base, "qname_levels_single_response_crosswalk.csv"),
                 show_col_types = FALSE)

lab <- function(q) {
  key <- cw |> filter(qname == q) |> select(level, label)
  setNames(key$label, key$level)
}

# ---- Plot 1: who answered ------------------------------------------------------
# The crosswalk numbers levels alphabetically, so put the age bands back in order.
age_order <- c("Under 18 years old", "18-24 years old", "25-34 years old",
               "35-44 years old", "45-54 years old", "55-64 years old",
               "65 years or older", "Prefer not to say")
age_lab <- lab("age")
p1 <- resp |>
  count(age) |>
  mutate(label = factor(age_lab[as.character(age)], rev(age_order)),
         label = fct_relabel(label, ~ str_remove(.x, " years old"))) |>
  ggplot(aes(n, label, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradient(low = "#FBD3A5", high = so, guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Who filled in the 2024 developer survey",
    subtitle = "Respondents by age band",
    x = "Respondents", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.6, height = 5, dpi = 300, bg = "white")

# ---- Plot 2: the AI question --------------------------------------------------
sent_lab   <- lab("ai_sent")
sent_order <- c("Very favorable", "Favorable", "Indifferent", "Unsure",
                "Unfavorable", "Very unfavorable")
sent_cols  <- setNames(c("#1A7A4C", "#7FBF7B", "#D9D9D9", "#C7C7C7",
                         "#F4A582", "#B2182B"), sent_order)

p2_dat <- resp |>
  filter(!is.na(ai_sent), !is.na(dev_type)) |>
  mutate(dev = lab("dev_type")[as.character(dev_type)],
         sentiment = factor(sent_lab[as.character(ai_sent)], sent_order)) |>
  add_count(dev) |>
  filter(n >= 800) |>
  count(dev, sentiment) |>
  mutate(share = n / sum(n), .by = dev) |>
  mutate(dev = fct_reorder(str_trunc(dev, 40), share * (sentiment == "Very favorable"), sum))

p2 <- ggplot(p2_dat, aes(share, dev, fill = sentiment)) +
  geom_col(width = 0.74) +
  scale_fill_manual(values = sent_cols, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "How developers feel about AI tools",
    subtitle = "Sentiment towards AI in the workflow, by role",
    x = "Share of respondents in the role", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: experience against pay -------------------------------------------
p3_dat <- resp |>
  filter(!is.na(converted_comp_yearly), converted_comp_yearly > 1000,
         converted_comp_yearly < 5e5, !is.na(years_code_pro))

p3 <- ggplot(p3_dat, aes(years_code_pro, converted_comp_yearly)) +
  geom_hex(bins = 40) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), colour = so,
              linewidth = 1, se = FALSE) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Respondents per cell")) +
  scale_y_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  labs(
    title    = "Pay against professional experience",
    subtitle = "Annual compensation in USD, log scale, trimmed to $1k-$500k",
    x = "Years coding professionally", y = "Annual compensation", caption = src
  )

ggsave("plot3.png", p3, width = 9.2, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: who uses R --------------------------------------------------------
p4_dat <- resp |>
  filter(!is.na(r_used), !is.na(dev_type)) |>
  mutate(dev = lab("dev_type")[as.character(dev_type)]) |>
  summarise(share = mean(r_used), n = n(), .by = dev) |>
  filter(n >= 250) |>
  mutate(dev = fct_reorder(str_trunc(dev, 42), share))

p4 <- ggplot(p4_dat, aes(share, dev)) +
  geom_segment(aes(x = 0, xend = share, yend = dev), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = n, colour = share)) +
  scale_colour_gradient(low = "#B7CDEA", high = sky, guide = "none") +
  scale_size_area(max_size = 7, labels = comma, name = "Respondents in the role") +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Which developers use R",
    subtitle = "Share of each role reporting they used R in the past year",
    x = "Share using R", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.2, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: pay across the biggest countries ---------------------------------
p5_dat <- resp |>
  filter(!is.na(converted_comp_yearly), converted_comp_yearly > 1000,
         converted_comp_yearly < 5e5, !is.na(country)) |>
  add_count(country) |>
  filter(n >= 300) |>
  mutate(country = str_trunc(str_remove(country, " of Great Britain and Northern Ireland"), 30),
         country = fct_reorder(country, converted_comp_yearly, median))

p5 <- ggplot(p5_dat, aes(converted_comp_yearly, country, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 2, colour = "white", linewidth = 0.3,
                               rel_min_height = 0.008) +
  scale_fill_viridis_c(option = "inferno", direction = -1, trans = "log10",
                       labels = label_dollar(scale_cut = cut_short_scale()),
                       guide = cbar("Annual compensation")) +
  scale_x_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  labs(
    title    = "Developer pay, country by country",
    subtitle = "Countries with at least 300 usable salary responses, log scale",
    x = "Annual compensation (USD)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.4, height = 8, dpi = 300, bg = "white")
