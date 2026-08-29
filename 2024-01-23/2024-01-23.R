# TidyTuesday 2024-01-23 -- Educational Attainment of Young People in English Towns
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-01-23
# ONS: 1,104 English towns with attainment measures and a composite education score.

library(tidyverse)
library(scales)
library(ggridges)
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

src <- "Source: TidyTuesday 2024-01-23 - UK Office for National Statistics"
ink <- "#264653"; warm <- "#E76F51"; mid <- "#E9C46A"; cool <- "#2A9D8F"

edu <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-01-23/english_education.csv",
  show_col_types = FALSE
) |>
  filter(!is.na(rgn11nm)) |>
  mutate(town = str_remove(town11nm, " BUA$"),
         size_flag = str_replace(size_flag, "^Outer london", "Outer London"))

# ---- Plot 1: small towns, small scores ---------------------------------------
p1_dat <- edu |>
  filter(size_flag %in% c("Small Towns", "Medium Towns", "Large Towns", "City")) |>
  mutate(size_flag = factor(size_flag, c("Small Towns", "Medium Towns",
                                         "Large Towns", "City")))

p1 <- ggplot(p1_dat, aes(size_flag, education_score, fill = size_flag)) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "22") +
  geom_violin(colour = NA, alpha = 0.5, width = 0.95) +
  geom_boxplot(width = 0.16, outlier.shape = NA, fill = "white", linewidth = 0.4) +
  scale_fill_manual(values = c(`Small Towns` = warm, `Medium Towns` = mid,
                               `Large Towns` = cool, City = ink), guide = "none") +
  labs(
    title    = "The bigger the place, the lower the score",
    subtitle = "Composite educational-attainment score for young people; zero is the English average",
    x = NULL, y = "Education score", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 8.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: the coastal penalty ---------------------------------------------
p2_dat <- edu |>
  filter(!is.na(coastal_detailed)) |>
  mutate(coastal_detailed = fct_reorder(coastal_detailed, education_score))

p2 <- ggplot(p2_dat, aes(education_score, coastal_detailed, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.5, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.01) +
  geom_vline(xintercept = 0, colour = "grey45", linetype = "22") +
  scale_fill_gradient2(low = warm, mid = "grey92", high = cool, midpoint = 0,
                       guide = cbar("Education score")) +
  labs(
    title    = "Coastal towns trail their inland neighbours",
    subtitle = "Distribution of education scores by town type; the dashed line is the English average",
    x = "Education score", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: region against deprivation --------------------------------------
p3_dat <- edu |>
  filter(!is.na(income_flag), income_flag != "Cities") |>
  summarise(score = mean(education_score), n = n(), .by = c(rgn11nm, income_flag)) |>
  mutate(income_flag = factor(income_flag, c("Higher deprivation towns",
                                             "Mid deprivation towns",
                                             "Lower deprivation towns")),
         rgn11nm = fct_reorder(rgn11nm, score))

p3 <- ggplot(p3_dat, aes(income_flag, rgn11nm, fill = score)) +
  geom_tile(colour = "white", linewidth = 0.9) +
  geom_text(aes(label = number(score, accuracy = 0.1),
                colour = abs(score) > 1.8), size = 3.3, show.legend = FALSE) +
  scale_fill_gradient2(low = warm, mid = "grey95", high = cool, midpoint = 0,
                       guide = cbar("Mean education score")) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20")) +
  scale_x_discrete(expand = c(0, 0), labels = function(x) str_wrap(x, 12)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Region and deprivation, side by side",
    subtitle = "Mean education score of towns in each region and deprivation band",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 8.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: size against university entry -----------------------------------
p4_lab <- edu |>
  filter(!is.na(activity_at_age_19_full_time_higher_education)) |>
  slice_max(population_2011, n = 8, with_ties = FALSE)

p4 <- edu |>
  filter(!is.na(activity_at_age_19_full_time_higher_education)) |>
  ggplot(aes(population_2011, activity_at_age_19_full_time_higher_education)) +
  geom_point(aes(colour = university_flag), alpha = 0.55, size = 1.9) +
  geom_smooth(method = "lm", formula = y ~ x, colour = ink, linewidth = 0.9,
              fill = "grey85") +
  geom_text_repel(data = p4_lab, aes(label = town), size = 3.1, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.6, force = 4,
                  max.overlaps = Inf, seed = 9, segment.colour = "grey65") +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  scale_colour_manual(values = c(University = cool, `No university` = "grey60"),
                      name = NULL) +
  labs(
    title    = "Where 19-year-olds go into full-time higher education",
    subtitle = "Each point is an English town; population on a log scale",
    x = "Population, 2011 census", y = "Share of 19-year-olds in higher education",
    caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: the regional ladder ---------------------------------------------
p5_dat <- edu |>
  summarise(score = mean(education_score), towns = n(), .by = rgn11nm) |>
  mutate(rgn11nm = fct_reorder(rgn11nm, score))

p5 <- ggplot(p5_dat, aes(score, rgn11nm, fill = score > 0)) +
  geom_col(width = 0.66) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  geom_text(aes(label = paste0(towns, " towns"),
                hjust = if_else(score > 0, -0.12, 1.12)),
            size = 3.2, colour = "grey35") +
  scale_fill_manual(values = c(`TRUE` = cool, `FALSE` = warm), guide = "none") +
  scale_x_continuous(expand = expansion(0.18)) +
  labs(
    title    = "No simple North-South line",
    subtitle = "Mean education score of the towns in each English region",
    x = "Mean education score", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 5.6, dpi = 300, bg = "white")
