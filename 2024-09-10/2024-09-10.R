# TidyTuesday 2024-09-10 -- College Admissions Income
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-09-10
# Opportunity Insights: attendance rates at 139 US colleges by parental income.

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

src <- "Source: TidyTuesday 2024-09-10 - Opportunity Insights, College Admissions"
ivy <- "#5C1A1B"; pub <- "#2A6F97"; warm <- "#E9A03C"; cool <- "#4F772D"
tpal <- c(`Ivy Plus` = "#5C1A1B", `Other elite schools (public and private)` = "#A44A3F",
          `Highly selective private` = "#E9A03C", `Highly selective public` = "#4F772D",
          `Selective private` = "#7B4B94", `Selective public` = "#2A6F97")

ca <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-09-10/college_admissions.csv",
  show_col_types = FALSE
) |>
  mutate(par_income_lab = fct_reorder(par_income_lab, par_income_bin),
         tier = factor(tier, names(tpal)))

# ---- Plot 1: the attendance gradient -----------------------------------------
p1 <- ca |>
  filter(!is.na(attend)) |>
  summarise(attend = mean(attend), .by = c(tier, par_income_lab)) |>
  ggplot(aes(par_income_lab, attend, colour = tier, group = tier)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = tpal, name = NULL,
                      labels = function(x) str_wrap(x, 24)) +
  scale_y_continuous(labels = label_percent(accuracy = 0.1)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Rich children attend elite colleges far more often",
    subtitle = "Mean attendance rate per parental-income bin, by tier of college",
    x = "Parental income percentile bin", y = "Attendance rate", caption = src
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plot1.png", p1, width = 9.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 2: relative attendance, conditional on the same test scores --------
p2_dat <- ca |>
  filter(!is.na(rel_attend)) |>
  summarise(rel = median(rel_attend), .by = c(tier, par_income_lab))

p2 <- ggplot(p2_dat, aes(par_income_lab, tier, fill = rel)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_gradient2(low = pub, mid = "grey95", high = ivy, midpoint = 1,
                       trans = "log2", breaks = c(0.25, 0.5, 1, 2, 4),
                       guide = cbar("Attendance relative to the average applicant")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0), labels = function(x) str_wrap(x, 22)) +
  labs(
    title    = "Who is over-represented, and where",
    subtitle = "Median relative attendance rate; 1 means as likely as the average student",
    x = "Parental income percentile bin", y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plot2.png", p2, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: the top-1% tilt, college by college -----------------------------
p3_dat <- ca |>
  filter(par_income_lab %in% c("0-20", "Top 1")) |>
  select(name, tier, public, par_income_lab, rel_attend) |>
  pivot_wider(names_from = par_income_lab, values_from = rel_attend) |>
  drop_na() |>
  mutate(ratio = `Top 1` / `0-20`) |>
  slice_max(ratio, n = 24) |>
  mutate(name = fct_reorder(str_trunc(name, 36), ratio))

p3 <- ggplot(p3_dat, aes(y = name)) +
  geom_segment(aes(x = `0-20`, xend = `Top 1`, yend = name), colour = "grey82",
               linewidth = 1.1) +
  geom_point(aes(x = `0-20`, colour = "Bottom 20% of parental income"), size = 3) +
  geom_point(aes(x = `Top 1`, colour = "Top 1% of parental income"), size = 3) +
  scale_colour_manual(values = c(`Bottom 20% of parental income` = pub,
                                 `Top 1% of parental income` = ivy), name = NULL) +
  scale_x_log10() +
  labs(
    title    = "The 24 colleges with the steepest income tilt",
    subtitle = "Relative attendance rate of the poorest fifth and the richest 1%, log scale",
    x = "Attendance relative to the average student", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.6, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: public against private -------------------------------------------
p4_dat <- ca |>
  filter(!is.na(attend)) |>
  mutate(sector = if_else(public, "Public", "Private"))

p4 <- ggplot(p4_dat, aes(par_income_bin, attend, colour = sector)) +
  geom_point(alpha = 0.28, size = 1.3) +
  geom_smooth(method = "loess", formula = y ~ x, se = TRUE, linewidth = 1.1) +
  facet_wrap(~sector) +
  scale_colour_manual(values = c(Public = pub, Private = ivy), guide = "none") +
  scale_y_log10(labels = label_percent(accuracy = 0.001)) +
  labs(
    title    = "Public and private colleges, same story",
    subtitle = "Attendance rate against the midpoint of each parental-income bin, log scale",
    x = "Parental income percentile", y = "Attendance rate", caption = src
  )

ggsave("plot4.png", p4, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: does the SAT explain it? ----------------------------------------
p5_dat <- ca |>
  filter(!is.na(rel_attend), !is.na(rel_att_cond_app)) |>
  summarise(overall = median(rel_attend), cond_app = median(rel_att_cond_app),
            .by = par_income_lab) |>
  pivot_longer(c(overall, cond_app), names_to = "measure", values_to = "value") |>
  mutate(measure = factor(measure, c("overall", "cond_app"),
                          c("Relative attendance", "Relative attendance, given an application")))

p5 <- ggplot(p5_dat, aes(par_income_lab, value, colour = measure, group = measure)) +
  geom_hline(yintercept = 1, colour = "grey70", linetype = "22") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.4) +
  scale_colour_manual(values = c(ivy, cool), name = NULL) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Applying is most of the gap, but not all of it",
    subtitle = "Median relative attendance, before and after conditioning on applying",
    x = "Parental income percentile bin", y = "Relative to the average student",
    caption = src
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plot5.png", p5, width = 9.4, height = 6, dpi = 300, bg = "white")
