# TidyTuesday 2026-03-03 -- Hermann's Tortoises
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-03-03
# Sixteen years of body-condition measurements and 53 clutch records.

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

src  <- "Source: TidyTuesday 2026-03-03 - Hermann's tortoise monitoring data"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-03-03/"
shell <- "#7F5539"; grass <- "#4F772D"; sky <- "#3E7CB1"; sand <- "#E9C46A"
lpal <- c(Plateau = grass, Konjsko = shell, Beach = sand)

clutch <- read_csv(paste0(base, "clutch_size_cleaned.csv"), show_col_types = FALSE)
body   <- read_csv(paste0(base, "tortoise_body_condition_cleaned.csv"),
                   show_col_types = FALSE) |>
  mutate(sex = factor(sex, c("f", "m"), c("Female", "Male")),
         locality = factor(locality, names(lpal)))

# ---- Plot 1: how a tortoise is built ------------------------------------------------
p1 <- ggplot(body, aes(straight_carapace_length_mm, body_mass_grams)) +
  geom_hex(bins = 44) +
  geom_smooth(aes(colour = sex), method = "lm", formula = y ~ x, se = FALSE,
              linewidth = 1) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Measurements per cell")) +
  scale_colour_manual(values = c(Female = "#C1436A", Male = sky), name = NULL) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Shell length against body mass",
    subtitle = "10,174 measurements of Hermann's tortoises",
    x = "Straight carapace length (mm)", y = "Body mass (g)", caption = src
  )

ggsave("plot1.png", p1, width = 9.2, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: condition through the years ---------------------------------------------
p2 <- body |>
  summarise(bci = median(body_condition_index), n = n(),
            .by = c(year, locality, season)) |>
  filter(n >= 15) |>
  ggplot(aes(year, bci, colour = locality)) +
  geom_line(linewidth = 1) +
  geom_point(aes(size = n)) +
  facet_wrap(~season, ncol = 1) +
  scale_colour_manual(values = lpal, name = NULL) +
  scale_size_area(max_size = 5, name = "Tortoises measured") +
  scale_x_continuous(breaks = seq(2008, 2023, 3)) +
  labs(
    title    = "Body condition over sixteen years",
    subtitle = "Median body condition index by site and season",
    x = NULL, y = "Body condition index", caption = src
  )

ggsave("plot2.png", p2, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: males, females and sites --------------------------------------------------
p3 <- body |>
  ggplot(aes(body_condition_index, locality, fill = sex)) +
  geom_violin(colour = NA, alpha = 0.5, scale = "width",
              position = position_dodge(width = 0.75)) +
  geom_boxplot(width = 0.12, outlier.shape = NA, linewidth = 0.35,
               position = position_dodge(width = 0.75), colour = "grey25",
               show.legend = FALSE) +
  scale_fill_manual(values = c(Female = "#C1436A", Male = sky), name = NULL) +
  labs(
    title    = "Condition by sex and site",
    subtitle = "Distribution of the body condition index",
    x = "Body condition index", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 4: bigger mothers, bigger clutches ------------------------------------------
p4 <- ggplot(clutch, aes(straight_carapace_length_mm, eggs)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.9) +
  geom_point(aes(colour = locality, size = body_mass_grams), alpha = 0.9) +
  scale_colour_manual(values = lpal, name = NULL) +
  scale_size_area(max_size = 8, labels = comma, name = "Body mass (g)") +
  scale_y_continuous(breaks = 1:11) +
  labs(
    title    = "Clutch size grows with the mother",
    subtitle = "Eggs laid against the female's carapace length",
    x = "Straight carapace length (mm)", y = "Eggs in the clutch", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: how often each tortoise was seen ------------------------------------------
p5_dat <- body |>
  summarise(sightings = n(), years = n_distinct(year), locality = locality[1],
            sex = sex[1], .by = individual)

p5 <- ggplot(p5_dat, aes(sightings, fill = locality)) +
  geom_histogram(binwidth = 1, colour = "white", linewidth = 0.2) +
  facet_wrap(~sex, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = lpal, name = NULL) +
  scale_x_continuous(breaks = seq(0, 40, 5)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "How often a tortoise turns up again",
    subtitle = "Number of times each marked individual was measured",
    x = "Measurements of the same individual", y = "Tortoises", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.2, height = 5.8, dpi = 300, bg = "white")
