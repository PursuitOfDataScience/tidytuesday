# TidyTuesday 2025-04-15 -- Palmer Penguins in Base R
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-04-15
# 344 penguins measured at Palmer Station, Antarctica, 2007-2009.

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

src  <- "Source: TidyTuesday 2025-04-15 - Palmer Penguins (Horst, Hill & Gorman)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-04-15/"
ppal <- c(Adelie = "#FF8C00", Chinstrap = "#C35BCA", Gentoo = "#0F7175")

pen <- read_csv(paste0(base, "penguins.csv"), show_col_types = FALSE)
raw <- read_csv(paste0(base, "penguins_raw.csv"), show_col_types = FALSE)

# ---- Plot 1: the classic bill plot ---------------------------------------------
p1 <- pen |>
  drop_na(bill_len, bill_dep) |>
  ggplot(aes(bill_len, bill_dep, colour = species, shape = species)) +
  geom_point(aes(size = body_mass), alpha = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.9) +
  scale_colour_manual(values = ppal, name = NULL) +
  scale_shape_manual(values = c(16, 17, 15), name = NULL) +
  scale_size_area(max_size = 6, labels = label_number(suffix = " g"),
                  name = "Body mass") +
  labs(
    title    = "Bill length against bill depth",
    subtitle = "Each species has its own line; ignore the species and the slope flips",
    x = "Bill length (mm)", y = "Bill depth (mm)", caption = src
  )

ggsave("plot1.png", p1, width = 9.2, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: four measurements, three species ---------------------------------
p2_dat <- pen |>
  pivot_longer(bill_len:body_mass, names_to = "measure", values_to = "value") |>
  drop_na(value) |>
  mutate(measure = factor(measure,
    c("bill_len", "bill_dep", "flipper_len", "body_mass"),
    c("Bill length (mm)", "Bill depth (mm)", "Flipper length (mm)",
      "Body mass (g)")))

p2 <- ggplot(p2_dat, aes(value, fct_rev(species), fill = species)) +
  geom_violin(colour = NA, alpha = 0.5, scale = "width") +
  geom_boxplot(width = 0.16, outlier.shape = NA, fill = "white", linewidth = 0.4) +
  facet_wrap(~measure, scales = "free_x") +
  scale_fill_manual(values = ppal, guide = "none") +
  labs(
    title    = "How the three species differ",
    subtitle = "Distribution of each measurement",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: who lives where -----------------------------------------------------
p3 <- pen |>
  count(island, species, sex) |>
  mutate(sex = fct_na_value_to_level(sex, "unrecorded")) |>
  ggplot(aes(n, island, fill = species, alpha = sex)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = ppal, name = NULL) +
  scale_alpha_manual(values = c(male = 1, female = 0.62, unrecorded = 0.3),
                     name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(order = 1), alpha = guide_legend(order = 2)) +
  labs(
    title    = "Which penguin lives on which island",
    subtitle = "Birds sampled per island, split by species and sex",
    x = "Penguins", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9, height = 4.8, dpi = 300, bg = "white")

# ---- Plot 4: the stable-isotope signature --------------------------------------
p4_dat <- raw |>
  transmute(species = word(Species, 1), island = Island,
            d15n = `Delta 15 N (o/oo)`, d13c = `Delta 13 C (o/oo)`,
            mass = `Body Mass (g)`) |>
  drop_na(d15n, d13c)

p4 <- ggplot(p4_dat, aes(d13c, d15n, colour = species)) +
  geom_point(aes(size = mass), alpha = 0.8) +
  stat_ellipse(linewidth = 0.8, level = 0.9) +
  scale_colour_manual(values = ppal, name = NULL) +
  scale_size_area(max_size = 6, labels = label_number(suffix = " g"),
                  name = "Body mass") +
  labs(
    title    = "Three species, three diets",
    subtitle = "Blood stable-isotope ratios with 90% ellipses",
    x = expression(delta^13*C~"(per mille)"),
    y = expression(delta^15*N~"(per mille)"), caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: the laying season ---------------------------------------------------
p5_dat <- raw |>
  transmute(species = word(Species, 1), date = `Date Egg`,
            clutch = `Clutch Completion`, island = Island) |>
  mutate(doy = yday(date), year = year(date))

p5 <- ggplot(p5_dat, aes(doy, fct_rev(factor(year)), colour = species)) +
  geom_jitter(aes(shape = clutch), height = 0.2, size = 2.4, alpha = 0.85) +
  scale_colour_manual(values = ppal, name = NULL) +
  scale_shape_manual(values = c(Yes = 16, No = 4), name = "Clutch completed") +
  scale_x_continuous(breaks = yday(as.Date(paste0("2008-11-", c(1, 8, 15, 22, 29)))),
                     labels = c("1 Nov", "8 Nov", "15 Nov", "22 Nov", "29 Nov")) +
  labs(
    title    = "When the eggs were laid",
    subtitle = "Egg date for every nest in each study season",
    x = NULL, y = "Season", caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.2, height = 5, dpi = 300, bg = "white")
