# TidyTuesday 2026-07-14 -- Many Penguins
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-07-14
# Morphometric measurements of 93 birds across all eighteen penguin species.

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

src <- "Source: TidyTuesday 2026-07-14 - {manypenguins} morphometrics"
gpal <- c(Aptenodytes = "#264653", Eudyptes = "#E76F51", Eudyptula = "#3E7CB1",
          Megadyptes = "#8367C7", Pygoscelis = "#2A9D8F", Spheniscus = "#E9C46A")

pen <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-07-14/many_penguins.csv",
  show_col_types = FALSE
) |>
  rename(beak_len = `beak.length_culmen`, beak_width = `beak.width`,
         beak_depth = `beak.depth`, tarsus = `tarsus.length`,
         wing = `wing.length`, tail = `tail.length`,
         hwi = `hand-wing.index`) |>
  mutate(genus = factor(genus, names(gpal)))

# ---- Plot 1: beak shape across the family -----------------------------------------
p1 <- ggplot(pen, aes(beak_len, beak_depth)) +
  geom_point(aes(colour = genus, size = wing), alpha = 0.85) +
  geom_text_repel(data = distinct(pen, shortname, .keep_all = TRUE),
                  aes(label = shortname), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.55, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65",
                  fontface = "italic") +
  scale_colour_manual(values = gpal, name = NULL) +
  scale_size_area(max_size = 7, labels = label_number(suffix = " mm"),
                  name = "Wing length") +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Beak length against beak depth",
    subtitle = "One point per measured bird; labels mark each species once",
    x = "Culmen length (mm)", y = "Beak depth (mm)", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: the size of a penguin --------------------------------------------------
p2_dat <- pen |>
  select(shortname, genus, beak_len, beak_width, beak_depth, tarsus, wing,
         tail) |>
  pivot_longer(-c(shortname, genus), names_to = "measure", values_to = "mm") |>
  filter(!is.na(mm)) |>
  mutate(measure = factor(measure,
    c("beak_len", "beak_width", "beak_depth", "tarsus", "wing", "tail"),
    c("Culmen length", "Beak width", "Beak depth", "Tarsus", "Wing", "Tail")))

p2 <- ggplot(p2_dat, aes(mm, fct_rev(genus), fill = genus)) +
  geom_boxplot(width = 0.6, outlier.shape = NA, alpha = 0.6, linewidth = 0.35,
               colour = "grey30") +
  geom_jitter(height = 0.14, size = 1.1, alpha = 0.5, colour = "grey25") +
  facet_wrap(~measure, scales = "free_x") +
  scale_fill_manual(values = gpal, guide = "none") +
  labs(
    title    = "Six measurements, six genera",
    subtitle = "Every measured bird",
    x = "Millimetres", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: wing shape ---------------------------------------------------------------
p3_dat <- pen |> filter(!is.na(hwi), !is.na(wing))

p3 <- ggplot(p3_dat, aes(wing, hwi)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = genus, shape = sex), size = 3, alpha = 0.9) +
  geom_text_repel(data = distinct(p3_dat, shortname, .keep_all = TRUE),
                  aes(label = shortname), size = 2.8, colour = "grey25",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 6,
                  seed = 4, max.overlaps = Inf, segment.colour = "grey65",
                  fontface = "italic") +
  scale_colour_manual(values = gpal, name = NULL) +
  scale_shape_manual(values = c(F = 16, M = 17, U = 4), name = NULL,
                     labels = c(F = "Female", M = "Male", U = "Unknown")) +
  guides(colour = guide_legend(nrow = 1, order = 1),
         shape = guide_legend(nrow = 1, order = 2)) +
  labs(
    title    = "Wing length against hand-wing index",
    subtitle = "A flightless family still varies in wing shape",
    x = "Wing length (mm)", y = "Hand-wing index", caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the species ladder ----------------------------------------------------------
p4_dat <- pen |>
  summarise(beak = mean(beak_len), n = n(), genus = first(genus),
            wing = mean(wing, na.rm = TRUE), .by = shortname) |>
  mutate(shortname = fct_reorder(shortname, beak))

p4 <- ggplot(p4_dat, aes(beak, shortname)) +
  geom_segment(aes(x = min(beak), xend = beak, yend = shortname),
               colour = "grey85", linewidth = 0.9) +
  geom_point(aes(colour = genus, size = n)) +
  scale_colour_manual(values = gpal, name = NULL) +
  scale_size_area(max_size = 6, breaks = c(2, 5, 10), name = "Birds measured") +
  scale_x_continuous(labels = label_number(suffix = " mm"),
                     expand = expansion(c(0.02, 0.06))) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Mean culmen length by species",
    subtitle = "All eighteen penguin species",
    x = "Mean culmen length", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(face = "italic"))

ggsave("plot4.png", p4, width = 9, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: what was measured, and what was missed -----------------------------------------
p5_dat <- pen |>
  select(shortname, beak_len:tail) |>
  pivot_longer(-shortname, names_to = "measure", values_to = "v") |>
  summarise(coverage = mean(!is.na(v)), .by = c(shortname, measure)) |>
  mutate(measure = str_replace_all(measure, "[._]", " "),
         shortname = fct_reorder(shortname, coverage, sum))

p5 <- ggplot(p5_dat, aes(measure, shortname, fill = coverage)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "mako", direction = -1, labels = percent,
                       guide = cbar("Share of birds measured")) +
  scale_x_discrete(expand = c(0, 0), labels = function(x) str_wrap(x, 10)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Which measurements exist for which species",
    subtitle = "Share of each species' birds with the measurement recorded",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_text(face = "italic", size = rel(0.8)))

ggsave("plot5.png", p5, width = 9.6, height = 6.4, dpi = 300, bg = "white")
