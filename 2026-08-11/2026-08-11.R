# TidyTuesday 2026-08-11 -- The Palomar Spectroscopic Survey
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-08-11
# 486 nearby galaxies classified from their nuclear emission lines.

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

theme_set(theme_tt(dark = TRUE))
src   <- "Source: TidyTuesday 2026-08-11 - Palomar spectroscopic survey of nearby galaxies"
base  <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-08-11/"
night <- "#14161C"
apal  <- c(`H II` = "#4EA5D9", LINER = "#F7B32B", Transition = "#A0E8AF",
           Seyfert = "#E4572E", Absorption = "#8367C7")

survey <- read_csv(paste0(base, "palomar_survey.csv"),        show_col_types = FALSE)
lines  <- read_csv(paste0(base, "palomar_emission_lines.csv"), show_col_types = FALSE)

gal <- survey |>
  left_join(distinct(lines, galaxy_name, .keep_all = TRUE), by = "galaxy_name") |>
  mutate(activity_type = factor(activity_type, names(apal)),
         morph = case_when(str_starts(hubble_type, "E") ~ "Elliptical",
                           str_starts(hubble_type, "S0") ~ "Lenticular",
                           str_starts(hubble_type, "SB") ~ "Barred spiral",
                           str_starts(hubble_type, "S") ~ "Spiral",
                           str_starts(hubble_type, "I") ~ "Irregular",
                           TRUE ~ "Other"))

# ---- Plot 1: the BPT diagram ------------------------------------------------------
p1_dat <- gal |>
  filter(!is.na(nii_6583), !is.na(oiii_5007), !is.na(h_beta),
         nii_6583 > 0, oiii_5007 > 0, h_beta > 0, !is.na(activity_type))

p1 <- ggplot(p1_dat, aes(log10(nii_6583), log10(oiii_5007 / h_beta))) +
  geom_point(aes(colour = activity_type, size = 10^(-0.4 * b_magnitude)),
             alpha = 0.85) +
  scale_colour_manual(values = apal, name = NULL) +
  scale_size_area(max_size = 6, guide = "none") +
  labs(
    title    = "Classifying a galaxy by its emission lines",
    subtitle = "Nitrogen against oxygen line ratios; point size is optical brightness",
    x = expression(log[10]~"[N II] 6583 flux"),
    y = expression(log[10]~"([O III] 5007 / H"*beta*")"), caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot1.png", p1, width = 9.4, height = 6.2, dpi = 300, bg = night)

# ---- Plot 2: activity by morphology -------------------------------------------------
p2 <- gal |>
  filter(!is.na(activity_type)) |>
  count(morph, activity_type) |>
  mutate(total = sum(n), .by = morph) |>
  mutate(morph = fct_reorder(morph, total)) |>
  ggplot(aes(n, morph, fill = activity_type)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = apal, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "What kind of nucleus each galaxy type has",
    subtitle = "Galaxies by Hubble morphology and nuclear activity class",
    x = "Galaxies", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot2.png", p2, width = 9.4, height = 5.2, dpi = 300, bg = night)

# ---- Plot 3: brightness against recession velocity -----------------------------------
p3_dat <- gal |> filter(helio_velocity_km_s > 0)
p3_lab <- bind_rows(slice_min(p3_dat, b_magnitude, n = 8, with_ties = FALSE),
                    slice_max(p3_dat, helio_velocity_km_s, n = 5,
                              with_ties = FALSE))

p3 <- ggplot(p3_dat, aes(helio_velocity_km_s, b_magnitude)) +
  geom_point(aes(colour = activity_type), size = 2.2, alpha = 0.8) +
  geom_text_repel(data = p3_lab, aes(label = galaxy_name), size = 2.9,
                  colour = "grey88", bg.color = night, bg.r = 0.14,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey55") +
  scale_colour_manual(values = apal, name = NULL, na.value = "grey55") +
  scale_x_log10(labels = comma) +
  scale_y_reverse() +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Nearby galaxies are the bright ones",
    subtitle = "B magnitude against heliocentric velocity; brighter is up",
    x = "Heliocentric velocity (km/s, log scale)", y = "B magnitude",
    caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot3.png", p3, width = 9.4, height = 6, dpi = 300, bg = night)

# ---- Plot 4: how fast the stars move -------------------------------------------------
p4_dat <- gal |>
  filter(!is.na(velocity_dispersion_km_s), !is.na(activity_type)) |>
  mutate(activity_type = fct_reorder(activity_type, velocity_dispersion_km_s,
                                     .fun = stats::median))

p4 <- ggplot(p4_dat, aes(velocity_dispersion_km_s, activity_type,
                         fill = activity_type)) +
  geom_violin(colour = NA, alpha = 0.5, scale = "width") +
  geom_boxplot(width = 0.14, outlier.shape = NA, fill = "grey92",
               linewidth = 0.35, colour = "grey25") +
  geom_jitter(height = 0.14, size = 1.1, alpha = 0.4, colour = "grey80") +
  scale_fill_manual(values = apal, guide = "none") +
  labs(
    title    = "Stellar velocity dispersion by nuclear class",
    subtitle = "Bigger dispersion means a more massive central bulge",
    x = "Velocity dispersion (km/s)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot4.png", p4, width = 9.2, height = 5.4, dpi = 300, bg = night)

# ---- Plot 5: reddening and electron density --------------------------------------------
p5_dat <- gal |>
  filter(!is.na(internal_reddening_ebv), !is.na(electron_density_cm3),
         electron_density_cm3 > 0)

p5 <- ggplot(p5_dat, aes(internal_reddening_ebv, electron_density_cm3)) +
  geom_point(aes(colour = activity_type, size = velocity_dispersion_km_s),
             alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey80", se = FALSE,
              linewidth = 0.9) +
  scale_colour_manual(values = apal, name = NULL, na.value = "grey55") +
  scale_size_area(max_size = 6, name = "Velocity dispersion (km/s)") +
  scale_y_log10(labels = comma) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Dust against density in galactic nuclei",
    subtitle = "Internal reddening and the electron density derived from sulphur lines",
    x = "Internal reddening E(B-V)", y = "Electron density (per cm3, log scale)",
    caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot5.png", p5, width = 9.4, height = 6.2, dpi = 300, bg = night)
