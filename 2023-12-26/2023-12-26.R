# TidyTuesday 2023-12-26 -- R Package Structure
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-12-26
# A November 2022 snapshot of 24,095 CRAN packages, plus their function-call graphs.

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

src  <- "Source: TidyTuesday 2023-12-26 - CRAN package structure (Mark Padgham & Noam Ross)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-12-26/"

cran     <- read_csv(paste0(base, "cran_20221122.csv"),  show_col_types = FALSE)
external <- read_csv(paste0(base, "external_calls.csv"), show_col_types = FALSE)
internal <- read_csv(paste0(base, "internal_calls.csv"), show_col_types = FALSE)

blue <- "#1F4E79"; teal <- "#2A9D8F"; amber <- "#E9A03C"

# ---- Plot 1: CRAN's growth curve ---------------------------------------------
p1_dat <- cran |>
  mutate(released = as_date(date)) |>
  filter(!is.na(released)) |>
  count(year = year(released))

p1 <- ggplot(p1_dat, aes(year, n)) +
  geom_col(fill = blue, width = 0.78) +
  scale_x_continuous(breaks = seq(1998, 2022, 4)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "When CRAN's surviving packages were last released",
    subtitle = "Latest release date of each of the 24,095 packages on CRAN in November 2022",
    x = NULL, y = "Packages", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: how R authors license their work --------------------------------
p2_dat <- cran |>
  count(license) |>
  slice_max(n, n = 14, with_ties = FALSE) |>
  mutate(family = case_when(str_starts(license, "GPL") | str_detect(license, "GNU") ~ "GPL family",
                            str_detect(license, "MIT")  ~ "MIT",
                            str_detect(license, "BSD")  ~ "BSD",
                            str_detect(license, "Apache") ~ "Apache",
                            TRUE ~ "Other"),
         license = fct_reorder(license, n))

p2 <- ggplot(p2_dat, aes(n, license, fill = family)) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = c(`GPL family` = blue, MIT = teal, BSD = amber,
                               Apache = "#9B5DE5", Other = "grey65"), name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "CRAN runs on the GPL",
    subtitle = "The 14 most common licence strings",
    x = "Packages", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: lines of code against number of functions -----------------------
p3_dat <- cran |> filter(loc_R > 0, n_fns_r > 0)

p3 <- ggplot(p3_dat, aes(n_fns_r, loc_R)) +
  geom_hex(bins = 42) +
  geom_smooth(method = "lm", formula = y ~ x, colour = amber, linewidth = 0.9, se = FALSE) +
  scale_x_log10(labels = comma) +
  scale_y_log10(labels = comma) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       breaks = c(1, 10, 100), guide = cbar("Packages per cell")) +
  annotation_logticks(colour = "grey75", linewidth = 0.3, short = unit(1, "mm"),
                      mid = unit(1.6, "mm"), long = unit(2.4, "mm")) +
  labs(
    title    = "Bigger packages are more functions, not longer ones",
    subtitle = "R source lines against number of R functions, both on log scales",
    x = "R functions in the package", y = "Lines of R code", caption = src
  )

ggsave("plot3.png", p3, width = 9, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: which packages the ecosystem leans on ---------------------------
p4_dat <- external |>
  summarise(callers = n_distinct(package_from), calls = sum(n_total), .by = package_to) |>
  slice_max(callers, n = 22, with_ties = FALSE) |>
  mutate(package_to = fct_reorder(package_to, callers))

p4 <- ggplot(p4_dat, aes(callers, package_to)) +
  geom_segment(aes(x = 0, xend = callers, yend = package_to), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = calls), size = 4.6) +
  scale_colour_viridis_c(option = "plasma", direction = -1, trans = "log10",
                         labels = label_number(scale_cut = cut_short_scale()),
                         guide = cbar("Total calls made (log scale)")) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The packages every other package calls",
    subtitle = "Number of CRAN packages that call at least one function from each",
    x = "Packages calling it", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: a tiny minority holds most of the code --------------------------
lorenz <- cran |>
  filter(!is.na(loc_R), loc_R > 0) |>
  arrange(desc(loc_R)) |>
  mutate(pkg_share  = row_number() / n(),
         code_share = cumsum(loc_R) / sum(loc_R))

marks <- lorenz |>
  slice(c(which.min(abs(lorenz$pkg_share - 0.01)),
          which.min(abs(lorenz$pkg_share - 0.05)),
          which.min(abs(lorenz$pkg_share - 0.20))))

p5 <- ggplot(lorenz, aes(pkg_share, code_share)) +
  geom_abline(slope = 1, colour = "grey80", linetype = "22") +
  geom_area(fill = teal, alpha = 0.18) +
  geom_line(colour = blue, linewidth = 1.2) +
  geom_point(data = marks, colour = amber, size = 3.2) +
  geom_text_repel(data = marks,
                  aes(label = paste0(percent(pkg_share, accuracy = 1), " of packages hold ",
                                     percent(code_share, accuracy = 1))),
                  size = 3.3, colour = "grey20", bg.color = "white", bg.r = 0.12,
                  nudge_x = 0.1, nudge_y = -0.12, seed = 4, segment.colour = "grey65") +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "Most of CRAN's R code sits in a handful of packages",
    subtitle = "Cumulative share of all R source lines, packages ordered from largest to smallest",
    x = "Share of packages (largest first)", y = "Share of all R source lines", caption = src
  )

ggsave("plot5.png", p5, width = 8.6, height = 6.2, dpi = 300, bg = "white")
