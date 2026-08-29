# TidyTuesday 2025-12-23 -- Endangered Languages
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-12-23
# Glottolog: 8,612 languages, their families and their endangerment status.

library(tidyverse)
library(scales)
library(maps)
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

src  <- "Source: TidyTuesday 2025-12-23 - Glottolog language catalogue"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-12-23/"
spal <- c(`not endangered` = "#2A6F97", `threatened` = "#8CB369",
          `shifting` = "#E9C46A", `moribund` = "#E76F51",
          `nearly extinct` = "#A4243B", `extinct` = "#3A3A3A")

langs  <- read_csv(paste0(base, "languages.csv"),          show_col_types = FALSE)
status <- read_csv(paste0(base, "endangered_status.csv"),  show_col_types = FALSE)
fams   <- read_csv(paste0(base, "families.csv"),           show_col_types = FALSE)

lang <- langs |>
  left_join(status, by = "id") |>
  left_join(rename(fams, family_name = family), by = c("family_id" = "id")) |>
  mutate(status_label = factor(status_label, names(spal)))

# ---- Plot 1: the map of endangerment ---------------------------------------------
world <- map_data("world") |> filter(region != "Antarctica")

p1 <- ggplot() +
  geom_polygon(data = world, aes(long, lat, group = group), fill = "grey95",
               colour = "white", linewidth = 0.15) +
  geom_point(data = filter(lang, !is.na(latitude), !is.na(status_label)),
             aes(longitude, latitude, colour = status_label), size = 0.55,
             alpha = 0.7) +
  coord_map("mollweide", xlim = c(-180, 180), ylim = c(-56, 78)) +
  scale_colour_manual(values = spal, name = NULL) +
  guides(colour = guide_legend(nrow = 2, override.aes = list(size = 3.5,
                                                             alpha = 1))) +
  labs(
    title    = "Every located language, and how endangered it is",
    subtitle = "Glottolog coordinates and endangerment status",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 10.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 2: endangerment by macroarea ---------------------------------------------
p2 <- lang |>
  filter(!is.na(macroarea), !is.na(status_label)) |>
  count(macroarea, status_label) |>
  mutate(total = sum(n), .by = macroarea) |>
  mutate(macroarea = fct_reorder(macroarea, total)) |>
  ggplot(aes(n, macroarea, fill = status_label)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Languages by region and endangerment",
    subtitle = "Glottolog macroareas",
    x = "Languages", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: the biggest families ---------------------------------------------------
p3_dat <- lang |>
  filter(!is.na(family_name), !is.na(status_label)) |>
  count(family_name, status_label) |>
  mutate(total = sum(n), .by = family_name) |>
  filter(family_name %in% head(unique(family_name[order(-total)]), 20)) |>
  mutate(family_name = fct_reorder(family_name, total))

p3 <- ggplot(p3_dat, aes(n, family_name, fill = status_label)) +
  geom_col(position = "fill", width = 0.72) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "How the twenty largest families are faring",
    subtitle = "Share of each family's languages in each status",
    x = "Share of the family's languages", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 9.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: isolates are more at risk? ---------------------------------------------
p4 <- lang |>
  filter(!is.na(status_label)) |>
  mutate(iso = if_else(is_isolate, "Language isolate", "Part of a family")) |>
  count(iso, status_label) |>
  mutate(share = n / sum(n), .by = iso) |>
  ggplot(aes(share, fct_rev(iso), fill = status_label)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = n), position = position_stack(vjust = 0.5),
            colour = "white", fontface = "bold", size = 3.1) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Isolates against languages with relatives",
    subtitle = "Share in each status; numbers are language counts",
    x = "Share of languages", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.6, height = 4.4, dpi = 300, bg = "white")

# ---- Plot 5: which countries hold the most languages ---------------------------------
p5_dat <- lang |>
  filter(!is.na(countries), !is.na(status_label)) |>
  separate_longer_delim(countries, ";") |>
  mutate(cc = str_squish(countries)) |>
  count(cc, status_label) |>
  mutate(total = sum(n), .by = cc) |>
  filter(cc %in% head(unique(cc[order(-total)]), 22)) |>
  mutate(cc = fct_reorder(cc, total))

p5 <- ggplot(p5_dat, aes(n, cc, fill = status_label)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The most linguistically diverse countries",
    subtitle = "Languages recorded in each country (ISO code)",
    x = "Languages", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.6, height = 6.4, dpi = 300, bg = "white")
