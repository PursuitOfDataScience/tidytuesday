# TidyTuesday 2025-08-19 -- Scottish Munros
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-08-19
# 604 Scottish 3,000-foot summits and how their classification changed since 1891.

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

src <- "Source: TidyTuesday 2025-08-19 - Database of British and Irish Hills"
heather <- "#6D597A"; granite <- "#4A5759"; moss <- "#4F772D"; sky <- "#3E7CB1"

munros <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-08-19/scottish_munros.csv",
  show_col_types = FALSE
) |>
  filter(!is.na(Name), !is.na(Height_m))

editions <- as.character(c(1891, 1921, 1933, 1953, 1969, 1974, 1981, 1984,
                           1990, 1997, 2021))

# ---- Plot 1: the shape of Scotland's high ground -------------------------------
p1 <- ggplot(munros, aes(Height_m)) +
  geom_histogram(aes(fill = after_stat(x)), binwidth = 20, boundary = 900,
                 colour = "white", linewidth = 0.25) +
  scale_fill_gradientn(colours = c("#CBD5C0", moss, granite, "#F2F2F2"),
                       guide = "none") +
  scale_x_continuous(labels = label_number(suffix = " m")) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "How high are the Munros?",
    subtitle = "Every summit in the database, in 20-metre bins",
    x = "Height", y = "Summits", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the list keeps being rewritten ------------------------------------
p2_dat <- munros |>
  select(Name, all_of(editions)) |>
  pivot_longer(-Name, names_to = "edition", values_to = "status") |>
  filter(!is.na(status)) |>
  count(edition, status) |>
  mutate(edition = as.integer(edition))

p2 <- ggplot(p2_dat, aes(edition, n, colour = status)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.4) +
  scale_colour_manual(values = c(Munro = heather, `Munro Top` = moss), name = NULL) +
  scale_x_continuous(breaks = as.integer(editions)) +
  labs(
    title    = "A century of reclassification",
    subtitle = "Summits listed as Munros and as Munro Tops in each edition of the tables",
    x = NULL, y = "Summits", caption = src
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(0.85)))

ggsave("plot2.png", p2, width = 10.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: which summits changed status ---------------------------------------
p3_dat <- munros |>
  select(Name, Height_m, all_of(editions)) |>
  pivot_longer(-c(Name, Height_m), names_to = "edition", values_to = "status") |>
  mutate(changes = n_distinct(status[!is.na(status)]), .by = Name) |>
  filter(changes > 1) |>
  mutate(edition = as.integer(edition),
         Name = fct_reorder(Name, Height_m))

p3 <- p3_dat |>
  filter(Name %in% head(unique(Name[order(-Height_m)]), 30)) |>
  ggplot(aes(factor(edition), Name, fill = status)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_manual(values = c(Munro = heather, `Munro Top` = moss),
                    na.value = "grey92", name = NULL) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Summits that changed their status",
    subtitle = "The 30 highest reclassified summits; grey means absent from that edition",
    x = "Edition of the tables", y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_text(size = rel(0.7)))

ggsave("plot3.png", p3, width = 9.4, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 4: the map of the Munros ----------------------------------------------
p4_dat <- munros |>
  filter(!is.na(xcoord), !is.na(ycoord)) |>
  mutate(status2021 = coalesce(`2021`, "Not listed in 2021"))

p4_lab <- slice_max(p4_dat, Height_m, n = 8, with_ties = FALSE)

p4 <- ggplot(p4_dat, aes(xcoord, ycoord)) +
  geom_point(aes(colour = Height_m, size = Height_m, shape = status2021),
             alpha = 0.85) +
  geom_text_repel(data = p4_lab, aes(label = Name), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.6, force = 8,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "viridis", direction = -1,
                         labels = label_number(suffix = " m"),
                         guide = cbar("Summit height")) +
  scale_size_area(max_size = 4.5, guide = "none") +
  scale_shape_manual(values = c(Munro = 16, `Munro Top` = 17,
                                `Not listed in 2021` = 4), name = NULL) +
  coord_equal() +
  labs(
    title    = "Where the Munros are",
    subtitle = "British National Grid coordinates",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot4.png", p4, width = 8.4, height = 9.6, dpi = 300, bg = "white")

# ---- Plot 5: height against status ------------------------------------------------
p5_dat <- munros |>
  filter(!is.na(`2021`)) |>
  mutate(band = cut(Height_m, c(890, 950, 1000, 1050, 1100, 1200, 1400),
                    labels = c("900-950", "950-1000", "1000-1050", "1050-1100",
                               "1100-1200", "1200 m+")))

p5 <- ggplot(p5_dat, aes(band, fill = `2021`)) +
  geom_bar(position = "fill", width = 0.72) +
  geom_text(aes(label = after_stat(count)), stat = "count",
            position = position_fill(vjust = 0.5), colour = "white",
            fontface = "bold", size = 3.2) +
  scale_fill_manual(values = c(Munro = heather, `Munro Top` = moss), name = NULL) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Taller summits are more often full Munros",
    subtitle = "2021 classification by height band; numbers are summit counts",
    x = "Height band (metres)", y = "Share of summits", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9, height = 5.4, dpi = 300, bg = "white")
