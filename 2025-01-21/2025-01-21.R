# TidyTuesday 2025-01-21 -- Himalayan Expeditions
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-01-21
# The Himalayan Database: 882 expeditions 2020-2024 and 480 peaks.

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

src  <- "Source: TidyTuesday 2025-01-21 - The Himalayan Database (via Nicolas Foss)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-21/"
ice <- "#3E7CB1"; rock <- "#6B705C"; sun <- "#E9A03C"; blood <- "#A4243B"

exped <- read_csv(paste0(base, "exped_tidy.csv"), show_col_types = FALSE)
peaks <- read_csv(paste0(base, "peaks_tidy.csv"), show_col_types = FALSE)

exped <- exped |>
  left_join(select(peaks, PEAKID, PKNAME, HEIGHTM, REGION_FACTOR), by = "PEAKID")

# ---- Plot 1: which peaks people climb ----------------------------------------
p1_dat <- exped |>
  filter(!is.na(PKNAME)) |>
  summarise(expeditions = n(), success = mean(SUCCESS1), height = first(HEIGHTM),
            .by = PKNAME) |>
  slice_max(expeditions, n = 22, with_ties = FALSE) |>
  mutate(PKNAME = fct_reorder(PKNAME, expeditions))

p1 <- ggplot(p1_dat, aes(expeditions, PKNAME)) +
  geom_segment(aes(x = 0, xend = expeditions, yend = PKNAME), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = success, size = height)) +
  scale_colour_viridis_c(option = "viridis", direction = -1, labels = percent,
                         guide = cbar("Share of expeditions that summited")) +
  scale_size_area(max_size = 7, labels = label_number(suffix = " m"),
                  name = "Peak height") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The busiest Himalayan peaks, 2020-2024",
    subtitle = "Expeditions recorded per peak",
    x = "Expeditions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.4, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 2: height, oxygen and success --------------------------------------
p2_dat <- exped |>
  filter(!is.na(HEIGHTM), TOTMEMBERS > 0) |>
  mutate(o2 = if_else(O2USED, "Used bottled oxygen", "No bottled oxygen"))

p2 <- ggplot(p2_dat, aes(HEIGHTM, as.numeric(SUCCESS1), colour = o2)) +
  geom_jitter(height = 0.05, width = 0, size = 1.5, alpha = 0.4) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"),
              formula = y ~ x, se = TRUE, linewidth = 1) +
  scale_colour_manual(values = c(`Used bottled oxygen` = ice,
                                 `No bottled oxygen` = blood), name = NULL) +
  scale_x_continuous(labels = label_number(suffix = " m")) +
  scale_y_continuous(labels = percent, breaks = c(0, 0.5, 1)) +
  labs(
    title    = "Bottled oxygen and the odds of a summit",
    subtitle = "Each point is an expedition; curves are logistic fits",
    x = "Peak height", y = "Reached the main summit", caption = src
  )

ggsave("plot2.png", p2, width = 9.4, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: why expeditions stop --------------------------------------------
p3_dat <- exped |>
  count(TERMREASON_FACTOR) |>
  mutate(reason = fct_reorder(str_trunc(TERMREASON_FACTOR, 44), n))

p3 <- ggplot(p3_dat, aes(n, reason, fill = str_starts(TERMREASON_FACTOR, "Success"))) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = c(`TRUE` = "#4F772D", `FALSE` = blood), name = NULL,
                    labels = c(`TRUE` = "Summit reached", `FALSE` = "Turned back")) +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "How an expedition ends",
    subtitle = "Termination reason recorded for each expedition",
    x = "Expeditions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 4: the climbing calendar -------------------------------------------
p4_dat <- exped |>
  filter(!is.na(SMTDATE)) |>
  mutate(doy = yday(SMTDATE), year = year(SMTDATE),
         everest = if_else(PEAKID == "EVER", "Everest", "Other peaks")) |>
  filter(year >= 2020, year <= 2024)

p4 <- ggplot(p4_dat, aes(doy, factor(year), colour = everest)) +
  geom_jitter(height = 0.22, size = 1.9, alpha = 0.7) +
  scale_colour_manual(values = c(Everest = blood, `Other peaks` = ice), name = NULL) +
  scale_x_continuous(breaks = yday(as.Date(paste0("2021-", 1:12, "-01"))),
                     labels = month.abb) +
  labs(
    title    = "Two climbing seasons a year",
    subtitle = "Summit dates of every successful expedition",
    x = NULL, y = "Year", caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.6, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 5: the size of a modern expedition ---------------------------------
p5_dat <- exped |>
  filter(TOTMEMBERS > 0 | TOTHIRED > 0) |>
  select(EXPID, YEAR, PKNAME, members = TOTMEMBERS, hired = TOTHIRED) |>
  mutate(total = members + hired)

p5_lab <- p5_dat |> slice_max(total, n = 6, with_ties = FALSE)

p5 <- ggplot(p5_dat, aes(members, hired)) +
  geom_abline(slope = 1, colour = "grey78", linetype = "22") +
  geom_count(aes(colour = after_stat(n)), alpha = 0.85) +
  geom_text_repel(data = p5_lab, aes(label = PKNAME), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.55, force = 5,
                  seed = 4, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "mako", direction = -1,
                         guide = cbar("Expeditions at this point")) +
  scale_size_area(max_size = 8, guide = "none") +
  labs(
    title    = "Climbers and the people who carry for them",
    subtitle = "Hired staff against expedition members, one point per expedition",
    x = "Expedition members", y = "Hired staff", caption = src
  )

ggsave("plot5.png", p5, width = 9, height = 6.2, dpi = 300, bg = "white")
