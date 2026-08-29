# TidyTuesday 2026-06-02 -- European Parental Leave Policies
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-06-02
# Statutory leave entitlements in 21 European countries, 1970-2024.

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

src <- "Source: TidyTuesday 2026-06-02 - European Parental Leave Policies database"
mat <- "#C1436A"; pat <- "#2A6F97"; par <- "#4F772D"; ink <- "#22333B"

eplp <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-06-02/eplp.csv",
  show_col_types = FALSE
) |>
  mutate(across(c(mat_m_ld_bb, mat_m_ld_ab, co_ld, par1_ld, par2_ld, par3_ld),
                \(x) if_else(x < 0, NA_real_, x)))

# ---- Plot 1: maternity leave grows ------------------------------------------------
p1_dat <- eplp |>
  mutate(maternity = mat_m_ld_bb + mat_m_ld_ab) |>
  filter(!is.na(maternity))

p1 <- ggplot(p1_dat, aes(year, maternity, group = country)) +
  geom_line(colour = "grey85", linewidth = 0.5) +
  geom_line(data = summarise(p1_dat, maternity = median(maternity), .by = year),
            aes(group = 1), colour = mat, linewidth = 1.6) +
  geom_text_repel(data = filter(p1_dat, year == max(year)),
                  aes(label = country), size = 2.7, colour = "grey35",
                  hjust = 0, nudge_x = 1.2, direction = "y", seed = 3,
                  segment.colour = NA, max.overlaps = Inf) +
  scale_x_continuous(limits = c(1970, 2030), breaks = seq(1970, 2020, 10)) +
  labs(
    title    = "Statutory maternity leave, 1970 to 2024",
    subtitle = "Weeks of leave before and after birth; the thick line is the median country",
    x = NULL, y = "Weeks of maternity leave", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: three kinds of leave -----------------------------------------------------
p2_dat <- eplp |>
  transmute(country, year,
            Maternity = mat_m_ld_bb + mat_m_ld_ab,
            `Paternity` = co_ld,
            `Parental (first)` = par1_ld) |>
  pivot_longer(-c(country, year), names_to = "kind", values_to = "weeks") |>
  filter(!is.na(weeks)) |>
  summarise(median = median(weeks), q1 = quantile(weeks, 0.25),
            q3 = quantile(weeks, 0.75), .by = c(year, kind))

p2 <- ggplot(p2_dat, aes(year, median, colour = kind, fill = kind)) +
  geom_ribbon(aes(ymin = q1, ymax = q3), alpha = 0.16, colour = NA) +
  geom_line(linewidth = 1.2) +
  scale_colour_manual(values = c(Maternity = mat, Paternity = pat,
                                 `Parental (first)` = par), name = NULL) +
  scale_fill_manual(values = c(Maternity = mat, Paternity = pat,
                               `Parental (first)` = par), guide = "none") +
  scale_x_continuous(breaks = seq(1970, 2020, 10)) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Maternity, paternity and parental leave",
    subtitle = "Median weeks across the 21 countries, with the interquartile band",
    x = NULL, y = "Weeks of leave", caption = src
  )

ggsave("plot2.png", p2, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: the 2024 league table ------------------------------------------------------
p3_dat <- eplp |>
  filter(year == max(year)) |>
  transmute(country, Maternity = mat_m_ld_bb + mat_m_ld_ab, Paternity = co_ld,
            `Parental (first)` = par1_ld) |>
  pivot_longer(-country, names_to = "kind", values_to = "weeks") |>
  filter(!is.na(weeks)) |>
  mutate(total = sum(weeks), .by = country) |>
  mutate(country = fct_reorder(country, total))

p3 <- ggplot(p3_dat, aes(weeks, country, fill = kind)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Maternity = mat, Paternity = pat,
                               `Parental (first)` = par), name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Statutory leave in 2024",
    subtitle = "Weeks of each kind of leave, by country",
    x = "Weeks", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: the heat map of maternity leave ----------------------------------------------
p4_dat <- eplp |>
  mutate(maternity = mat_m_ld_bb + mat_m_ld_ab) |>
  filter(!is.na(maternity)) |>
  mutate(country = fct_reorder(country, maternity, .fun = stats::median))

p4 <- ggplot(p4_dat, aes(year, country, fill = maternity)) +
  geom_tile(colour = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "rocket", direction = -1,
                       guide = cbar("Weeks of maternity leave")) +
  scale_x_continuous(breaks = seq(1970, 2020, 10), expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Fifty-five years of maternity leave",
    subtitle = "Weeks available in each country and year",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: paternity leave arrives late ---------------------------------------------------
p5_dat <- eplp |>
  filter(!is.na(co_ld), co_ld > 0) |>
  summarise(first_year = min(year), latest = co_ld[which.max(year)],
            .by = country) |>
  mutate(country = fct_reorder(country, first_year, .desc = TRUE))

p5 <- ggplot(p5_dat, aes(first_year, country)) +
  geom_segment(aes(x = 1970, xend = first_year, yend = country),
               colour = "grey88", linewidth = 0.6) +
  geom_point(aes(size = latest, colour = latest)) +
  scale_colour_viridis_c(option = "mako", direction = -1,
                         guide = cbar("Weeks of paternity leave in 2024")) +
  scale_size_area(max_size = 8, guide = "none") +
  scale_x_continuous(breaks = seq(1970, 2020, 10)) +
  labs(
    title    = "When each country introduced paternity leave",
    subtitle = "First year with a non-zero entitlement; point size is the 2024 entitlement",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.4, height = 5.8, dpi = 300, bg = "white")
