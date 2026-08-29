# TidyTuesday 2024-03-12 -- Fiscal Sponsors
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-03-12
# 370 US organisations listed in the Fiscal Sponsor Directory.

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

src <- "Source: TidyTuesday 2024-03-12 - Fiscal Sponsor Directory"
ink <- "#2F3E46"; mint <- "#52796F"; lime <- "#84A98C"; coral <- "#BC4749"

fs <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-03-12/fiscal_sponsor_directory.csv",
  show_col_types = FALSE
)

split_field <- function(d, col) {
  d |>
    filter(!is.na({{ col }})) |>
    transmute(value = str_split({{ col }}, fixed("|"))) |>
    unnest(value) |>
    mutate(value = str_squish(value)) |>
    filter(value != "")
}

# ---- Plot 1: how many projects a sponsor carries -----------------------------
p1_dat <- fs |> filter(!is.na(n_sponsored), n_sponsored > 0)

p1 <- ggplot(p1_dat, aes(n_sponsored)) +
  geom_histogram(bins = 26, fill = mint, colour = "white", linewidth = 0.3) +
  geom_vline(xintercept = median(p1_dat$n_sponsored), colour = coral, linewidth = 1) +
  annotate("text", x = median(p1_dat$n_sponsored) * 1.15, y = Inf, vjust = 1.8,
           hjust = 0, colour = coral, size = 3.4,
           label = paste0("median ", median(p1_dat$n_sponsored), " projects")) +
  scale_x_log10(labels = comma) +
  scale_y_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Most fiscal sponsors are small",
    subtitle = "Number of projects each organisation sponsors, log scale",
    x = "Projects sponsored", y = "Organisations", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 8.6, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: charity first, sponsorship later --------------------------------
p2_dat <- fs |>
  filter(!is.na(year_501c3), !is.na(year_fiscal_sponsor),
         year_501c3 > 1900, year_fiscal_sponsor > 1900) |>
  mutate(lag = year_fiscal_sponsor - year_501c3)

p2_lab <- p2_dat |> slice_max(lag, n = 5, with_ties = FALSE)

p2 <- ggplot(p2_dat, aes(year_501c3, year_fiscal_sponsor)) +
  geom_abline(slope = 1, colour = "grey60", linetype = "22") +
  geom_point(aes(colour = lag), size = 2.4, alpha = 0.85) +
  geom_text_repel(data = p2_lab, aes(label = str_trunc(name, 34)), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.6, force = 5, max.overlaps = Inf, seed = 8,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "viridis", direction = -1,
                         guide = cbar("Years between the two")) +
  coord_equal() +
  labs(
    title    = "From charity to fiscal sponsor",
    subtitle = "Year an organisation gained 501(c)(3) status against the year it began sponsoring",
    x = "Year 501(c)(3) status granted", y = "Year fiscal sponsorship began",
    caption = src
  )

ggsave("plot2.png", p2, width = 8.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: the causes they carry -------------------------------------------
p3_dat <- split_field(fs, project_types) |>
  count(value, sort = TRUE) |>
  slice_head(n = 20) |>
  mutate(value = fct_reorder(str_trunc(value, 42), n))

p3 <- ggplot(p3_dat, aes(n, value, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradient(low = lime, high = ink, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What fiscal sponsors sponsor",
    subtitle = "Project types listed by each organisation; most list several",
    x = "Organisations offering it", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the back-office menu --------------------------------------------
p4_dat <- split_field(fs, services) |>
  count(value, sort = TRUE) |>
  slice_head(n = 18) |>
  mutate(value = fct_reorder(str_trunc(value, 40), n),
         share = n / nrow(fs))

p4 <- ggplot(p4_dat, aes(share, value)) +
  geom_segment(aes(x = 0, xend = share, yend = value), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = n), colour = mint) +
  scale_size_area(max_size = 7, guide = "none") +
  scale_x_continuous(labels = label_percent(), expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Services offered to sponsored projects",
    subtitle = "Share of the 370 listed organisations offering each service",
    x = "Share of organisations", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: what they charge -------------------------------------------------
p5_dat <- fs |>
  mutate(fee = as.numeric(str_extract(fiscal_sponsorship_fee_description,
                                      "\\d+(\\.\\d+)?(?=\\s*%)"))) |>
  filter(!is.na(fee), fee > 0, fee <= 25)

p5 <- ggplot(p5_dat, aes(fee)) +
  geom_histogram(binwidth = 1, boundary = 0, fill = coral, colour = "white",
                 linewidth = 0.4) +
  scale_x_continuous(breaks = seq(0, 25, 5), labels = function(x) paste0(x, "%")) +
  scale_y_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "The going rate is five to ten per cent",
    subtitle = "First percentage quoted in each organisation's fee description",
    x = "Fiscal sponsorship fee", y = "Organisations", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 8.6, height = 5, dpi = 300, bg = "white")
