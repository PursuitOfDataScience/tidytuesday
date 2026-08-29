# TidyTuesday 2025-07-15 -- British Library Funding
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-07-15
# Twenty-six years of British Library income, nominal and in year-2000 pounds.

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

src <- "Source: TidyTuesday 2025-07-15 - British Library funding (Robert Alexander)"
grant <- "#2A4D69"; gift <- "#C1666B"; earn <- "#4F772D"; invest <- "#E9A03C"

bl <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-07-15/bl_funding.csv",
  show_col_types = FALSE
)

streams <- c(gia_y2000_gbp_millions = "Grant in aid",
             voluntary_y2000_gbp_millions = "Voluntary giving",
             services_y2000_gbp_millions = "Services income",
             investment_y2000_gbp_millions = "Investment income",
             other_y2000_gbp_millions = "Other income")
spal <- setNames(c(grant, gift, earn, invest, "grey70"), streams)

# ---- Plot 1: nominal against real ------------------------------------------------
p1 <- bl |>
  select(year, Nominal = nominal_gbp_millions,
         `In year-2000 pounds` = total_y2000_gbp_millions) |>
  pivot_longer(-year) |>
  ggplot(aes(year, value, colour = name)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_colour_manual(values = c(Nominal = invest,
                                 `In year-2000 pounds` = grant), name = NULL) +
  scale_x_continuous(breaks = seq(1998, 2023, 5)) +
  scale_y_continuous(labels = label_number(prefix = "£", suffix = "m")) +
  labs(
    title    = "The British Library's income, cash and real",
    subtitle = "Total income in cash terms and adjusted to year-2000 pounds",
    x = NULL, y = "Income", caption = src
  )

ggsave("plot1.png", p1, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: where the money comes from ------------------------------------------
p2_dat <- bl |>
  select(year, all_of(names(streams))) |>
  pivot_longer(-year, names_to = "stream", values_to = "gbp") |>
  mutate(stream = factor(streams[stream], streams))

p2 <- ggplot(p2_dat, aes(year, gbp, fill = stream)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_continuous(breaks = seq(1998, 2023, 5), expand = c(0, 0)) +
  scale_y_continuous(labels = label_number(prefix = "£", suffix = "m"),
                     expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The five income streams",
    subtitle = "Real income in year-2000 pounds",
    x = NULL, y = "Income", caption = src
  )

ggsave("plot2.png", p2, width = 9.2, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: the changing mix -------------------------------------------------------
p3 <- p2_dat |>
  mutate(share = gbp / sum(gbp), .by = year) |>
  ggplot(aes(year, share, fill = stream)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_continuous(breaks = seq(1998, 2023, 5), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Grant in aid shrinks as a share of income",
    subtitle = "Each stream as a share of that year's real income",
    x = NULL, y = "Share of income", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 9.2, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: measured against the peak -----------------------------------------------
p4 <- bl |>
  select(year, `Total income` = percentage_of_y2000_income,
         `Grant in aid` = gia_as_percent_of_peak_gia) |>
  pivot_longer(-year) |>
  ggplot(aes(year, value, colour = name)) +
  geom_hline(yintercept = 1, colour = "grey70", linetype = "22") +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_colour_manual(values = c(`Total income` = earn,
                                 `Grant in aid` = grant), name = NULL) +
  scale_x_continuous(breaks = seq(1998, 2023, 5)) +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "How far funding has fallen from its peak",
    subtitle = "Total income indexed to 2000; grant in aid indexed to its own peak year",
    x = NULL, y = "Share of the reference year", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: inflation does the work --------------------------------------------------
p5_dat <- bl |>
  mutate(erosion = nominal_gbp_millions - total_y2000_gbp_millions)

p5 <- ggplot(p5_dat, aes(year, erosion)) +
  geom_col(aes(fill = erosion), width = 0.82) +
  scale_fill_gradientn(colours = c("#CBD6E4", grant, "#122436"), guide = "none") +
  scale_x_continuous(breaks = seq(1998, 2023, 5)) +
  scale_y_continuous(labels = label_number(prefix = "£", suffix = "m"),
                     expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What inflation took away",
    subtitle = "Cash income minus the same income measured in year-2000 pounds",
    x = NULL, y = "Difference", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.2, height = 5.2, dpi = 300, bg = "white")
