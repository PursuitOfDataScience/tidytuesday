# TidyTuesday 2026-06-16 -- Baby Names of the UK
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-06-16
# Registered first names in England and Wales, Scotland and Northern Ireland.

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

src  <- "Source: TidyTuesday 2026-06-16 - ONS, NRS and NISRA baby name statistics"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-06-16/"
gpal <- c(Girl = "#C1436A", Boy = "#2A6F97")
npal <- c(`England and Wales` = "#264653", Scotland = "#2A9D8F",
          `Northern Ireland` = "#E9A03C")

ew  <- read_csv(paste0(base, "england_wales_names.csv"), show_col_types = FALSE) |>
  mutate(nation = "England and Wales")
sc  <- read_csv(paste0(base, "scotland_names.csv"),      show_col_types = FALSE) |>
  mutate(nation = "Scotland")
ni  <- read_csv(paste0(base, "ni_names.csv"),            show_col_types = FALSE) |>
  mutate(nation = "Northern Ireland")

names_all <- bind_rows(ew, sc, ni) |>
  filter(!is.na(Name), !is.na(Number)) |>
  mutate(nation = factor(nation, names(npal)))

# ---- Plot 1: the names at the top -------------------------------------------------
p1_dat <- names_all |>
  filter(Rank == 1) |>
  count(nation, Sex, Name) |>
  mutate(Name = fct_reorder(Name, n, sum))

p1 <- ggplot(p1_dat, aes(n, Name, fill = nation)) +
  geom_col(width = 0.72) +
  facet_wrap(~Sex, scales = "free_y") +
  scale_fill_manual(values = npal, name = NULL) +
  scale_x_continuous(breaks = pretty_breaks(5), expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Which names have held the number one spot",
    subtitle = "Years at rank one in each nation",
    x = "Years at number one", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 2: how concentrated are the names --------------------------------------
p2 <- names_all |>
  summarise(top10 = sum(Number[Rank <= 10]) / sum(Number), .by = c(nation, Year, Sex)) |>
  ggplot(aes(Year, top10, colour = nation, linetype = Sex)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = npal, name = NULL) +
  scale_linetype_discrete(name = NULL) +
  scale_y_continuous(labels = percent) +
  guides(colour = guide_legend(nrow = 1, order = 1),
         linetype = guide_legend(nrow = 1, order = 2)) +
  labs(
    title    = "Naming is getting more varied",
    subtitle = "Share of registered babies given one of the ten most popular names",
    x = NULL, y = "Share in the top ten names", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: the rise and fall of a name -------------------------------------------
watch <- c("Olivia", "Amelia", "Emma", "Muhammad", "Oliver", "Jack", "Noah",
           "Harry", "Charlotte", "Sophie", "Lewis", "Aoife")

p3 <- names_all |>
  filter(Name %in% watch, !is.na(Rank)) |>
  ggplot(aes(Year, Rank, colour = nation)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~Name, scales = "free_y") +
  scale_colour_manual(values = npal, name = NULL) +
  scale_y_reverse() +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Twelve names, three nations",
    subtitle = "Rank of the name in each year; lower is more popular",
    x = NULL, y = "Rank", caption = src
  )

ggsave("plot3.png", p3, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the names that grew and faded ---------------------------------------------
p4_dat <- ew |>
  filter(Year %in% c(1996, 2024)) |>
  select(Year, Sex, Name, Number) |>
  pivot_wider(names_from = Year, values_from = Number, names_prefix = "y",
              values_fill = 0) |>
  mutate(change = y2024 - y1996) |>
  slice_max(abs(change), n = 26, with_ties = FALSE) |>
  mutate(Name = fct_reorder(Name, change))

p4 <- ggplot(p4_dat, aes(change, Name, fill = Sex)) +
  geom_col(width = 0.72) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  scale_fill_manual(values = gpal, name = NULL) +
  scale_x_continuous(labels = comma) +
  labs(
    title    = "The biggest movers in England and Wales",
    subtitle = "Change in the number of babies given the name between 1996 and 2024",
    x = "Change in registrations", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.2, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: how many distinct names ------------------------------------------------------
p5 <- names_all |>
  summarise(names = n_distinct(Name), babies = sum(Number),
            .by = c(nation, Year, Sex)) |>
  ggplot(aes(Year, names / babies * 1000, colour = nation, linetype = Sex)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = npal, name = NULL) +
  scale_linetype_discrete(name = NULL) +
  guides(colour = guide_legend(nrow = 1, order = 1),
         linetype = guide_legend(nrow = 1, order = 2)) +
  labs(
    title    = "Distinct names per thousand babies",
    subtitle = "Counted from the published name lists, which differ in cut-off between nations",
    x = NULL, y = "Distinct names per 1,000 babies", caption = src
  )

ggsave("plot5.png", p5, width = 9.6, height = 5.6, dpi = 300, bg = "white")
