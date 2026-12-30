# TidyTuesday 2026-12-08: Lifesaving Gaps at US Animal Shelters
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-08
# How many more dogs and cats each state would have to save for every shelter to reach a 90% save rate in 2025.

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

src  <- "Source: TidyTuesday 2026-12-08, Best Friends Animal Society via Wagopedia"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/"
pop_url <- "https://www2.census.gov/programs-surveys/popest/datasets/2020-2025/state/totals/NST-EST2025-ALLDATA.csv"

red   <- "#B8432F"
green <- "#1F7F5C"
zones <- c("South", "West", "Midwest", "Northeast")

people <- read_csv(pop_url, show_col_types = FALSE) |>
  filter(SUMLEV == "040", REGION != "X") |>
  transmute(state = NAME, pop = POPESTIMATE2025, region = c("Northeast", "Midwest", "South", "West")[as.integer(REGION)])
states <- read_csv(paste0(base, "shelter_lifesaving.csv"), show_col_types = FALSE) |>
  left_join(people, by = "state") |>
  mutate(abbr = c(state.abb, "DC")[match(state, c(state.name, "District of Columbia"))],
         rate = gap / pop * 1e4) |>
  arrange(desc(gap))
total <- sum(states$gap)

# ---- Plot 1: a paw on every state -------------------------------------------------------------------------
board <- tribble(~row, ~cells,
  0, "AK . . . . . . . . . ME", 1, ". . . . . . . . . VT NH", 2, "WA ID MT ND MN IL WI MI NY RI MA", 3, "OR NV WY SD IA IN OH PA NJ CT .",
  4, "CA UT CO NE MO KY WV VA MD DE .", 5, ". AZ NM KS AR TN NC SC DC . .", 6, ". . . OK LA MS AL GA . . .", 7, "HI . . TX . . . . FL . .") |>
  separate_longer_delim(cells, " ") |> mutate(col = row_number() - 1, .by = row) |> filter(cells != ".") |> rename(abbr = cells)
tiles <- left_join(board, states, by = "abbr") |> mutate(size = sqrt(gap / max(gap)))
ball <- function(cx, cy, rx, ry, tilt = 0) tibble(t = seq(0, 2 * pi, length.out = 40)) |>
  mutate(u = rx * cos(t), v = ry * sin(t), dx = cx + u * cos(tilt) - v * sin(tilt), dy = cy + u * sin(tilt) + v * cos(tilt))
paw <- bind_rows(ball(0, -0.13, 0.25, 0.2), ball(-0.3, 0.13, 0.085, 0.125, 0.45), ball(-0.11, 0.29, 0.09, 0.14, 0.12),
                 ball(0.11, 0.29, 0.09, 0.14, -0.12), ball(0.3, 0.13, 0.085, 0.125, -0.45), .id = "toe")
prints <- tiles |> filter(gap > 0) |> cross_join(paw)

p1 <- ggplot(tiles) +
  geom_tile(aes(col, -row, fill = if_else(gap == 0, "done", "open")), width = 0.94, height = 0.94) +
  geom_polygon(data = prints, aes(col + 0.05 + dx * size * 0.88, -row - 0.01 + dy * size * 0.88, group = interaction(abbr, toe)), fill = red) +
  geom_text(aes(col - 0.43, -row + 0.35, label = abbr), hjust = 0, size = 3.1, fontface = "bold", colour = if_else(tiles$gap == 0, "white", "grey25")) +
  geom_text(aes(col, -row - 0.38, label = case_when(gap == 0 ~ "no gap", gap_is_upper_bound ~ "<50", .default = comma(gap))),
            size = 2.5, colour = if_else(tiles$gap == 0, "white", "grey25")) +
  scale_fill_manual(values = c(done = green, open = "#F1ECE4"), guide = "none") +
  coord_equal() +
  labs(
    title    = "Texas has the biggest paw print on the map",
    subtitle = paste0("Dogs and cats still to be saved before every shelter reaches a 90% save rate, 2025.\n",
                      "Paws are sized by the number of animals. The ", c("one", "two", "three", "four", "five")[sum(states$gap == 0)], " green states are already there."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") + theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 10.4, height = 9, dpi = 300, bg = "white")

# ---- Plot 2: closing the gap one state at a time -----------------------------------------------------------
stairs <- states |> filter(gap > 0) |> mutate(i = row_number(), before = total - cumsum(gap) + gap, after = before - gap)
half   <- stairs |> filter(after <= total / 2) |> slice_head(n = 1)

p2 <- ggplot(stairs) +
  geom_hline(yintercept = total / 2, linetype = "22", colour = "grey50", linewidth = 0.4) +
  geom_segment(aes(x = i + 0.42, xend = i + 0.58, y = after, yend = after), colour = "grey60", linewidth = 0.35) +
  geom_rect(aes(xmin = i - 0.42, xmax = i + 0.42, ymin = after, ymax = pmax(before, after + 900), fill = i <= half$i)) +
  geom_label(data = filter(stairs, i <= 12), aes(i + 0.5, (before + after) / 2, label = paste0(state, "  ", comma(gap))), hjust = 0, size = 3.5, colour = "grey15",
             fill = "white", linewidth = 0, label.padding = unit(0.06, "lines")) +
  geom_text(aes(i, after - 5500, label = abbr), size = 2, colour = "grey40", data = filter(stairs, i > 12)) +
  annotate("text", x = nrow(stairs) + 0.5, y = total / 2 + 9000, label = "half of the national gap", hjust = 1, size = 3.7, colour = "grey30", fontface = "italic") +
  scale_fill_manual(values = c(`TRUE` = red, `FALSE` = "#DDB3A6"), guide = "none") +
  scale_x_continuous(breaks = NULL, expand = expansion(add = 0.5)) +
  scale_y_continuous(labels = comma, limits = c(-8000, total * 1.01), expand = c(0, 0)) +
  labs(
    title    = paste0("Solve ", c("three", "four", "five", "six", "seven")[half$i - 2], " states and half of the problem is gone"),
    subtitle = paste0("What is left of the ", comma(total), " animals as each state closes its own gap, starting with the largest"),
    x = NULL, y = "Animals still to be saved", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 11, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 3: size is not an excuse -------------------------------------------------------------------------
nation <- total / sum(states$pop) * 1e4
wide   <- states |> filter(gap > 0)
lines3 <- tibble(r = c(1, 5, 20, 60)) |> cross_join(tibble(pop = c(4e5, 5e7))) |> mutate(gap = r * pop / 1e4)
ends   <- tibble(r = c(1, 5, 20, 60)) |> mutate(pop = 7.4e5, gap = r * pop / 1e4)
pair   <- states |> filter(state %in% c("New York", "Alabama")) |> arrange(pop)
folk   <- c("two", "three", "four", "five")[round(pair$pop[2] / pair$pop[1]) - 1]

p3 <- ggplot(wide, aes(pop, gap)) +
  geom_line(data = lines3, aes(group = r), colour = "grey80", linewidth = 0.4) +
  geom_text(data = ends, aes(label = paste(r, "per 10,000")), size = 3.1, colour = "grey45", hjust = 1, vjust = -0.5, angle = 28) +
  geom_point(aes(colour = region), size = 3.4, alpha = 0.95) +
  geom_text_repel(aes(label = if_else(gap_is_upper_bound, paste0(state, " (<50)"), state)), size = 3.1, colour = "grey20", bg.color = "white", bg.r = 0.18, box.padding = 0.28,
                  min.segment.length = 0.4, segment.colour = "grey70", segment.size = 0.3, max.overlaps = 30, seed = 5) +
  scale_colour_manual(values = c(South = "#B5342A", West = "#D99B1C", Midwest = "#2F5FA8", Northeast = "#3E9C78"), breaks = zones, name = NULL) +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_log10(labels = comma, breaks = 10^(2:5)) +
  coord_cartesian(xlim = c(5.2e5, 4.4e7), ylim = c(35, 1.1e5)) +
  guides(colour = guide_legend(override.aes = list(size = 4))) +
  labs(
    title    = paste0("New York has ", folk, " Alabamas of people and a ", c("eighth", "ninth", "tenth", "eleventh")[round(pair$gap[1] / pair$gap[2]) - 7], " of its gap"),
    subtitle = paste0("Animals still to be saved against state population, on log scales. Diagonals join equal rates;\n",
                      "the country as a whole stands at ", round(nation), " per 10,000 residents."),
    x = "Population, 2025", y = "Animals still to be saved", caption = paste0(src, ". Population: US Census Bureau. States without a gap are left out.")
  ) +
  theme_tt()

ggsave("plot3.png", p3, width = 10.6, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 4: the ranking, per resident ------------------------------------------------------------------------
swap <- states |> filter(gap > 0, !gap_is_upper_bound) |>
  arrange(desc(rate)) |> mutate(b = row_number()) |> arrange(desc(gap), b) |> mutate(a = row_number())
swap <- swap |> filter(a <= 15 | b <= 15) |>
  mutate(move = case_when(b <= a - 5 ~ "Worse per resident", b >= a + 5 ~ "Better per resident", .default = "About the same"))
worst <- slice_min(swap, b, n = 1)
curve4 <- swap |> cross_join(tibble(t = seq(0, 1, length.out = 50))) |> mutate(y = a + (b - a) * (3 * t^2 - 2 * t^3))

p4 <- ggplot(swap) +
  geom_path(data = curve4, aes(t, y, group = state, colour = move), linewidth = 1.3) +
  geom_point(aes(0, a, colour = move), size = 3) + geom_point(aes(1, b, colour = move), size = 3) +
  geom_text(aes(-0.03, a, label = paste0(state, "  ", comma(gap), "  ", a)), hjust = 1, size = 3.5, colour = "grey15") +
  geom_text(aes(1.03, b, label = paste0(b, "  ", state, "  ", round(rate))), hjust = 0, size = 3.5, colour = "grey15") +
  annotate("text", x = c(-0.03, 1.03), y = -0.6, label = c("Animals to save", "Per 10,000 residents"), hjust = c(1, 0), size = 4, fontface = "bold", colour = "grey15") +
  scale_colour_manual(values = c("Worse per resident" = "#C8372F", "Better per resident" = "#2F5FA8", "About the same" = "grey78"), name = NULL,
                      breaks = c("Worse per resident", "Better per resident", "About the same")) +
  scale_x_continuous(limits = c(-0.62, 1.55), expand = c(0, 0)) + scale_y_reverse(expand = expansion(add = c(0.8, 0.8))) +
  labs(
    title    = paste0("Per resident, ", worst$state, " is worst and California slips away"),
    subtitle = "Rank by the number of animals and by the number per resident, for states in the top 15 on either",
    x = NULL, y = NULL, caption = paste0(src, ". Population: US Census Bureau.")
  ) +
  theme_tt(grid = "none") + theme(axis.text = element_blank())

ggsave("plot4.png", p4, width = 10.6, height = 9.4, dpi = 300, bg = "white")

# ---- Plot 5: one paw per thousand animals ----------------------------------------------------------------------
area <- states |> summarise(gap = sum(gap), pop = sum(pop), .by = region) |>
  mutate(region = factor(region, zones), share = gap / sum(gap), folk = pop / sum(pop)) |> arrange(region)
herd <- area |> mutate(k = map(round(gap / 1000), \(n) seq_len(n) - 1)) |> unnest(k) |>
  mutate(x = k %/% 8, y = k %% 8, id = row_number()) |> cross_join(paw)
tags <- area |> mutate(x = (round(gap / 1000) - 1) %/% 8 + 1.4)

p5 <- ggplot(herd) +
  geom_polygon(aes(x + dx, y + dy, group = interaction(id, toe)), fill = red) +
  geom_text(data = tags, aes(x, 3.5, label = paste0(percent(share, 1), " of the gap\n", percent(folk, 1), " of residents")), hjust = 0, size = 4, colour = "grey15", lineheight = 1) +
  facet_grid(rows = vars(region), switch = "y") +
  coord_equal(xlim = c(-0.6, 45), clip = "off") +
  labs(
    title    = "Two in three animals left to save are in the South",
    subtitle = paste0("One paw print for every thousand of the ", comma(total), " dogs and cats still to be saved"),
    x = NULL, y = NULL, caption = paste0(src, ". Regions as defined by the US Census Bureau.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), strip.text.y.left = element_text(angle = 0, hjust = 1), panel.spacing.y = unit(1, "lines"))

ggsave("plot5.png", p5, width = 11.4, height = 8, dpi = 300, bg = "white")
print(select(swap, state, gap, rate, a, b), n = 30); print(area); print(filter(states, state %in% c("New York", "Alabama"))); print(half)
