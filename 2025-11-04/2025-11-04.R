# TidyTuesday 2025-11-04 -- Flint Water Crisis Lead Samples
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-11-04
# The state's 71 official samples and the 271 collected by Virginia Tech.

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

src  <- "Source: TidyTuesday 2025-11-04 - Flint water lead sampling (MDEQ and Virginia Tech)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-11-04/"
state <- "#A4243B"; vt <- "#2A6F97"; limit <- "#E9A03C"; ink <- "#22333B"

mdeq <- read_csv(paste0(base, "flint_mdeq.csv"), show_col_types = FALSE)
vtc  <- read_csv(paste0(base, "flint_vt.csv"),   show_col_types = FALSE)

both <- bind_rows(
  mdeq |> transmute(sample, lead, source = "State of Michigan (71 samples)"),
  vtc  |> transmute(sample, lead, source = "Virginia Tech (271 samples)")
)

# ---- Plot 1: the two sampling campaigns -------------------------------------------
p1 <- ggplot(both, aes(lead + 0.1, fill = source)) +
  geom_histogram(bins = 34, colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = 15, colour = limit, linewidth = 1) +
  annotate("text", x = 17, y = Inf, vjust = 1.8, hjust = 0, size = 3.4,
           colour = limit, label = "15 ppb federal action level") +
  facet_wrap(~source, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c(`State of Michigan (71 samples)` = state,
                               `Virginia Tech (271 samples)` = vt), guide = "none") +
  scale_x_log10(breaks = c(0.1, 1, 5, 15, 50, 160)) +
  scale_y_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Lead in Flint's tap water, as measured twice",
    subtitle = "Every reported sample, parts per billion on a log scale",
    x = "Lead (ppb, plus 0.1 to show zeros)", y = "Samples", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.2, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: the percentiles that mattered -----------------------------------------
p2_dat <- both |>
  reframe(q = seq(0.5, 0.99, by = 0.01),
          lead = quantile(lead, seq(0.5, 0.99, by = 0.01)), .by = source)

p2 <- ggplot(p2_dat, aes(q, lead, colour = source)) +
  geom_hline(yintercept = 15, colour = limit, linetype = "22", linewidth = 0.8) +
  geom_vline(xintercept = 0.9, colour = "grey60", linetype = "22") +
  geom_line(linewidth = 1.2) +
  scale_colour_manual(values = c(`State of Michigan (71 samples)` = state,
                                 `Virginia Tech (271 samples)` = vt), name = NULL) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = label_number(suffix = " ppb")) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "The 90th percentile decides compliance",
    subtitle = "Lead concentration at each percentile of the sample distribution",
    x = "Percentile of samples", y = "Lead concentration", caption = src
  )

ggsave("plot2.png", p2, width = 9.2, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: every sample, ranked ----------------------------------------------------
p3_dat <- both |>
  arrange(desc(lead)) |>
  mutate(rank = row_number(), .by = source)

p3 <- ggplot(p3_dat, aes(rank, lead + 0.1, colour = source)) +
  geom_hline(yintercept = 15, colour = limit, linetype = "22", linewidth = 0.8) +
  geom_point(size = 1.5, alpha = 0.8) +
  scale_colour_manual(values = c(`State of Michigan (71 samples)` = state,
                                 `Virginia Tech (271 samples)` = vt), name = NULL) +
  scale_x_log10() +
  scale_y_log10(breaks = c(0.1, 1, 5, 15, 50, 160),
                labels = label_number(suffix = " ppb")) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Every sample, worst to best",
    subtitle = "Lead concentration against rank within each campaign, both axes log",
    x = "Rank within the campaign", y = "Lead concentration", caption = src
  )

ggsave("plot3.png", p3, width = 9.2, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: the state's two draws ---------------------------------------------------
p4_dat <- mdeq |> filter(!is.na(lead2))

p4 <- ggplot(p4_dat, aes(lead + 0.1, lead2 + 0.1)) +
  geom_abline(slope = 1, colour = "grey75", linetype = "22") +
  geom_hline(yintercept = 15, colour = limit, linetype = "22", linewidth = 0.6) +
  geom_vline(xintercept = 15, colour = limit, linetype = "22", linewidth = 0.6) +
  geom_point(aes(colour = pmax(lead, lead2) + 0.1), size = 3, alpha = 0.9) +
  scale_colour_viridis_c(option = "rocket", direction = -1, trans = "log10",
                         guide = cbar("Higher of the two readings (ppb)")) +
  scale_x_log10(breaks = c(0.1, 1, 5, 15, 50, 100)) +
  scale_y_log10(breaks = c(0.1, 1, 5, 15, 50, 100)) +
  coord_equal() +
  labs(
    title    = "Two draws from the same tap",
    subtitle = "The state's first and second readings at each home, log scales",
    x = "First reading (ppb)", y = "Second reading (ppb)", caption = src
  )

ggsave("plot4.png", p4, width = 8.4, height = 8, dpi = 300, bg = "white")

# ---- Plot 5: how many homes were over the limit --------------------------------------
p5_dat <- both |>
  mutate(band = cut(lead, c(-1, 1, 5, 15, 50, 200),
                    labels = c("Under 1 ppb", "1-5 ppb", "5-15 ppb",
                               "15-50 ppb", "Over 50 ppb"))) |>
  count(source, band) |>
  mutate(share = n / sum(n), .by = source)

p5 <- ggplot(p5_dat, aes(share, fct_rev(source), fill = band)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.4) +
  geom_text(aes(label = n), position = position_stack(vjust = 0.5),
            colour = "white", fontface = "bold", size = 3.2) +
  scale_fill_viridis_d(option = "rocket", direction = -1, end = 0.92, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  scale_y_discrete(labels = function(x) str_wrap(x, 18)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "How the two campaigns split the samples",
    subtitle = "Share of samples in each lead band; numbers are sample counts",
    x = "Share of samples", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.8, height = 4.4, dpi = 300, bg = "white")
