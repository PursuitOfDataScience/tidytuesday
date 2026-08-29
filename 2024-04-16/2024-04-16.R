# TidyTuesday 2024-04-16 -- Shiny Package Revdeps
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-04-16
# CRAN package metadata plus 146,135 dependency edges between packages.

library(tidyverse)
library(scales)
library(igraph)
library(ggraph)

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

src  <- "Source: TidyTuesday 2024-04-16 - CRAN metadata + package dependency graph"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-04-16/"
blue <- "#1F4E79"; teal <- "#2A9D8F"; amber <- "#E9A03C"; rose <- "#C1436A"

details <- read_csv(paste0(base, "package_details.csv"), show_col_types = FALSE)
edges   <- read_csv(paste0(base, "shiny_revdeps.csv"),   show_col_types = FALSE)

dpal <- c(imports = blue, suggests = amber, depends = teal, linkingto = rose)

# ---- Plot 1: the load-bearing packages ---------------------------------------
p1_dat <- edges |>
  summarise(children = n_distinct(child), .by = parent) |>
  slice_max(children, n = 25, with_ties = FALSE) |>
  mutate(parent = fct_reorder(parent, children))

p1 <- ggplot(p1_dat, aes(children, parent)) +
  geom_segment(aes(x = 0, xend = children, yend = parent), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = children), size = 4.4) +
  scale_colour_gradient(low = "#9DBBDA", high = blue, guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "What the rest of CRAN depends on",
    subtitle = "Number of packages naming each one in Depends, Imports, Suggests or LinkingTo",
    x = "Dependent packages", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9, height = 7, dpi = 300, bg = "white")

# ---- Plot 2: how each is depended on ------------------------------------------
p2 <- edges |>
  filter(parent %in% levels(p1_dat$parent)) |>
  count(parent, dependency_type) |>
  mutate(parent = factor(parent, levels(p1_dat$parent))) |>
  ggplot(aes(n, parent, fill = dependency_type)) +
  geom_col(position = "fill", width = 0.74) +
  scale_fill_manual(values = dpal, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Hard dependency or optional extra?",
    subtitle = "How the 25 most depended-on packages are declared by their dependents",
    x = "Share of declarations", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.2, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: how many dependencies a package declares ------------------------
p3_dat <- edges |> count(child, dependency_type)

p3 <- ggplot(p3_dat, aes(n, fill = dependency_type)) +
  geom_histogram(binwidth = 1, colour = "white", linewidth = 0.15) +
  facet_wrap(~dependency_type, scales = "free_y") +
  scale_fill_manual(values = dpal, guide = "none") +
  scale_x_continuous(limits = c(0, 30)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Most packages declare only a handful of dependencies",
    subtitle = "Number of packages declaring each count, by kind of dependency",
    x = "Dependencies declared", y = "Packages", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: the core of the dependency graph --------------------------------
core <- edges |>
  summarise(children = n_distinct(child), .by = parent) |>
  slice_max(children, n = 30, with_ties = FALSE) |>
  pull(parent)

g_edges <- edges |>
  filter(parent %in% core, child %in% core, parent != child) |>
  count(from = parent, to = child, name = "w")

g <- graph_from_data_frame(g_edges,
       vertices = tibble(name = core) |>
         left_join(summarise(edges, children = n_distinct(child), .by = parent),
                   by = c("name" = "parent")))

set.seed(42)
p4 <- ggraph(g, layout = "stress") +
  geom_edge_link(colour = "grey78", alpha = 0.55, linewidth = 0.35,
                 arrow = arrow(length = unit(1.6, "mm")), end_cap = circle(3, "mm")) +
  geom_node_point(aes(size = children, colour = children)) +
  geom_node_text(aes(label = name), repel = TRUE, size = 3, colour = "grey15",
                 bg.color = "white", bg.r = 0.14, seed = 1, max.overlaps = Inf,
                 force = 12, box.padding = 0.45, point.padding = 0.3,
                 segment.colour = "grey60", segment.size = 0.25,
                 min.segment.length = 0.2) +
  scale_colour_gradient(low = "#9DBBDA", high = blue,
                        guide = cbar("Dependents across CRAN")) +
  scale_size_area(max_size = 9, guide = "none") +
  labs(
    title    = "How CRAN's most-used packages depend on each other",
    subtitle = "Arrows run from a package to one that depends on it",
    caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave("plot4.png", p4, width = 10, height = 8, dpi = 300, bg = "white")

# ---- Plot 5: CRAN keeps growing ----------------------------------------------
p5_dat <- details |>
  filter(!is.na(Published)) |>
  arrange(Published) |>
  mutate(compiled = if_else(NeedsCompilation == "yes", "Needs compilation",
                            "Pure R")) |>
  count(month = floor_date(Published, "month"), compiled) |>
  mutate(cum = cumsum(n), .by = compiled)

p5 <- ggplot(p5_dat, aes(month, cum, fill = compiled)) +
  geom_area(colour = "white", linewidth = 0.25) +
  scale_fill_manual(values = c(`Needs compilation` = amber, `Pure R` = blue),
                    name = NULL) +
  scale_x_date(date_breaks = "3 years", date_labels = "%Y", expand = c(0, 0)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The living CRAN, by date of last publication",
    subtitle = "Cumulative count of the 18,474 packages on CRAN in April 2024",
    x = NULL, y = "Packages published up to that month", caption = src
  )

ggsave("plot5.png", p5, width = 9.2, height = 5.6, dpi = 300, bg = "white")
