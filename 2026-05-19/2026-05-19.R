# TidyTuesday 2026-05-19 -- Crossref Metadata Coverage
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-05-19
# Crossref member participation and metadata coverage by country, 2023-2026.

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

src  <- "Source: TidyTuesday 2026-05-19 - Crossref participation reports"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-05-19/"
rpal <- c(ECS = "#264653", SSF = "#E76F51", LCN = "#E9C46A", EAS = "#2A9D8F",
          MEA = "#8367C7", SAS = "#F4A261", NAC = "#3E7CB1")
rlab <- c(ECS = "Europe & Central Asia", SSF = "Sub-Saharan Africa",
          LCN = "Latin America & Caribbean", EAS = "East Asia & Pacific",
          MEA = "Middle East & North Africa", SAS = "South Asia",
          NAC = "North America")

members <- read_csv(paste0(base, "member_participation_stats_by_country.csv"),
                    show_col_types = FALSE)
cover   <- read_csv(paste0(base, "metadata_coverage_stats_by_country.csv"),
                    show_col_types = FALSE)

latest <- members |> filter(current_up_to == max(current_up_to))

# ---- Plot 1: the members of Crossref -----------------------------------------------
p1 <- members |>
  summarise(members = sum(total_members), .by = c(current_up_to, region_id)) |>
  ggplot(aes(current_up_to, members, fill = region_id)) +
  geom_area(colour = "white", linewidth = 0.25) +
  scale_fill_manual(values = rpal, labels = rlab, name = NULL) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y",
               expand = c(0, 0)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Crossref membership by region",
    subtitle = "Members recorded in each monthly snapshot",
    x = NULL, y = "Members", caption = src
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: which metadata gets deposited -------------------------------------------
fields <- c(deposits_ref = "References", deposits_abstract = "Abstracts",
            deposits_license = "Licences", deposits_orcid = "ORCID iDs",
            deposits_funder_id = "Funder IDs", deposits_ror_id = "ROR IDs",
            deposits_crossmark = "Crossmark", deposits_textmining = "Text mining",
            acknowledges_funding = "Funding acknowledgement")

p2_dat <- latest |>
  select(region_id, total_members, all_of(names(fields))) |>
  pivot_longer(-c(region_id, total_members), names_to = "field",
               values_to = "n") |>
  summarise(share = sum(n) / sum(total_members), .by = c(region_id, field)) |>
  mutate(field = fct_reorder(fields[field], share, mean))

p2 <- ggplot(p2_dat, aes(share, field, fill = region_id)) +
  geom_col(position = position_dodge(width = 0.82), width = 0.74) +
  scale_fill_manual(values = rpal, labels = rlab, name = NULL) +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.04))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Which metadata members actually deposit",
    subtitle = "Depositing members as a share of all members in the region",
    x = "Share of members", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: the countries with the most members --------------------------------------
p3_dat <- latest |>
  slice_max(total_members, n = 26, with_ties = FALSE) |>
  mutate(iso3_code = fct_reorder(iso3_code, total_members))

p3 <- ggplot(p3_dat, aes(total_members, iso3_code, fill = region_id)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = rpal, labels = rlab, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Where Crossref members are",
    subtitle = "Members per country in the latest snapshot",
    x = "Members", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 4: what gets registered ----------------------------------------------------
p4_dat <- cover |>
  filter(current_up_to == max(current_up_to)) |>
  count(document_type, region_id, wt = 1) |>
  mutate(total = sum(n), .by = document_type) |>
  filter(document_type %in% head(unique(document_type[order(-total)]), 18)) |>
  mutate(document_type = fct_reorder(str_replace_all(document_type, "-", " "),
                                     total))

p4 <- ggplot(p4_dat, aes(n, document_type, fill = region_id)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = rpal, labels = rlab, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "What Crossref members register",
    subtitle = "Country-level coverage records by document type",
    x = "Coverage records", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: members against ORCID adoption --------------------------------------------
p5_dat <- latest |>
  filter(total_members >= 5) |>
  mutate(orcid = deposits_orcid / total_members,
         refs = deposits_ref / total_members)

p5_lab <- bind_rows(slice_max(p5_dat, total_members, n = 8, with_ties = FALSE),
                    slice_max(p5_dat, orcid, n = 5, with_ties = FALSE))

p5 <- ggplot(p5_dat, aes(total_members, orcid)) +
  geom_smooth(method = "loess", formula = y ~ x, colour = "grey35",
              fill = "grey88", linewidth = 0.9) +
  geom_point(aes(colour = region_id, size = refs), alpha = 0.85) +
  geom_text_repel(data = p5_lab, aes(label = iso3_code), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.5, force = 5, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_manual(values = rpal, labels = rlab, name = NULL) +
  scale_size_area(max_size = 6, labels = percent,
                  name = "Share depositing references") +
  scale_x_log10(labels = comma) +
  scale_y_continuous(labels = percent) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Membership size against ORCID adoption",
    subtitle = "Share of a country's members depositing ORCID iDs, latest snapshot",
    x = "Members in the country (log scale)", y = "Share depositing ORCID iDs",
    caption = src
  )

ggsave("plot5.png", p5, width = 9.6, height = 6.4, dpi = 300, bg = "white")
