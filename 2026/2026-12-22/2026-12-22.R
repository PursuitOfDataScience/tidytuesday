# TidyTuesday 2026-12-22: Treasure Finds
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-22
# Where treasure turns up in England, Wales and Northern Ireland, and how the search has grown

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

src <- "Source: TidyTuesday 2026-12-22, UK reported treasure finds"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-22/"
gold <- "#E8B33A"
coin <- "#8A5A00"
teal <- "#2A7F86"

finds <- read_csv(paste0(base, "treasure.csv"), show_col_types = FALSE) |>
  rename_with(str_to_lower) |>
  mutate(
    year  = as.integer(year),
    # units that were merged or renamed when the series restarted in 2012
    place = case_when(
      area == "Berkshire & Reading" ~ "Berkshire", area == "Durham" ~ "Durham and Darlington", area == "Gloucestershire, South" ~ "Gloucestershire",
      area == "Lincolnshire, North" ~ "Lincolnshire, North and North East", area == "York, City of" ~ "Yorkshire, North",
      area %in% c("Somerset, North", "Bath and North East Somerset") ~ "Somerset", area == "Coventry" ~ "West Midlands", .default = area),
    short = place |> str_remove(" and (Swindon|Milton Keynes|Peterborough|Merseyside|Darlington)$") |>
      str_replace("^(Yorkshire|Sussex), (\\w+)$", "\\2 \\1") |> str_replace("^(London|Manchester), Greater$", "Greater \\1") |>
      str_replace("^Lincolnshire, North.*", "N and NE Lincolnshire")
  )
yearly <- finds |> summarise(n = sum(n), .by = year)
at     <- \(y) yearly$n[yearly$year == y]
totals <- finds |> summarise(n = sum(n), .by = c(short, country)) |> arrange(desc(n))

# ---- Plot 1: stacks of coins on the map -------------------------------------
# Approximate centre of each area, entered by hand
centre <- tribble(~short, ~long, ~lat,
  "Norfolk", 0.95, 52.67, "Suffolk", 1.05, 52.2, "Essex", 0.55, 51.77, "Hampshire", -1.3, 51.06, "Kent", 0.75, 51.2, "Lincolnshire", -0.2, 53.1,
  "North Yorkshire", -1.4, 54.15, "Wiltshire", -1.95, 51.3, "Dorset", -2.35, 50.8, "Oxfordshire", -1.3, 51.8, "Somerset", -2.9, 51.1, "East Yorkshire", -0.5, 53.88,
  "Buckinghamshire", -0.82, 51.85, "Cambridgeshire", 0.02, 52.4, "Devon", -3.75, 50.75, "Shropshire", -2.75, 52.62, "Gloucestershire", -2.15, 51.8, "Isle of Wight", -1.3, 50.67,
  "Staffordshire", -2.0, 52.85, "Warwickshire", -1.55, 52.3, "West Sussex", -0.5, 50.93, "Northamptonshire", -0.85, 52.3, "Leicestershire", -1.1, 52.68, "East Sussex", 0.3, 50.93,
  "Hertfordshire", -0.2, 51.83, "Nottinghamshire", -1.0, 53.15, "Cumbria", -2.95, 54.55, "Cheshire", -2.6, 53.2, "Worcestershire", -2.2, 52.2, "Greater London", -0.1, 51.5,
  "Bedfordshire", -0.45, 52.08, "Herefordshire", -2.75, 52.1, "Lancashire", -2.6, 53.85, "Surrey", -0.4, 51.25, "Berkshire", -1.05, 51.43, "Cornwall", -4.8, 50.4, "Northumberland", -2.0, 55.25,
  "The Vale of Glamorgan", -3.4, 51.45, "Derbyshire", -1.6, 53.1, "South Yorkshire", -1.3, 53.5, "N and NE Lincolnshire", -0.4, 53.58, "Powys", -3.4, 52.35, "Durham", -1.8, 54.7,
  "Monmouthshire", -2.87, 51.78, "West Yorkshire", -1.75, 53.75, "Pembrokeshire", -4.9, 51.85, "Isle of Anglesey", -4.35, 53.28, "Denbighshire", -3.35, 53.1, "Carmarthenshire", -4.2, 51.88,
  "Ceredigion", -4.0, 52.25, "Wrexham", -3.0, 53.0, "Rutland", -0.65, 52.66, "Down", -5.9, 54.35, "Flintshire", -3.15, 53.22, "Swansea", -4.0, 51.65, "Gwynedd", -4.0, 52.85,
  "Newport", -2.95, 51.58, "West Midlands", -1.85, 52.5, "Conwy", -3.75, 53.15, "Antrim", -6.15, 54.85, "Fermanagh", -7.65, 54.35, "Armagh", -6.6, 54.3, "Londonderry", -6.85, 54.95, "Tyrone", -7.1, 54.6)
sq     <- cos(53 * pi / 180)
per    <- 50
stacks <- totals |>
  inner_join(centre, by = "short") |>
  mutate(coins = round(n / per)) |>
  filter(coins > 0) |>
  mutate(x = long * sq, y = lat)
thick  <- 0.03
disc   <- tibble(t = seq(0, 2 * pi, length.out = 37)[-1], dx = 0.1 * cos(t), dy = 0.045 * sin(t))
pile   <- stacks |>
  arrange(desc(y)) |>
  uncount(coins, .id = "k", .remove = FALSE) |>
  mutate(id = row_number(), y = y + (k - 1) * thick) |>
  cross_join(disc) |>
  mutate(px = x + dx, py = y + dy)
# The mainland outline is one shape, so Scotland is cut off along the border
border <- tribble(~long, ~lat, -3.05, 54.98, -2.86, 55.11, -2.68, 55.22, -2.35, 55.36, -2.17, 55.46, -2.25, 55.64, -2.03, 55.81)
isles <- map_data("world", c("UK", "Ireland")) |> mutate(x = long * sq, covered = region == "UK" & !coalesce(subregion, "") %in% "Scotland")
main  <- isles |> filter(subregion == "Great Britain") |> filter(group == group[which.max(table(group)[as.character(group)])])
near  <- \(p) which.min((main$long - p$long)^2 + (main$lat - p$lat)^2)
ends  <- sort(c(near(border[1, ]), near(border[nrow(border), ])))
inner <- main[ends[1]:ends[2], c("long", "lat")]
outer <- main[c(ends[2]:nrow(main), 1:ends[1]), c("long", "lat")]
north <- if (max(inner$lat) > max(outer$lat)) inner else outer
tail_gap <- \(d) (north$long[nrow(north)] - d$long[1])^2 + (north$lat[nrow(north)] - d$lat[1])^2
scots <- bind_rows(north, if (tail_gap(border) < tail_gap(border[nrow(border):1, ])) border else border[nrow(border):1, ]) |> mutate(x = long * sq)
tall  <- stacks |> slice_max(n, n = 8) |>
  mutate(ty = y + (coins - 1) * thick, east = x > 0.25,
         tx = case_when(east ~ 1.28, short == "Wiltshire" ~ x - 0.14, .default = x),
         ly = case_when(short == "Norfolk" ~ ty, short == "Suffolk" ~ ty, short == "Essex" ~ 52.12, short == "Kent" ~ 51.55, short == "Wiltshire" ~ ty, .default = ty + 0.22),
         h  = case_when(east ~ 0, short == "Wiltshire" ~ 1, .default = 0.5))
east  <- stacks |> filter(short %in% c("Norfolk", "Suffolk", "Essex", "Kent")) |> summarise(n = sum(n)) |> pull(n)

p1 <- ggplot() +
  geom_polygon(data = isles, aes(x, lat, group = group, fill = covered), colour = "#14161C", linewidth = 0.4) +
  scale_fill_manual(values = c(`TRUE` = "#3A4150", `FALSE` = "#22262F"), guide = "none") +
  geom_polygon(data = scots, aes(x, lat), fill = "#22262F") +
  geom_segment(data = filter(tall, east), aes(x + 0.1, ty, xend = tx - 0.05, yend = ly), colour = "grey60", linewidth = 0.35) +
  geom_polygon(data = pile, aes(px, py, group = id), fill = gold, colour = coin, linewidth = 0.22) +
  geom_text_repel(data = tall, aes(tx, ly, label = paste0(short, "\n", comma(n)), hjust = h), force = 0, force_pull = 0, box.padding = 0, point.size = NA, segment.colour = NA,
                  size = 3.8, lineheight = 0.95, colour = "grey95", fontface = "bold", bg.color = "#14161C", bg.r = 0.14) +
  annotate("text", x = -4.2 * sq, y = 55.75, label = "Scotland has\nits own law", size = 3.5, fontface = "italic", colour = "grey58", lineheight = 0.95) +
  coord_equal(xlim = c(-8.2 * sq, 3.15 * sq), ylim = c(49.9, 56), expand = FALSE) +
  labs(
    title    = "Buried treasure piles up in the east",
    subtitle = paste0("Treasure finds by county, 1998 to 2025. One coin is about ", per, " finds. Norfolk, Suffolk, Essex and\nKent hold ", percent(east / sum(totals$n), 1), " of all ", comma(sum(totals$n)), "."),
    x = NULL, y = NULL,
    caption = paste0(src, "\nNo data for 2009 to 2011. Areas with fewer than 25 finds have no coin. Stacks stand near the centre of each area.")
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())
ggsave("plot1.png", p1, width = 10.4, height = 10.8, dpi = 300, bg = "#14161C")

# ---- Plot 2: the national total ---------------------------------------------
groups <- c("Norfolk, Suffolk, Essex", "Rest of England", "Wales and Northern Ireland")
bands <- finds |>
  mutate(part = case_when(country != "England" ~ groups[3], short %in% c("Norfolk", "Suffolk", "Essex") ~ groups[1], .default = groups[2]) |> factor(groups)) |>
  summarise(n = sum(n), .by = c(year, part))
west  <- bands |> filter(part == groups[3])
times <- round(at(2025) / at(1998))

p2 <- ggplot(bands, aes(year, n)) +
  annotate("rect", xmin = 2008.55, xmax = 2011.45, ymin = 0, ymax = 1050, fill = "grey95") +
  annotate("text", x = 2010, y = 520, label = "no data", size = 3.6, fontface = "italic", colour = "grey45", angle = 90) +
  geom_col(aes(fill = part), width = 0.82, colour = "white", linewidth = 0.4, position = position_stack(reverse = TRUE)) +
  geom_text(data = filter(yearly, year %in% c(1998, 2008, 2012, 2019, 2020, 2025)), aes(label = comma(n)), vjust = -0.6, size = 3.8, fontface = "bold", colour = "grey15") +
  annotate("segment", x = 2020.25, y = 1540, xend = 2020.25, yend = at(2020) + 110, colour = "grey45", linewidth = 0.4, arrow = arrow(length = unit(0.07, "in"), type = "closed")) +
  annotate("text", x = 2020.4, y = 1625, label = paste0("The first lockdown year:\ndown ", percent(1 - at(2020) / at(2019), 1), " on 2019"), hjust = 0.5, size = 3.7, lineheight = 0.95, colour = "grey15") +
  scale_fill_manual(values = c("#C98F12", "#EBC873", teal) |> set_names(groups)) +
  scale_x_continuous(breaks = c(1998, 2002, 2006, 2012, 2016, 2020, 2025), expand = expansion(add = 0.4)) +
  scale_y_continuous(labels = comma, limits = c(0, 1900), expand = c(0, 0)) +
  labs(
    title    = paste0("Treasure finds have grown ", c("sevenfold", "eightfold", "ninefold", "tenfold")[times - 6], " in a generation"),
    subtitle = paste0("Reported finds a year. Wales and Northern Ireland went from ", west$n[west$year == 1998], " in 1998 to ", west$n[west$year == 2025], " in 2025."),
    x = NULL, y = NULL, fill = NULL, caption = paste0(src, ". The 2025 figure is provisional.")
  ) +
  theme_tt(grid = "y")
ggsave("plot2.png", p2, width = 11, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 3: a decade of change by area -------------------------------------
moves <- finds |>
  mutate(era = case_when(year %in% 2012:2014 ~ "a", year %in% 2022:2024 ~ "b")) |>
  filter(!is.na(era)) |>
  summarise(n = sum(n) / 3, .by = c(short, era)) |>
  pivot_wider(names_from = era, values_from = n) |>
  slice_max(a + b, n = 24) |>
  mutate(ratio = b / a, short = fct_reorder(short, b), kind = case_when(ratio >= 1.5 ~ "Up by half or more", b > a ~ "Up", .default = "Down"))
star   <- moves |> slice_max(ratio, n = 1)
leader <- moves |> filter(short == "Norfolk")

p3 <- ggplot(moves, aes(y = short, colour = kind)) +
  geom_segment(aes(a, short, xend = b, yend = short), linewidth = 1.5, arrow = arrow(length = unit(0.09, "in"), type = "closed"), linejoin = "mitre") +
  geom_point(aes(a), size = 2.6) +
  geom_text(aes(pmax(a, b) + 2.2, label = if_else(ratio >= 1.995, paste0("\u00D7", number(ratio, 0.1)), percent(ratio - 1, 1, style_positive = "plus"))), hjust = 0, size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = c("Up by half or more" = "#B97A00", "Up" = "#8C8C8C", "Down" = "#2F5FA8")) +
  scale_x_continuous(limits = c(0, 128), expand = c(0, 0)) +
  labs(
    title    = paste0("Norfolk stood still while ", star$short, " nearly ", if (star$ratio < 4) "quadrupled" else "quintupled"),
    subtitle = "Treasure finds a year, from the average of 2012 to 2014 to the average of 2022 to 2024",
    x = "Finds a year", y = NULL, colour = NULL, caption = paste0(src, ". The 24 areas with the most finds in these years.")
  ) +
  theme_tt(grid = "x")
ggsave("plot3.png", p3, width = 10, height = 9, dpi = 300, bg = "white")

# ---- Plot 4: what lockdown did ----------------------------------------------
lock <- finds |>
  filter(year %in% 2018:2021) |>
  summarise(before = sum(n[year %in% 2018:2019]) / 2, during = sum(n[year %in% 2020:2021]) / 2, .by = short) |>
  filter(before >= 12) |>
  mutate(change = during / before - 1, short = fct_reorder(short, change), up = change > 0)
nation <- (at(2020) + at(2021)) / (at(2018) + at(2019)) - 1

p4 <- ggplot(lock, aes(change, short)) +
  geom_vline(xintercept = nation, linetype = "22", colour = "grey40", linewidth = 0.4) +
  geom_segment(aes(x = 0, xend = change, yend = short, colour = up), linewidth = 0.9) +
  geom_point(aes(colour = up, size = before)) +
  geom_text(aes(change + if_else(up, 1, -1) * (0.02 + 0.03 * sqrt(before / 80)), label = percent(change, 1, style_positive = "plus"), hjust = if_else(up, 0, 1)), size = 3.4, colour = "grey20") +
  geom_vline(xintercept = 0, colour = "grey30", linewidth = 0.4) +
  annotate("text", x = nation + 0.015, y = nlevels(lock$short) + 0.9, label = paste0("all areas ", percent(nation, 1)), hjust = 1.05, size = 3.5, fontface = "italic", colour = "grey35") +
  scale_colour_manual(values = c(`TRUE` = "#B97A00", `FALSE` = "#2F5FA8"), guide = "none") +
  scale_size_area(max_size = 8, breaks = c(20, 50, 80), name = "Finds a year before", guide = guide_legend(override.aes = list(colour = "grey55"))) +
  scale_x_continuous(labels = percent, limits = c(-0.8, 1.15), breaks = seq(-0.5, 0.5, 0.5)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.6))) +
  labs(
    title    = paste0("Lockdown hit most counties, yet ", sum(lock$up), " of ", nrow(lock), " found more"),
    subtitle = "Change in finds from 2018 and 2019 to 2020 and 2021",
    x = NULL, y = NULL, caption = paste0(src, ". Areas with at least 12 finds a year before the pandemic.")
  ) +
  theme_tt(grid = "x")
ggsave("plot4.png", p4, width = 9.8, height = 9.6, dpi = 300, bg = "white")

# ---- Plot 5: treasure per field ---------------------------------------------
# Approximate land areas in square kilometres, entered by hand
land <- tribble(~short, ~km2,
  "Norfolk", 5380, "Suffolk", 3800, "Essex", 3670, "Hampshire", 3770, "Kent", 3740, "Lincolnshire", 5920, "North Yorkshire", 8310, "Wiltshire", 3490,
  "Dorset", 2650, "Oxfordshire", 2610, "Somerset", 4170, "Isle of Wight", 380)
fields <- totals |>
  inner_join(land, by = "short") |>
  mutate(rate = n / km2 * 100, side = sqrt(km2)) |>
  arrange(desc(rate)) |>
  mutate(i = row_number() - 1, cx = i %% 4 * 102, cy = -(i %/% 4) * 122)
set.seed(1998)
spots <- fields |>
  uncount(n) |>
  mutate(x = cx + runif(n(), -0.485, 0.485) * side, y = cy + (0.015 + runif(n()) * 0.97) * side)
wight <- filter(fields, short == "Isle of Wight"); norf <- filter(fields, short == "Norfolk")

p5 <- ggplot(fields) +
  geom_rect(aes(xmin = cx - side / 2, xmax = cx + side / 2, ymin = cy, ymax = cy + side), fill = "#5E7F4B") +
  geom_point(data = spots, aes(x, y), shape = 21, size = 0.95, stroke = 0.12, fill = "#FFD257", colour = "#7A5200") +
  geom_text(aes(cx, cy - 6, label = short), size = 4.3, fontface = "bold", colour = "grey12") +
  geom_text(aes(cx, cy - 13.5, label = paste0(number(rate, 1), " per 100 km\u00B2")), size = 3.7, colour = "grey35") +
  coord_equal(clip = "off", xlim = c(-48, 354), ylim = c(-262, 80), expand = FALSE) +
  labs(
    title    = "Acre for acre, the Isle of Wight beats Norfolk",
    subtitle = paste0("Squares are drawn to each county's land area, with one gold dot for each find since 1998.\nThe island has ", comma(wight$n), " finds to Norfolk's ", comma(norf$n),
                      ", but ", number(wight$rate / norf$rate, 0.1), " times as many for its size."),
    x = NULL, y = NULL, caption = paste0(src, ". The 11 areas with the most finds, and the Isle of Wight.\nDots are scattered at random inside each square and do not mark real sites. Land areas are approximate.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())
ggsave("plot5.png", p5, width = 11.5, height = 11.2, dpi = 300, bg = "white")
