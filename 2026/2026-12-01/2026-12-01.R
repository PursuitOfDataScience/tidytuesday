# TidyTuesday 2026-12-01: Catholic Miracles
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-01
# 1,990 apparitions, healings, stigmata, relics and images collected from three devotional websites.

library(tidyverse)
library(scales)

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

src  <- "Source: TidyTuesday 2026-12-01, miraclehunter.com, miracolieucaristici.org and lourdes-france.com"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/"

night <- "#14161C"
kinds <- c("Marian Apparition" = "#4F7BE0", "Miraculous Image" = "#D9A21B", "Eucharistic Miracle" = "#C8372F", "Incorrupt Body" = "#2FA36B",
           "Stigmata" = "#D9681F", "Lourdes Healing" = "#4FB3C9")

# About 500 dates such as "15 August 1917" were read as the year 15 when the data was compiled.
# Each source table is in date order, so those years are rebuilt from the rows on either side.
rebuild <- function(year, ok) {
  if (all(ok)) return(year)
  i <- which(ok); g <- runmed(year[i], 5)
  replace(year, !ok, round(approx(i, g, which(!ok), rule = 2)$y))
}
miracles <- read_csv(paste0(base, "catholic_miracles.csv"), show_col_types = FALSE) |>
  arrange(event_id |> str_extract("\\d+") |> as.integer()) |>
  mutate(ok = year > 31, modern = category == "Marian Apparition" & approval_status != "Approved (traditional/episcopal)",
         list = paste(category, cumany(modern)), .by = category) |>
  filter(ok | category != "Eucharistic Miracle") |>   # the Eucharistic table is not in date order
  mutate(year = rebuild(year, ok), .by = list) |>
  mutate(born = as.numeric(str_match(details, "\\((\\d{4})\\s*-\\s*\\d{4}\\)")[, 2]), died = as.numeric(str_match(details, "\\(\\d{4}\\s*-\\s*(\\d{4})\\)")[, 2]),
         year = if_else(category == "Stigmata" & !ok & !is.na(born), pmin(pmax(year, born + 15), pmax(died, born + 15)), year),
         century = year %/% 100 + 1)
mended <- sum(!miracles$ok)
note   <- paste0(src, "\n", mended, " years were stored as a day of the month and are rebuilt from neighbouring entries.")

# ---- Plot 1: a rose window ---------------------------------------------------------------------------
rings <- names(kinds)[c(6, 5, 4, 3, 2, 1)]
glass <- count(miracles, category, century) |>
  complete(category = rings, century = 1:21, fill = list(n = 0)) |>
  mutate(ring = match(category, rings), shine = sqrt(n / max(n)),
         colour = map2_chr(kinds[category], shine, \(k, s) rgb(colorRamp(c("#20232C", k, colorRampPalette(c(k, "white"))(9)[4]))(pmin(1, s^0.62)) / 255)))
turn  <- 2 * pi / 22
pane  <- glass |> mutate(id = row_number()) |>
  cross_join(tibble(e = c(seq(0, 1, length.out = 12), rep(NA, 12)), f = c(rep(NA, 12), seq(1, 0, length.out = 12)))) |>
  mutate(a = (century - 0.5 + coalesce(e, f)) * turn, r = 1.1 + ring - if_else(is.na(e), 1, 0), x = r * sin(a), y = r * cos(a))
roman <- as.character(as.roman(1:21))
rim   <- tibble(century = 1:21, a = century * turn, lab = roman)
best  <- glass |> summarise(n = sum(n), .by = century) |> slice_max(n, n = 1)

p1 <- ggplot(pane, aes(x, y)) +
  geom_polygon(aes(group = id, fill = colour), colour = "#0B0C10", linewidth = 1.3) +
  geom_text(data = filter(glass, n > 0), aes((0.62 + ring) * sin(century * turn), (0.62 + ring) * cos(century * turn), label = n), colour = "white", size = 2.9) +
  geom_text(data = rim, aes(7.5 * sin(a), 7.5 * cos(a), label = lab), colour = "grey80", size = 3.8, fontface = "bold") +
  geom_point(data = tibble(category = names(kinds), i = 1:6), aes(8.8, 5.6 - i * 0.62, colour = category), size = 4.5) +
  geom_text(data = tibble(category = names(kinds), i = 1:6), aes(9.15, 5.6 - i * 0.62, label = category), colour = "grey88", size = 3.8, hjust = 0) +
  annotate("text", x = 8.65, y = 5.65, label = "From the rim to the centre", hjust = 0, colour = "grey60", size = 3.5) +
  scale_fill_identity() + scale_colour_manual(values = kinds, guide = "none") +
  coord_equal(xlim = c(-7.8, 12.6), clip = "off") +
  labs(
    title    = "Two thousand years of miracles in a rose window",
    subtitle = paste0(comma(nrow(miracles)), " recorded miracles by century, clockwise from the first. The brighter the glass, the more there are.\n",
                      "The twentieth century alone has ", comma(best$n), "."),
    x = NULL, y = NULL, caption = note
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 11.6, height = 9.8, dpi = 300, bg = night)

# ---- Plot 2: candles for the modern apparitions ---------------------------------------------------------
rulings <- c("Some approval by the Church", "No decision", "Ruled against")
claims <- miracles |>
  filter(category == "Marian Apparition", year >= 1900) |>
  mutate(says = str_squish(str_to_lower(approval_status)),
         ruling = case_when(str_detect(says, "^no |uninvestigated$|^not investigated|^under ") & !str_detect(says, "approved for") ~ "No decision",
                            str_detect(says, "approved|approval|recognized by|^established as supernatural|recognition of supernaturality|acknowledging|authorized|permitted") &
                              !str_detect(says, "established as not") ~ "Some approval by the Church",
                            str_detect(says, "negative|not established|not supernatural|prohibited|constat") ~ "Ruled against",
                            str_detect(says, "imprimatur|pilgrimage|shrine|church was built|nihil|encouraged|worship|faith expression") ~ "Some approval by the Church",
                            .default = "No decision") |> factor(rulings),
         decade = year %/% 10 * 10) |>
  arrange(decade, ruling) |>
  mutate(k = row_number() - 1, col = k %% 45, line = k %/% 45, .by = decade)
rack <- claims |> summarise(lines = max(line) + 1, n = n(), .by = decade) |> mutate(top = -(cumsum(lag(lines, default = 0)) * 1.75 + (row_number() - 1) * 0.6))
claims <- left_join(claims, rack, by = "decade") |> mutate(y = top - line * 1.75)
r <- count(claims, ruling) |> deframe()
flame <- tibble(t = seq(0, 2 * pi, length.out = 30)) |> mutate(fx = 0.17 * sin(t) * (1 - cos(t)) / 1.3, fy = 0.26 * cos(t) * -1)
fires <- claims |> filter(ruling == rulings[1]) |> mutate(id = row_number()) |> cross_join(flame)

p2 <- ggplot(claims) +
  geom_point(data = filter(claims, ruling == rulings[1]), aes(col, y + 1.3), colour = "#FFB84D", size = 8, alpha = 0.16, stroke = 0) +
  geom_rect(aes(xmin = col - 0.24, xmax = col + 0.24, ymin = y, ymax = y + if_else(ruling == rulings[3], 0.35, 1), fill = ruling)) +
  geom_polygon(data = fires, aes(col + fx * 1.3, y + 1.36 + fy * 1.3, group = id), fill = "#FFC24A") +
  geom_text(data = rack, aes(-1.2, top + 0.36, label = paste0(decade, "s")), hjust = 1, colour = "grey88", size = 3.8, fontface = "bold") +
  geom_text(data = rack, aes(45.2, top + 0.36, label = n), hjust = 0, colour = "grey60", size = 3.5) +
  scale_fill_manual(values = set_names(c("#FFF1CF", "#6B7080", "#A8392F"), rulings), name = NULL,
                    labels = paste0(rulings, "  ", r[rulings])) +
  coord_equal(xlim = c(-4, 47), clip = "off") +
  labs(
    title    = paste0(r[[1]], " candles lit for ", nrow(claims), " apparitions of Mary"),
    subtitle = paste0("Every reported apparition of Mary since 1900, by decade. A lit candle met with some form of approval,\n",
                      "a red stub was ruled against. ", percent(r[[2]] / sum(r), 1), " never got a decision."),
    x = NULL, y = NULL, caption = paste0(note, "\nApproval covers permission for worship or for publishing the messages, not only recognition as supernatural.")
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot2.png", p2, width = 11.6, height = 11.6, dpi = 300, bg = night)

# ---- Plot 3: what each country is known for ----------------------------------------------------------------
tidy_land <- function(x) case_when(
  str_detect(x, "Ital|Lazio|Calabria|Lombard|Campania|Liguria|Tuscany|Marche|Umbria|Venice|Venet|Trent|Apulia|Piem|Piedm|Sardinia|Naples|Grosseto|Valvasone|Emilia|Tyroi") ~ "Italy",
  str_detect(x, "^Fran|Alsace|Pibrac") ~ "France", str_detect(x, "England|Scotland|Britain|N\\. Ireland") ~ "United Kingdom",
  str_detect(x, "Ireland") ~ "Ireland", str_detect(x, "^Ph") ~ "Philippines", str_detect(x, "Holland|Netherlands|Paesi") ~ "Netherlands",
  str_detect(x, "Autria|Austria") ~ "Austria", str_detect(x, "Bavaria") ~ "Germany", str_detect(x, "^Canada|^Can$") ~ "Canada",
  str_detect(x, "Egypt|Alexandria") ~ "Egypt", str_detect(x, "Constantinople|Istanbul|Asia Minor") ~ "Turkey", .default = x)
lands <- miracles |> mutate(land = tidy_land(country)) |> filter(!is.na(land)) |> count(land, category) |>
  mutate(all = sum(n), .by = land) |> filter(land %in% (tidy_land(miracles$country) |> table() |> sort(decreasing = TRUE) |> names())[1:16]) |>
  mutate(land = fct_reorder(land, all), category = factor(category, names(kinds)))
sums <- distinct(lands, land, all)
lead3 <- sort(sums$all, decreasing = TRUE)[1:3]

p3 <- ggplot(lands, aes(category, land)) +
  geom_point(aes(size = n, fill = category), shape = 21, colour = "white", stroke = 0.4) +
  geom_text(data = filter(lands, n >= 60), aes(label = n), size = 3.2, colour = "white", fontface = "bold") +
  geom_text(data = filter(lands, n < 60), aes(label = n), size = 3.2, colour = "grey20", nudge_x = 0.24) +
  geom_text(data = sums, aes(x = 6.75, label = all), size = 3.9, colour = "grey15", fontface = "bold", hjust = 1) +
  annotate("text", x = 6.75, y = nrow(sums) + 1, label = "all", hjust = 1, size = 3.6, colour = "grey40") +
  scale_size_area(max_size = 18, guide = "none") + scale_fill_manual(values = kinds, guide = "none") +
  scale_x_discrete(position = "top", labels = \(x) str_replace(x, " ", "\n"), expand = expansion(add = c(0.7, 1))) +
  scale_y_discrete(expand = expansion(add = c(0.8, 1.6))) +
  labs(
    title    = "Italy has more miracles than its next two rivals together",
    subtitle = paste0("Recorded miracles by country and kind, for the 16 countries with the most.\nItaly counts ", lead3[1], ", against ", lead3[2] + lead3[3],
                      " for France and the United States."),
    x = NULL, y = NULL, caption = paste0(src, ". Entries without a country are left out.")
  ) +
  theme_tt() +
  theme(axis.text.x = element_text(lineheight = 0.95, size = rel(0.95)))

ggsave("plot3.png", p3, width = 9.8, height = 9.4, dpi = 300, bg = "white")

# ---- Plot 4: the cures that Lourdes accepted ---------------------------------------------------------------
cures <- miracles |> filter(category == "Lourdes Healing") |>
  mutate(year = as.numeric(str_extract(details, "\\d{4}$"))) |> arrange(year) |>
  mutate(k = row_number(), .by = year)
gaps  <- cures |> distinct(year) |> mutate(upto = lead(year), gap = upto - year) |> slice_max(gap, n = 2) |> arrange(year)
peak  <- cures |> count(year) |> slice_max(n, n = 1)
early <- sum(between(cures$year, 1907, 1913))

p4 <- ggplot(cures, aes(year, k)) +
  geom_segment(aes(x = year, xend = year, y = 0, yend = k), colour = "grey78", linewidth = 0.4) +
  geom_point(size = 3.7, colour = "#1F7F98") +
  geom_segment(data = gaps, aes(x = year + 1.5, xend = upto - 1.5, y = 4.4, yend = 4.4), colour = "grey30", linewidth = 0.5,
               arrow = arrow(ends = "both", length = unit(0.08, "inches"), type = "closed")) +
  geom_text(data = gaps, aes(x = (year + upto) / 2, y = 5.3, label = paste0(gap, " years\nwithout one")), size = 3.9, colour = "grey15", lineheight = 0.95) +
  annotate("text", x = peak$year + 2.2, y = peak$n - 0.2, label = paste0(peak$n, " in ", peak$year), hjust = 0, size = 4, fontface = "bold", colour = "grey15") +
  scale_x_continuous(breaks = seq(1860, 2020, 20), expand = expansion(mult = 0.03)) +
  scale_y_continuous(breaks = NULL, expand = expansion(add = c(0, 1))) +
  labs(
    title    = paste0("Half of the Lourdes miracles were recognised in seven years"),
    subtitle = paste0("Each bead is a cure, placed in the year the Church declared it miraculous. ", early, " of the ", nrow(cures), " listed here\n",
                      "date from 1907 to 1913."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.line.x = element_line(colour = "grey40"))

ggsave("plot4.png", p4, width = 11.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 5: how old the visionaries are ---------------------------------------------------------------------
ages <- miracles |> filter(category == "Marian Apparition", year >= 1900) |>
  mutate(age = str_extract_all(details, "(?<=\\()\\d{1,2}(?=\\))")) |> unnest(age) |> filter(!is.na(age)) |>
  mutate(age = as.numeric(age), young = if_else(age < 18, "Under 18", "Adult")) |>
  arrange(age) |> mutate(k = row_number(), .by = age)
mode_age <- ages |> count(age) |> slice_max(n, n = 1, with_ties = FALSE)

p5 <- ggplot(ages, aes(age, k)) +
  geom_point(aes(colour = young), size = 2.9) +
  geom_vline(xintercept = 17.5, linetype = "22", colour = "grey50", linewidth = 0.4) +
  annotate("text", x = 19.4, y = 15.5, label = paste0("The most common age is ", mode_age$age, ", with ", mode_age$n, " visionaries"), hjust = 0, size = 4, colour = "grey15", lineheight = 0.95) +
  annotate("segment", x = 19, xend = mode_age$age + 0.8, y = 15.6, yend = mode_age$n, colour = "grey50", linewidth = 0.4) +
  scale_colour_manual(values = c("Under 18" = "#2468B4", "Adult" = "#D9762B"), breaks = c("Under 18", "Adult"), name = NULL) +
  scale_x_continuous(breaks = seq(0, 80, 10), expand = expansion(mult = 0.02)) +
  scale_y_continuous(breaks = NULL, expand = expansion(add = c(0.7, 1))) +
  coord_equal() +
  labs(
    title    = "She appears to children, and mostly around twelve",
    subtitle = paste0("Ages of ", nrow(ages), " people who reported seeing Mary since 1900, wherever an age is given.\n",
                      percent(mean(ages$age < 18), 1), " were minors."),
    x = "Age at the apparition", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 11.4, height = 5, dpi = 300, bg = "white")
