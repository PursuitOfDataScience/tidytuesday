# TidyTuesday 2026-12-15: Time Person of the Year
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-15
# A century of covers: who they were, how old, what they did and who just missed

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

src <- "Source: TidyTuesday 2026-12-15, Wikipedia"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-15/"
red  <- "#C8372F"
kind <- c("Man" = "#2F5FA8", "Woman" = "#D99B1C", "Group, idea or object" = "#9A9A9A")

poty <- read_csv(paste0(base, "clean_table.csv"), show_col_types = FALSE) |>
  mutate(
    person = gender != "Group, idea or object",
    born   = if_else(person, as.numeric(str_extract(lifetime, "\\d{4}")), NA),
    died   = if_else(person, as.numeric(str_extract(lifetime, "\\d{4}$")), NA),
    died   = if_else(str_detect(lifetime, "^Born"), NA, died),
    age    = year - born
  )
last_year <- max(poty$year)

# ---- Plot 1: a wall of one hundred covers -----------------------------------
wall <- poty |>
  mutate(slot = row_number(), of = n(), .by = year) |>
  mutate(
    i = year - min(year), col = i %% 10, row = i %/% 10,
    top = 0.20 - 0.32 * (slot - 1), bottom = if_else(of == 1, -0.44, top - 0.32),
    label = map2_chr(str_remove(name, "^The "), if_else(of == 1, 11, 14), str_wrap),
    widest = map_int(str_split(label, "\n"), \(l) max(nchar(l)))
  )
solo <- poty |> filter(n() == 1, .by = year) |> filter(gender == "Woman")

p1 <- ggplot(wall) +
  geom_rect(data = distinct(wall, year, col, row), aes(xmin = col - 0.44, xmax = col + 0.44, ymin = -row - 0.48, ymax = -row + 0.46), fill = red) +
  geom_rect(aes(xmin = col - 0.39, xmax = col + 0.39, ymin = -row + bottom, ymax = -row + top, fill = gender), colour = red, linewidth = 0.5) +
  geom_text(aes(col, -row + (top + bottom) / 2, label = label, size = widest > 11), lineheight = 0.9, colour = "white", fontface = "bold") +
  geom_text(data = distinct(wall, year, col, row), aes(col, -row + 0.33, label = year), size = 4, colour = "white", fontface = "bold", family = "serif") +
  scale_size_manual(values = c(`FALSE` = 2.75, `TRUE` = 2.3), guide = "none") +
  scale_fill_manual(values = c("Man" = "#33507A", "Woman" = "#B97A00", "Group, idea or object" = "#6B6B6B"), breaks = names(kind)) +
  coord_equal(ratio = 1.15, expand = FALSE, xlim = c(-0.5, 9.5), ylim = c(-9.55, 0.52)) +
  labs(
    title    = paste0("In ", n_distinct(poty$year), " years, a woman had the cover to herself ", c("four", "five", "six", "seven", "eight")[nrow(solo) - 3], " times"),
    subtitle = paste0("Every Time Person of the Year from ", min(poty$year), " to ", last_year, ". ", c("One", "Two", "Three")[sum(poty$gender == "Woman") - nrow(solo)], " more shared it with a man."),
    x = NULL, y = NULL, fill = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())
ggsave("plot1.png", p1, width = 11.5, height = 14.4, dpi = 300, bg = "white")

# ---- Plot 2: lives before and after the cover -------------------------------
lives <- poty |>
  filter(person) |>
  summarise(first = min(year), born = born[1], died = died[1], gender = gender[1], .by = name) |>
  mutate(end = coalesce(died, last_year), after = end - first) |>
  arrange(born, first) |>
  mutate(y = -row_number())
named <- poty |> filter(person) |> left_join(select(lives, name, y), by = "name")
gone  <- lives |> filter(!is.na(died))
long  <- slice_max(gone, after, n = 1)
quick <- gone |> filter(after == min(after))
tags  <- lives |> filter(name %in% c(long$name, quick$name, "Soong Mei-ling", "Henry Kissinger", "John F. Kennedy", "Martin Luther King Jr."))

p2 <- ggplot(lives) +
  geom_segment(aes(born, y, xend = first, yend = y), linewidth = 1.5, colour = "grey82") +
  geom_segment(aes(first, y, xend = end, yend = y, colour = gender), linewidth = 1.5) +
  geom_point(data = filter(lives, is.na(died)), aes(end + 0.6, y, colour = gender), shape = 62, size = 2.6) +
  geom_point(data = named, aes(year, y), shape = 22, size = 2.3, fill = "white", colour = red, stroke = 1.1) +
  geom_text(aes(born - 1.2, y, label = name), hjust = 1, size = 2.95, colour = "grey15") +
  geom_text(data = tags, aes(end + 1.5, y, label = if_else(after == 1, "1 year", paste(after, "years"))), hjust = 0, size = 3.1, fontface = "bold", colour = "grey15") +
  scale_x_continuous(breaks = seq(1880, 2020, 20), limits = c(1845, last_year + 11), position = "top", expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(add = 0.8)) +
  scale_colour_manual(values = kind) +
  labs(
    title    = paste0(long$name, " outlived the honour by ", long$after, " years"),
    subtitle = paste0("Lives of all ", nrow(lives), " people named on their own or as a pair. Grey is life before the cover, colour is life after it,\nand each red square is a cover. An arrow means still living. ",
                      str_flatten(quick$name, ", ", " and "), " died the year after."),
    x = NULL, y = NULL, colour = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_blank())
ggsave("plot2.png", p2, width = 11.5, height = 14.5, dpi = 300, bg = "white")

# ---- Plot 3: age when named -------------------------------------------------
people <- poty |> filter(person) |> mutate(decade = (year - min(poty$year)) %/% 10)
steps  <- people |> summarise(med = median(age), .by = decade) |> mutate(from = min(poty$year) + decade * 10 - 0.5, to = from + 10)
young  <- people |> filter(age < 30)
marks  <- bind_rows(young, slice_max(people, age, n = 3), filter(people, name %in% c("Elizabeth II", "Martin Luther King Jr.", "Taylor Swift", "Mark Zuckerberg", "Jeff Bezos", "Dario Amodei", "Lech Wa\u0142\u0119sa"))) |>
  distinct(name, year) |>
  mutate(tag = TRUE)
marks <- people |> left_join(marks, by = c("name", "year")) |> mutate(tag = if_else(is.na(tag), "", paste0(name, ", ", age)))

p3 <- ggplot(people, aes(year, age)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = 30, fill = "#FBEFD5") +
  annotate("text", x = 1928, y = 14.6, label = "under 30", hjust = 0, size = 3.6, fontface = "italic", colour = "grey40") +
  geom_segment(data = steps, aes(from, med, xend = to, yend = med), linewidth = 4.5, colour = "grey86", lineend = "butt") +
  geom_point(aes(fill = gender), shape = 21, colour = "white", size = 3.8, stroke = 0.6) +
  geom_text_repel(data = marks, aes(label = tag), max.overlaps = Inf, size = 3.4, colour = "grey15", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.45, point.padding = 0.25, min.segment.length = 0.3, segment.colour = "grey60", seed = 4) +
  scale_fill_manual(values = kind[1:2]) +
  scale_x_continuous(breaks = seq(1930, 2020, 10), expand = expansion(mult = 0.02)) +
  scale_y_continuous(breaks = seq(20, 80, 10), limits = c(12, 84), expand = c(0, 0)) +
  labs(
    title    = paste0("Only ", c("two", "three", "four", "five", "six")[n_distinct(young$name) - 1], " people made the cover before turning 30"),
    subtitle = paste0("Age reached in the year of the cover. The median is ", round(median(people$age)), " and grey bars show it for each ten covers."),
    x = NULL, y = "Age", fill = NULL, caption = src
  ) +
  theme_tt(grid = "y")
ggsave("plot3.png", p3, width = 11, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: what they did, ten covers at a time ----------------------------
roles <- list(
  "US presidents"                  = c("Franklin D. Roosevelt", "Harry S. Truman", "John F. Kennedy", "Lyndon B. Johnson", "Richard Nixon", "Jimmy Carter", "Ronald Reagan",
                                       "George H. W. Bush", "Bill Clinton", "George W. Bush", "Barack Obama", "Donald Trump", "Joe Biden"),
  "Leaders of other countries"     = c("Pierre Laval", "Haile Selassie", "Chiang Kai-shek", "Soong Mei-ling", "Adolf Hitler", "Joseph Stalin", "Winston Churchill", "Mohammad Mosaddegh",
                                       "Elizabeth II", "Konrad Adenauer", "Nikita Khrushchev", "Charles de Gaulle", "Willy Brandt", "Faisal", "Anwar Sadat", "Deng Xiaoping", "Ruhollah Khomeini",
                                       "Yuri Andropov", "Corazon Aquino", "Mikhail Gorbachev", "Vladimir Putin", "Angela Merkel", "Volodymyr Zelenskyy"),
  "US officials and generals"      = c("Hugh S. Johnson", "George C. Marshall", "James F. Byrnes", "John Foster Dulles", "William Westmoreland", "Henry Kissinger", "John Sirica",
                                       "Newt Gingrich", "Ken Starr", "Rudy Giuliani", "Ben Bernanke", "Kamala Harris"),
  "Business and technology"        = c("Walter Chrysler", "Owen D. Young", "Harlow Curtice", "The Computer", "Peter Ueberroth", "Ted Turner", "Andrew Grove", "Jeff Bezos", "Mark Zuckerberg",
                                       "Elon Musk", "The Architects of AI", "Dario Amodei"),
  "Faith, protest, science, fame"  = c("Charles Lindbergh", "Mahatma Gandhi", "Wallis Simpson", "John XXIII", "Martin Luther King Jr.", "Lech Wa\u0142\u0119sa", "John Paul II", "David Ho",
                                       "Francis", "Greta Thunberg", "Taylor Swift", "U.S. Scientists", "The Apollo 8 astronauts", "The Peacemakers", "The Endangered Earth")
) |> enframe("role", "name") |> unnest(name)
# Eisenhower was a general on the 1944 cover and president on the 1959 one
jobs <- poty |>
  left_join(roles, by = "name") |>
  mutate(
    role = case_when(name == "Dwight D. Eisenhower" & year < 1953 ~ "US officials and generals",
                     name == "Dwight D. Eisenhower" ~ "US presidents",
                     is.na(role) & !person ~ "Ordinary people", .default = role),
    decade = (year - min(year)) %/% 10
  )
stopifnot(!anyNA(jobs$role))
order4 <- c("US presidents", "Leaders of other countries", "US officials and generals", "Business and technology", "Faith, protest, science, fame", "Ordinary people")
grid4 <- jobs |>
  arrange(year) |>
  mutate(k = row_number() - 1, .by = c(role, decade)) |>
  mutate(r = match(role, order4), x = decade * 4.2 + k %% 3, y = -r * 4.1 - k %/% 3)
sums4 <- count(jobs, role) |> mutate(r = match(role, order4))
heads <- tibble(decade = 0:9, a = min(poty$year) + decade * 10, lab = paste0(a, "\nto ", a + 9))
tones <- c("#2F5FA8", "#B5342A", "#6C89B8", "#D99B1C", "#7A6AA8", "#3E9C78") |> set_names(order4)
share <- jobs |> summarise(old = sum(role == order4[2] & decade < 3), new = sum(role == order4[2] & decade >= 7),
                           pold = sum(role == "Ordinary people" & decade < 3), pnew = sum(role == "Ordinary people" & decade >= 7))

p4 <- ggplot(grid4) +
  annotate("segment", x = -1, xend = 41.6, y = -(1:7) * 4.1 + 1.25, yend = -(1:7) * 4.1 + 1.25, linewidth = 0.3, colour = "grey88") +
  geom_tile(aes(x, y, fill = role), width = 0.86, height = 0.86) +
  geom_text(aes(x, y, label = sprintf("%02d", year %% 100)), size = 2.6, colour = "white", fontface = "bold") +
  geom_text(data = sums4, aes(-1.6, -r * 4.1 - 0.9, label = role), hjust = 1, size = 4, fontface = "bold", colour = "grey15") +
  geom_text(data = sums4, aes(42.6, -r * 4.1 - 0.9, label = n), hjust = 0, size = 4.4, fontface = "bold", colour = "grey15") +
  geom_text(data = heads, aes(decade * 4.2 + 1, -1.3, label = lab), size = 3.3, colour = "grey35", lineheight = 0.95) +
  scale_fill_manual(values = tones, guide = "none") +
  coord_equal(xlim = c(-15.5, 44.5), ylim = c(-27.6, 0.4), clip = "off", expand = FALSE) +
  labs(
    title    = "Foreign leaders faded from the cover as ordinary people moved in",
    subtitle = paste0("Each tile is one entry, marked with its year. Leaders of other countries had ", share$old, " in the first thirty years and ", share$new,
                      " in the last thirty.\nOrdinary people, from the American soldier to the Ebola fighters, went from ", share$pold, " to ", share$pnew, "."),
    x = NULL, y = NULL, caption = paste0(src, ". Roles assigned by hand from the reason given for each cover.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())
ggsave("plot4.png", p4, width = 12.5, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 5: always on the list ---------------------------------------------
listed <- poty |> filter(!str_detect(runners_up, "did not release")) |> distinct(year, runners_up)
faces <- c("Donald Trump" = "Donald Trump", "John Paul II" = "John Paul II", "Margaret Thatcher" = "Margaret Thatcher", "Ronald Reagan" = "Ronald Reagan", "Nelson Mandela" = "Mandela",
           "Mikhail Gorbachev" = "Mikhail Gorbachev", "Boris Yeltsin" = "Boris Yeltsin", "Xi Jinping" = "Xi Jinping", "Vladimir Putin" = "Vladimir Putin", "Elon Musk" = "Elon Musk",
           "Robert Mueller" = "Robert Mueller", "Hillary Clinton" = "Hillary (Rodham )?Clinton", "Jerome Powell" = "Jerome Powell", "Nancy Pelosi" = "Nancy Pelosi", "J.K. Rowling" = "J\\. ?K\\. Rowling",
           "The Terrorist" = "The Terrorist", "Henry Kissinger" = "Henry Kissinger", "Gerald Ford" = "Gerald Ford", "Paul Volcker" = "Paul Volcker", "Oliver North" = "Oliver North",
           "Alan Greenspan" = "Alan Greenspan", "Hu Jintao" = "Hu Jintao", "Diana" = "Diana, Princess", "Catherine" = "Catherine, (Duchess|Princess)")
near <- imap(faces, \(pattern, who) tibble(who, year = listed$year[str_detect(listed$runners_up, pattern)])) |> list_rbind() |> mutate(result = "Shortlisted")
wins <- poty |> filter(name %in% names(faces)) |> transmute(who = name, year, result = "Named")
runs <- bind_rows(near, wins) |>
  mutate(misses = sum(result == "Shortlisted"), won = any(result == "Named"), first = min(year), .by = who) |>
  filter(misses >= 2)
rank5 <- runs |> distinct(who, misses, won, first) |> arrange(won, desc(misses), first) |> mutate(y = -row_number() - if_else(won, 1.6, 0))
runs  <- left_join(runs, select(rank5, who, y), by = "who")
never <- rank5 |> filter(!won) |> filter(misses == max(misses))

p5 <- ggplot(runs, aes(year, y)) +
  geom_vline(data = listed, aes(xintercept = year), colour = "grey94", linewidth = 2.2) +
  geom_line(aes(group = who), colour = "grey70", linewidth = 0.7) +
  geom_point(aes(fill = result), shape = 22, size = 4.4, colour = red, stroke = 1.1) +
  geom_text(data = rank5, aes(1970.6, y, label = who), hjust = 1, size = 3.9, colour = "grey15") +
  annotate("text", x = 1960.3, y = c(0, min(filter(rank5, !won)$y) - 1.4), label = c("Never named", "Named in another year"), hjust = 0, size = 4.1, fontface = "bold", colour = "grey15") +
  scale_fill_manual(values = c("Shortlisted" = "white", "Named" = red), breaks = c("Shortlisted", "Named")) +
  scale_x_continuous(breaks = seq(1975, 2025, 10), limits = c(1960, last_year + 1), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(add = c(0.7, 0.6))) +
  labs(
    title    = paste0(str_flatten(str_extract(never$who, "Thatcher|Xi|Mandela|\\S+$"), ", ", " and "), " were shortlisted three times in vain"),
    subtitle = paste0("Everyone shortlisted at least twice. Time released a shortlist in ", nrow(listed), " of the ", n_distinct(poty$year), " years, shown as grey bands."),
    x = NULL, y = NULL, fill = NULL, caption = paste0(src, ". Mandela was one of the four Peacemakers honoured as a group in 1993.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_blank())
ggsave("plot5.png", p5, width = 11, height = 9, dpi = 300, bg = "white")
