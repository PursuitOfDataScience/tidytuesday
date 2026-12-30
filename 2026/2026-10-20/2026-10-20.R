# TidyTuesday 2026-10-20: College Majors, Salaries and AI Exposure
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-10-20
# Pay and exposure to AI for 285 bachelor's degree majors and the occupations they lead to.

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

src  <- "Source: TidyTuesday 2026-10-20, College Scorecard and the AI Occupational Exposure index"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-10-20/"

nick <- c(
  "5138" = "Nursing", "5202" = "Business administration", "4201" = "Psychology", "5201" = "Business, general",
  "4301" = "Criminal justice", "2601" = "Biology", "0901" = "Communication", "5203" = "Accounting", "1312" = "Teaching, by level",
  "1101" = "Computing, general", "5214" = "Marketing", "5208" = "Finance", "1419" = "Mechanical engineering", "3105" = "Kinesiology",
  "4510" = "Political science", "1104" = "Information science", "5107" = "Health administration", "1107" = "Computer science",
  "2301" = "English", "4506" = "Economics", "4511" = "Sociology", "5007" = "Fine arts", "5004" = "Design", "1313" = "Teaching, by subject",
  "0909" = "Advertising and PR", "4407" = "Social work", "5401" = "History", "1410" = "Electrical engineering",
  "1907" = "Family studies", "1408" = "Civil engineering", "5009" = "Music", "5005" = "Drama", "5003" = "Dance", "3801" = "Philosophy",
  "0402" = "Architecture", "1301" = "Education, general", "4001" = "Physical sciences", "2701" = "Mathematics", "1310" = "Special education",
  "5139" = "Practical nursing", "1424" = "Naval architecture", "4604" = "Building inspection", "5210" = "Human resources", "5209" = "Hospitality"
)
majors <- read_csv(paste0(base, "ai_salary_majors.csv"), show_col_types = FALSE) |>
  mutate(short = coalesce(nick[cip4], field_of_study))
jobs   <- read_csv(paste0(base, "major_occupations.csv"), show_col_types = FALSE)

# ---- Plot 1: the graduate skyline -------------------------------------------------------
night  <- "#14161C"
blocks <- majors |>
  arrange(ai_exposure, cip4) |>
  mutate(xmax = cumsum(n_graduates), xmin = xmax - n_graduates, mid = (xmin + xmax) / 2)
set.seed(20)
lights <- blocks |>
  mutate(k = floor((n_graduates - 4000) / 15000)) |>
  filter(k >= 1) |>
  reframe(wx = mid + (seq_len(k) - (k + 1) / 2) * 15000, .by = c(cip4, median_starting_salary)) |>
  reframe(wy = seq(3500, median_starting_salary - 3500, by = 4600), .by = c(cip4, wx, median_starting_salary)) |>
  mutate(lit = runif(n()) < 0.62)
street <- tibble(e = c(0, 0.5, 1, 1.2, 1.35)) |> mutate(x = map_dbl(e, \(v) max(blocks$xmax[blocks$ai_exposure <= v])))
wide   <- slice_max(blocks, n_graduates, n = 20)

p1 <- ggplot(blocks) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = median_starting_salary), fill = "#3B4670", colour = night, linewidth = 0.25) +
  geom_tile(data = lights, aes(wx, wy, fill = lit), width = 8600, height = 2400) +
  geom_text_repel(data = wide, aes(mid, median_starting_salary, label = short), colour = "grey92", size = 3.1, direction = "both",
                  bg.color = night, bg.r = 0.18, nudge_y = 9000, segment.colour = "grey65", segment.size = 0.25, min.segment.length = 0,
                  box.padding = 0.28, ylim = c(NA, 104000), seed = 12, max.overlaps = Inf, max.iter = 40000) +
  scale_fill_manual(values = c(`TRUE` = "#F2C66A", `FALSE` = "#2A3252"), guide = "none") +
  scale_x_continuous(breaks = street$x, labels = number(street$e, 0.01), expand = c(0.005, 0)) +
  scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale()), limits = c(0, 107000), breaks = seq(0, 1e5, 25000), expand = c(0, 0)) +
  labs(
    title    = "The graduate skyline",
    subtitle = paste0("Every building is a major: as wide as its graduates, as tall as their pay a year after leaving.\n",
                      "They stand in order of exposure to AI, least exposed on the left. ", number(sum(majors$n_graduates) / 1e6, 0.1), " million graduates in all."),
    x = "AI exposure score reached at this point in the line", y = "Median starting salary", caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot1.png", p1, width = 10.4, height = 6.8, dpi = 300, bg = night)

# ---- Plot 2: exposure and pay have nothing to say to each other ------------------------------
grp <- c("Health", "Engineering, computing and maths", "Arts and humanities")
map_grp <- majors |>
  mutate(group = case_when(
    broad_field_short == "Health Professions" ~ grp[1],
    broad_field_short %in% c("Engineering", "Engineering Tech", "Computer Science", "Mathematics & Statistics") ~ grp[2],
    broad_field_short %in% c("Visual & Performing Arts", "English", "History", "Philosophy & Religion", "Foreign Languages",
                             "Theology & Religion", "Area & Ethnic Studies") ~ grp[3], TRUE ~ "Everything else"))
r2   <- cor(majors$ai_exposure, majors$median_starting_salary)
call <- map_grp |>
  filter(short %in% c("Nursing", "Business administration", "Psychology", "Criminal justice", "Biology", "Accounting", "Computer science",
                      "Mechanical engineering", "Kinesiology", "Dance", "Drama", "English", "Economics", "Building inspection",
                      "Naval architecture", "Philosophy", "Practical nursing", "Fine arts", "Electrical engineering", "Social work"))

p2 <- ggplot(map_grp, aes(ai_exposure, median_starting_salary)) +
  geom_hline(yintercept = median(majors$median_starting_salary), colour = "grey55", linewidth = 0.4, linetype = "42") +
  geom_point(data = filter(map_grp, group == "Everything else"), aes(size = n_graduates), colour = "grey72", alpha = 0.6) +
  geom_point(data = filter(map_grp, group != "Everything else"), aes(size = n_graduates, colour = group), alpha = 0.75) +
  geom_text_repel(data = call, aes(label = short), size = 3.2, colour = "grey15", bg.color = "white", bg.r = 0.15, box.padding = 0.45,
                  min.segment.length = 0, segment.size = 0.25, segment.colour = "grey50", max.overlaps = Inf, seed = 6) +
  annotate("text", x = -1.25, y = median(majors$median_starting_salary) + 1500, label = "median major", hjust = 0, vjust = 0, size = 3.1, colour = "grey40") +
  scale_colour_manual(values = setNames(c("#D9762B", "#2468B4", "#1F8F6B"), grp), breaks = grp, name = NULL) +
  scale_size_area(max_size = 15, guide = "none") +
  scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale())) +
  guides(colour = guide_legend(override.aes = list(size = 4))) +
  labs(
    title    = "How exposed a major is says nothing about what it pays",
    subtitle = paste0("285 majors, sized by graduates. The correlation is ", number(r2, 0.001), "."),
    x = "Exposure to AI of the jobs it leads to", y = "Median starting salary", caption = src
  )

ggsave("plot2.png", p2, width = 9.8, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 3: words or pictures? --------------------------------------------------------------------
fields <- majors |>
  summarise(words = weighted.mean(ai_exposure_language, n_graduates), pics = weighted.mean(ai_exposure_image, n_graduates),
            n = sum(n_graduates), .by = broad_field_short) |>
  filter(n > 1000) |>
  mutate(side = if_else(words > pics, "Language models reach further", "Image generation reaches further"),
         lab = str_replace_all(broad_field_short, c("Public Administration" = "Public admin", "Family & Consumer Sci" = "Family sciences",
                                                    "Culinary & Personal Svc" = "Culinary", "Engineering Tech" = "Engineering tech",
                                                    "Communications Tech" = "Communications tech", " & " = " and ")))

p3 <- ggplot(fields, aes(words, pics)) +
  geom_abline(colour = "grey55", linewidth = 0.4) +
  geom_point(aes(size = n, colour = side), alpha = 0.8) +
  geom_text_repel(aes(label = lab), size = 3.1, colour = "grey15", bg.color = "white", bg.r = 0.15, box.padding = 0.35,
                  min.segment.length = 0, segment.size = 0.25, segment.colour = "grey55", max.overlaps = Inf, seed = 13, max.iter = 30000) +
  annotate("text", x = -0.55, y = -0.42, label = "equal reach", angle = 36, size = 3.1, colour = "grey40") +
  scale_colour_manual(values = c("Language models reach further" = "#2468B4", "Image generation reaches further" = "#D9762B"), name = NULL) +
  scale_size_area(max_size = 14, guide = "none") +
  guides(colour = guide_legend(override.aes = list(size = 4))) +
  labs(
    title    = "Words for teachers, pictures for architects",
    subtitle = "Average exposure to language models and to image generation, by field of study, sized by graduates",
    x = "Exposure to language models", y = "Exposure to image generation", caption = src
  )

ggsave("plot3.png", p3, width = 9.6, height = 8, dpi = 300, bg = "white")

# ---- Plot 4: one year out, four years out ----------------------------------------------------------------
raise <- majors |>
  slice_max(n_graduates, n = 26) |>
  mutate(gain = median_salary_4yr / median_starting_salary - 1, short = fct_reorder(short, median_salary_4yr),
         pace = if_else(gain >= 0.6, "Up 60% or more", "Up less"))
who <- function(s) percent(raise$gain[raise$short == s], 1)

p4 <- ggplot(raise, aes(y = short)) +
  geom_segment(aes(x = median_starting_salary, xend = median_salary_4yr, yend = short, colour = pace), linewidth = 1.3,
               arrow = arrow(length = unit(6, "pt"), type = "closed")) +
  geom_point(aes(median_starting_salary, colour = pace), shape = 21, fill = "white", size = 2.4, stroke = 1) +
  geom_text(aes(median_salary_4yr, label = paste0("+", percent(gain, 1))), hjust = 0, nudge_x = 1500, size = 3.4, colour = "grey30") +
  scale_colour_manual(values = c("Up 60% or more" = "#D9762B", "Up less" = "#8397AD"), name = NULL) +
  scale_x_continuous(labels = label_dollar(scale_cut = cut_short_scale()), limits = c(20000, 107000)) +
  labs(
    title    = "Nurses start high and stay put, biologists take off",
    subtitle = paste0("Median pay one year and four years after graduating, 26 most popular majors.\nNursing rises ", who("Nursing"),
                      " and biology ", who("Biology"), "."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.2, height = 8.8, dpi = 300, bg = "white")

# ---- Plot 5: one degree, many jobs ---------------------------------------------------------------------------
brief <- c("Adult literacy" = "Adult education teachers", "Education administrators" = "University administrators",
           "Compensation" = "Pay and benefits analysts", "Bookkeeping" = "Bookkeeping clerks", "First-line" = "Production supervisors",
           "Fitness trainers" = "Fitness trainers", "Museum technicians" = "Museum technicians", "Managers" = "Other managers")
tidy_job <- function(x) {
  x <- x |> str_remove(", Except.*") |> str_replace(" Teachers, Postsecondary", " professors") |> str_to_sentence()
  hit <- map_int(x, \(s) { i <- which(str_starts(s, names(brief))); if (length(i)) i[1] else NA_integer_ })
  coalesce(unname(brief)[hit], x)
}
paths <- jobs |>
  inner_join(majors |> select(cip4, short, n_graduates, n_occupations), by = "cip4") |>
  filter(n_occupations >= 8, cip4 %in% names(nick)) |>
  filter(dense_rank(-n_graduates) <= 16) |>
  distinct(short, n_graduates, soc, occupation, ai_exposure) |>
  mutate(range = max(ai_exposure) - min(ai_exposure), .by = short) |>
  mutate(short = fct_reorder(short, range))
ends  <- paths |> summarise(lo = min(ai_exposure), hi = max(ai_exposure), low = tidy_job(occupation[which.min(ai_exposure)]),
                            high = tidy_job(occupation[which.max(ai_exposure)]), .by = short)

p5 <- ggplot(paths, aes(ai_exposure, short)) +
  geom_segment(data = ends, aes(x = lo, xend = hi, yend = short), colour = "grey82", linewidth = 3, lineend = "round") +
  geom_point(size = 2.3, colour = "#2468B4", alpha = 0.6) +
  geom_text(data = ends, aes(lo - 0.08, short, label = low), hjust = 1, size = 2.9, colour = "grey30") +
  geom_text(data = ends, aes(hi + 0.08, short, label = high), hjust = 0, size = 2.9, colour = "grey30") +
  scale_x_continuous(limits = c(-4, 3), breaks = -2:1) +
  labs(
    title    = "The same degree can lead to either end of the AI scale",
    subtitle = "Each dot is an occupation the major feeds into, with the least and most exposed ones named",
    x = "Occupation's exposure to AI", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 10.4, height = 6.8, dpi = 300, bg = "white")
