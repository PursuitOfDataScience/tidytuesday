# TidyTuesday 2023-11-14 -- Diwali Sales
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-11-14
# 11,251 retail transactions from an Indian Diwali sales campaign.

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

src <- "Source: TidyTuesday 2023-11-14 - Diwali Sales dataset (Kaggle, via Saloni Jhalani)"
inr <- label_number(scale_cut = cut_short_scale(), prefix = "₹")

diwali <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-11-14/diwali_sales_data.csv",
  show_col_types = FALSE
) |>
  rename(age_group = `Age Group`) |>
  filter(!is.na(Amount)) |>
  mutate(gender = if_else(Gender == "F", "Women", "Men"),
         age_group = fct_relevel(age_group, "0-17", "18-25", "26-35", "36-45",
                                 "46-50", "51-55", "55+"))

gpal <- c(Women = "#C1436A", Men = "#3E7CB1")

# ---- Plot 1: where the money goes --------------------------------------------
p1_dat <- diwali |>
  summarise(revenue = sum(Amount), orders = sum(Orders), .by = Product_Category) |>
  mutate(Product_Category = fct_reorder(Product_Category, revenue))

p1 <- ggplot(p1_dat, aes(revenue, Product_Category, fill = revenue)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#FBD786", "#F1793C", "#B02E0C"), guide = "none") +
  scale_x_continuous(labels = inr, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Clothing and food carry the Diwali basket",
    subtitle = "Total transaction value by product category",
    x = "Revenue", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 2: category mix by zone --------------------------------------------
p2_dat <- diwali |>
  summarise(revenue = sum(Amount), .by = c(Zone, Product_Category)) |>
  mutate(share = revenue / sum(revenue), .by = Zone) |>
  mutate(Product_Category = fct_reorder(Product_Category, revenue, sum),
         Zone = fct_reorder(Zone, revenue, sum, .desc = TRUE))

p2 <- ggplot(p2_dat, aes(Zone, Product_Category, fill = share)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "rocket", direction = -1, labels = label_percent(),
                       guide = cbar("Share of the zone's revenue")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Regional baskets are not the same basket",
    subtitle = "Each column sums to 100% of that zone's Diwali spend: footwear dominates the\nCentral and Southern mix, electronics the Northern one",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 8.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: an age-and-gender pyramid of spend ------------------------------
p3_dat <- diwali |>
  summarise(revenue = sum(Amount), .by = c(age_group, gender)) |>
  mutate(signed = if_else(gender == "Women", -revenue, revenue))

p3 <- ggplot(p3_dat, aes(signed, age_group, fill = gender)) +
  geom_col(width = 0.74) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  scale_x_continuous(labels = function(x) inr(abs(x)), breaks = pretty_breaks(7)) +
  scale_fill_manual(values = gpal, name = NULL) +
  labs(
    title    = "Women aged 26-35 are the centre of this campaign",
    subtitle = "Total spend by age band, women to the left and men to the right",
    x = "Revenue", y = "Age band", caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: average basket by occupation ------------------------------------
p4_dat <- diwali |>
  summarise(avg = mean(Amount), n = n(), .by = c(Occupation, gender)) |>
  mutate(spread = max(avg) - min(avg), .by = Occupation) |>
  mutate(Occupation = fct_reorder(Occupation, avg, mean))

p4_line <- p4_dat |>
  select(Occupation, gender, avg) |>
  pivot_wider(names_from = gender, values_from = avg)

p4 <- ggplot(p4_dat, aes(avg, Occupation)) +
  geom_segment(data = p4_line, aes(x = Women, xend = Men, y = Occupation, yend = Occupation),
               colour = "grey80", linewidth = 1.1, inherit.aes = FALSE) +
  geom_point(aes(colour = gender), size = 3.6) +
  scale_colour_manual(values = gpal, name = NULL) +
  scale_x_continuous(labels = inr) +
  labs(
    title    = "Average purchase size by occupation",
    subtitle = "Mean transaction value, women versus men",
    x = "Mean transaction value", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: age against basket size -----------------------------------------
p5 <- ggplot(diwali, aes(Age, Amount)) +
  geom_hex(bins = 34) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), colour = "#B02E0C",
              fill = "#FBD786", linewidth = 0.9) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "sqrt",
                       breaks = c(10, 50, 100), guide = cbar("Transactions per cell")) +
  scale_y_continuous(labels = inr) +
  labs(
    title    = "Spend barely moves with age",
    subtitle = "11,239 transactions binned into hexagons, with a smoothed mean",
    x = "Customer age (years)", y = "Transaction value", caption = src
  )

ggsave("plot5.png", p5, width = 9, height = 5.8, dpi = 300, bg = "white")
