# ============================================================
# PREMIUM EDITORIAL POSTER
# "A divided workforce"
# Revised + debugged version
# ============================================================

# -------------------------
# 0. Packages
# -------------------------
library(tidyverse)
library(scales)
library(forcats)
library(ggrepel)
library(patchwork)
library(grid)
library(cowplot)

# -------------------------
# 1. Load data
# -------------------------
load("04_bls.RData")   # expects object: bls

earn <- bls$earn
employed <- bls$employed

# -------------------------
# 2. Colors + theme
# -------------------------
bg        <- "#FAF7F0"
red       <- "#D7191C"
dark      <- "#171717"
mid       <- "#5F5F5F"
light     <- "#D9D2C6"
grid_col  <- "#EAE4D9"
blue      <- "#4C78A8"
green     <- "#59A14F"
orange    <- "#F28E2B"
faint     <- "#EEE7DB"
quote_bg  <- "#F2EBDF"

theme_poster <- function() {
  theme_minimal(base_family = "sans", base_size = 11) +
    theme(
      plot.background = element_rect(fill = bg, color = NA),
      panel.background = element_rect(fill = bg, color = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = grid_col, linewidth = 0.45),
      axis.title = element_text(face = "bold", color = dark, size = 10.5),
      axis.title.y = element_text(margin = margin(r = 4)),
      axis.text = element_text(color = mid, size = 9.2),
      plot.title = element_text(face = "bold", color = dark, size = 18, margin = margin(b = 8)),
      plot.subtitle = element_text(color = mid, size = 14, margin = margin(b = 22)),
      plot.caption = element_text(color = mid, size = 14, hjust = 0, margin = margin(t = 12)),
      plot.title.position = "panel",
      plot.caption.position = "plot",
      plot.margin = margin(34, 14, 12, 14),
      legend.position = "none"
    )
}

econ_bar <- function(x_offset = 0) {
  annotation_custom(
    grob = rectGrob(
      x = unit(x_offset, "npc"),
      y = unit(1.015, "npc"),
      width = unit(0.12, "npc"),
      height = unit(0.014, "npc"),
      just = c("left", "top"),
      gp = gpar(fill = red, col = NA)
    ),
    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
  )
}

safe_wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  weighted.mean(x[ok], w[ok])
}

# -------------------------
# 3. Clean data
# -------------------------
# Remove excess whitespace and newlines from text fields
employed_clean <- employed %>%
  mutate(
    industry = str_replace_all(industry, "[\r\n]+", " "),
    industry = str_squish(industry),
    major_occupation = str_replace_all(major_occupation, "[\r\n]+", " "),
    major_occupation = str_squish(major_occupation),
    minor_occupation = str_replace_all(minor_occupation, "[\r\n]+", " "),
    minor_occupation = str_squish(minor_occupation)
  ) %>%
  filter(!is.na(industry), industry != "")

# -------------------------
# 4. Earnings data
# -------------------------
# Filter to key demographics (adults 16+) and calculate weighted median earnings by year/sex/race
# Using weighted mean to account for sample sizes across groups
earn_annual <- earn %>%
  filter(
    age == "16 years and over",
    ethnic_origin == "All Origins",
    sex %in% c("Men", "Women"),
    race %in% c("All Races", "White", "Black or African American", "Asian")
  ) %>%
  group_by(year, sex, race) %>%
  summarise(
    median_weekly_earn = safe_wmean(median_weekly_earn, n_persons),
    n_persons = sum(n_persons, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(!is.na(median_weekly_earn))

# Extract year range and define comparison periods
year_min <- min(earn_annual$year, na.rm = TRUE)
year_max <- max(earn_annual$year, na.rm = TRUE)
comparison_year <- max(year_max - 5, year_min)  # Look back 5 years for industry changes

x_breaks <- pretty(c(year_min, year_max), n = 6)
x_breaks <- x_breaks[x_breaks >= year_min & x_breaks <= year_max]

# Calculate gender parity ratio (Women's earnings / Men's earnings) for all races
parity_all <- earn_annual %>%
  filter(race == "All Races") %>%
  select(year, sex, median_weekly_earn) %>%
  pivot_wider(names_from = sex, values_from = median_weekly_earn) %>%
  filter(!is.na(Women), !is.na(Men), Men > 0) %>%
  mutate(parity = Women / Men)

# Calculate gender parity ratio for each racial group separately
parity_race <- earn_annual %>%
  filter(race != "All Races") %>%
  select(year, race, sex, median_weekly_earn) %>%
  pivot_wider(names_from = sex, values_from = median_weekly_earn) %>%
  filter(!is.na(Women), !is.na(Men), Men > 0) %>%
  mutate(parity = Women / Men)

# -------------------------
# 5. Industry female share
# -------------------------
# Aggregate employment by industry and gender
industry_gender <- employed_clean %>%
  filter(race_gender %in% c("Men", "Women"), !is.na(industry_total)) %>%
  group_by(year, industry, race_gender) %>%
  summarise(employed_n = max(industry_total, na.rm = TRUE), .groups = "drop")

# Calculate female share of employment for each industry-year combination
industry_share <- industry_gender %>%
  pivot_wider(names_from = race_gender, values_from = employed_n) %>%
  filter(!is.na(Men), !is.na(Women)) %>%
  mutate(
    total = Men + Women,
    female_share = if_else(total > 0, Women / total, NA_real_)
  ) %>%
  filter(!is.na(female_share))

# Define comparison periods for trend analysis
latest_industry_year <- max(industry_share$year, na.rm = TRUE)
comparison_industry_year <- max(latest_industry_year - 5, min(industry_share$year, na.rm = TRUE))

# Rank industries by female share in latest year
industry_latest <- industry_share %>%
  filter(year == latest_industry_year) %>%
  arrange(desc(female_share))

# Prepare data for change analysis between comparison and latest year
industry_change <- industry_share %>%
  filter(year %in% c(comparison_industry_year, latest_industry_year)) %>%
  select(year, industry, female_share) %>%
  pivot_wider(
    names_from = year,
    values_from = female_share,
    names_prefix = "y"
  )

y_old <- paste0("y", comparison_industry_year)
y_new <- paste0("y", latest_industry_year)

# Calculate change in female share over the period
industry_change <- industry_change %>%
  filter(!is.na(.data[[y_old]]), !is.na(.data[[y_new]])) %>%
  mutate(change = .data[[y_new]] - .data[[y_old]])

# Extract top 4 industries for highlighted display
top4 <- industry_latest %>%
  slice_head(n = 4) %>%
  mutate(rank = row_number())

# Extract top 10 industries for detailed chart
top10_2020 <- industry_latest %>%
  slice_head(n = 10) %>%
  mutate(industry = fct_reorder(industry, female_share))

# Calculate change for top 10 industries only, identify direction (increase/decrease)
top10_change <- industry_change %>%
  semi_join(top10_2020 %>% mutate(industry = as.character(industry)), by = "industry") %>%
  mutate(
    industry = fct_reorder(industry, .data[[y_new]]),
    direction = if_else(change >= 0, "Increase", "Decrease")
  )

# Calculate average change across top 10 industries
avg_change <- mean(top10_change$change, na.rm = TRUE)

# -------------------------
# 6. Chart 1 - hero earnings line
# -------------------------
# Extract final year earnings values for labeling
last_pts <- earn_annual %>%
  filter(race == "All Races", year == year_max) %>%
  select(year, sex, median_weekly_earn) %>%
  mutate(
    label_nudge_y = case_when(
      sex == "Men" ~ -54,
      sex == "Women" ~ -46,
      TRUE ~ 0
    ),
    label_x = year + 0.55,
    label_y = median_weekly_earn + label_nudge_y
  )

# Extract final year values for Men and Women
women_last <- last_pts %>%
  filter(sex == "Women") %>%
  pull(median_weekly_earn)

men_last <- last_pts %>%
  filter(sex == "Men") %>%
  pull(median_weekly_earn)

# Calculate average gender parity across time period
avg_parity <- mean(parity_all$parity, na.rm = TRUE)

# Calculate year-by-year dollar gap between Men and Women earnings
earn_gap <- earn_annual %>%
  filter(race == "All Races") %>%
  select(year, sex, median_weekly_earn) %>%
  pivot_wider(names_from = sex, values_from = median_weekly_earn) %>%
  filter(!is.na(Men), !is.na(Women)) %>%
  mutate(gap = Men - Women)

# Extract most recent gap value
gap_latest <- earn_gap %>%
  filter(year == year_max) %>%
  pull(gap)

g1 <- earn_annual %>%
  filter(race == "All Races") %>%
  ggplot(aes(x = year, y = median_weekly_earn, color = sex)) +
  geom_ribbon(
    data = earn_gap,
    aes(x = year, ymin = Women, ymax = Men),
    inherit.aes = FALSE,
    fill = "#F6CDC8",
    alpha = 0.55
  ) +
  geom_line(linewidth = 2.1) +
  geom_point(size = 2.5) +
  geom_segment(
    data = last_pts,
    aes(
      x = year,
      y = median_weekly_earn,
      xend = label_x - 0.04,
      yend = label_y
    ),
    inherit.aes = FALSE,
    color = light,
    linewidth = 0.45,
    lineend = "round"
  ) +
  geom_text(
    data = last_pts,
    aes(
      x = label_x,
      y = label_y,
      label = paste0(sex, "  ", dollar(median_weekly_earn))
    ),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3.8,
    fontface = "bold",
    show.legend = FALSE
  ) +
  scale_color_manual(values = c("Men" = "#1B3A6B", "Women" = red)) +
  scale_x_continuous(
    breaks = x_breaks,
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_continuous(
    labels = label_dollar(),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  labs(
    title = "Women still earn less than men",
    subtitle = "Median weekly pay rises for both groups, but the shaded area shows a persistent dollar gap.",
    x = NULL,
    y = "Earnings",
    caption = paste0(
      "Across the full period, women earned about ",
      round(avg_parity * 100),
      "% of men's earnings on average."
    )
  ) +

    annotate(
    "label",
    x = year_max - 2.0,
    y = women_last + 10,
    label = paste0("Gap in ", year_max, ": ", dollar(gap_latest), " per week"),
    fill = "#F8EEE8",
    color = dark,
    size = 3.0,
      linewidth = 0.25
  ) +
  
  coord_cartesian(clip = "off") +
  theme_poster() +
  theme(
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(0, 40, 0, 0),
    axis.title.y = element_text(margin = margin(r = 6), vjust = 0.5),
    axis.text.y = element_text(margin = margin(r = 15))
  ) +
  econ_bar(-0.11)

# Draw g1 slightly smaller inside its slot to match g2 visual size.
g1_compact <- ggdraw() +
  theme(
    plot.background = element_rect(fill = bg, color = NA),
    panel.background = element_rect(fill = bg, color = NA)
  ) +
  draw_plot(g1, x = 0, y = 0, width = 0.84, height = 1)

# -------------------------
# 7. Chart 2 - earnings gaps by gender and race
# -------------------------
# Calculate average earnings by race (both sexes combined) for each year
earn_race_both <- earn_annual %>%
  filter(race %in% c("White", "Black or African American", "Asian")) %>%
  group_by(year, race) %>%
  summarise(
    earn_both = safe_wmean(median_weekly_earn, n_persons),
    .groups = "drop"
  )

race_wide <- earn_race_both %>%
  pivot_wider(names_from = race, values_from = earn_both)

# Calculate three gap metrics:
# 1. Gender gap: Men vs Women (all races)
gap_gender <- earn_gap %>%
  transmute(year, gap, series = "Gender gap  (Men - Women, All Races)")

# 2. Race gap: White vs Black (both sexes averaged)
gap_white_black <- race_wide %>%
  filter(!is.na(White), !is.na(`Black or African American`)) %>%
  transmute(year, gap = White - `Black or African American`,
            series = "Race gap  (White - Black, Both Sexes)")

# 3. Race gap: Asian vs Black (both sexes averaged)
gap_asian_black <- race_wide %>%
  filter(!is.na(Asian), !is.na(`Black or African American`)) %>%
  transmute(year, gap = Asian - `Black or African American`,
            series = "Race gap  (Asian - Black, Both Sexes)")

purple_gap <- "#1B3A6B"

gap_series_levels <- c(
  "Gender gap  (Men - Women, All Races)",
  "Race gap  (White - Black, Both Sexes)",
  "Race gap  (Asian - Black, Both Sexes)"
)

gap_colors <- c(
  "Gender gap  (Men - Women, All Races)"   = purple_gap,
  "Race gap  (White - Black, Both Sexes)"  = "#6BAED6",
  "Race gap  (Asian - Black, Both Sexes)"  = red
)

# Combine all three gap series into a single dataframe for plotting
earn_gaps <- bind_rows(gap_gender, gap_white_black, gap_asian_black) %>%
  mutate(series = factor(series, levels = gap_series_levels))

gap_first <- earn_gaps %>% filter(year == year_min)
gap_last  <- earn_gaps %>% filter(year == year_max)

# nudges to separate overlapping end labels
end_nudge <- c(
  "Gender gap  (Men - Women, All Races)"   =  -10,
  "Race gap  (White - Black, Both Sexes)"  = 0,
  "Race gap  (Asian - Black, Both Sexes)"  =  10
)
start_nudge <- c(
  "Gender gap  (Men - Women, All Races)"   =  -20,
  "Race gap  (White - Black, Both Sexes)"  = 15,
  "Race gap  (Asian - Black, Both Sexes)"  =  10
)

gap_last  <- gap_last  %>% mutate(nudge_y = end_nudge[as.character(series)])
gap_first <- gap_first %>% mutate(nudge_y = start_nudge[as.character(series)])

g2 <- earn_gaps %>%
  ggplot(aes(x = year, y = gap, color = series, fill = series)) +
  geom_ribbon(aes(ymin = 0, ymax = gap), alpha = 0.12, color = NA) +
  geom_line(linewidth = 1.8) +
  geom_point(size = 2.2) +
  geom_segment(
    data = gap_first,
    aes(x = year, y = gap, xend = year - 0.1, yend = gap + nudge_y),
    inherit.aes = FALSE,
    color = light, linewidth = 0.4, lineend = "round"
  ) +
  geom_text(
    data = gap_first,
    aes(x = year - 0.15, y = gap + nudge_y,
        label = paste0(dollar(round(gap)), "/wk"),
        color = series),
    hjust = 1.0, size = 3.4, fontface = "bold", show.legend = FALSE
  ) +
  geom_segment(
    data = gap_last,
    aes(x = year, y = gap, xend = year + 0.05, yend = gap + nudge_y),
    inherit.aes = FALSE,
    color = light, linewidth = 0.4, lineend = "round"
  ) +
  geom_text(
    data = gap_last,
    aes(x = year + 0.1, y = gap + nudge_y,
        label = paste0(dollar(round(gap)), "/wk"),
        color = series),
    hjust = 0.0, size = 3.4, fontface = "bold", show.legend = FALSE
  ) +
  scale_color_manual(
    values = gap_colors,
    labels = c(
      "Gender gap  (Men - Women, All Races)",
      "Race gap  (White - Black, Both Sexes)",
      "Race gap  (Asian - Black, Both Sexes)"
    )
  ) +
  scale_fill_manual(values = gap_colors) +
  scale_x_continuous(
    breaks = x_breaks,
    expand = expansion(mult = c(0.09, 0.09))
  ) +
  scale_y_continuous(
    labels = label_dollar(),
    expand = expansion(mult = c(0.02, 0.08))
  ) +
  labs(
    title = "Earnings gaps by gender and race",
    subtitle = "How much more do Men earn? How much more does White earn than Black?",
    x = NULL,
    y = "Weekly earnings gap (USD)",
    caption = "Gender gap: Men vs Women. Race gaps: both sexes averaged within each group."
  ) +
  coord_cartesian(clip = "off") +
  theme_poster() +
  theme(
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(0, 40, 0, 0),
    legend.position = c(0.02, 0.97),
    legend.justification = c(0, 1),
    legend.title = element_blank(),
    legend.text = element_text(size = 8.5, color = mid),
    legend.key.width = unit(1.2, "cm"),
    legend.key.height = unit(0.5, "cm"),
    legend.background = element_rect(fill = quote_bg, color = NA)
  ) +
  econ_bar(-0.085)

# Calculate economy-wide female employment share across all industries
overall_share_latest <- industry_share %>%
  filter(year == latest_industry_year) %>%
  summarise(female_share_total = sum(Women, na.rm = TRUE) / sum(total, na.rm = TRUE)) %>%
  pull(female_share_total)

# -------------------------
# 8. Chart 3 - ranked female share
# -------------------------
g3 <- ggplot(top10_2020, aes(x = female_share, y = fct_rev(industry))) +
  geom_col(fill = red, width = 0.72) +
  geom_vline(xintercept = 0.5, linetype = "dashed", color = light, linewidth = 0.7) +
  geom_vline(xintercept = overall_share_latest, linetype = "solid", color = dark, linewidth = 0.7) +
  geom_text(
    aes(label = percent(female_share, accuracy = 1)),
    hjust = 1.08,
    size = 3.25,
    fontface = "bold",
    color = "white"
  ) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1.02),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.6))) +
  labs(
    title = "Women cluster in a narrow set of industries",
    subtitle = paste0("Top 10 industries by female share in ", latest_industry_year, "."),
    x = "Female share of workforce",
    y = NULL,
    caption = "Dashed line shows 50% parity; solid line shows the economy-wide female share."
  ) +
  annotate(
    "text",
    x = 0.5,
    y = 0.35,
    label = "Parity",
    color = mid,
    size = 3.3
  ) +
  annotate(
    "text",
    x = overall_share_latest + 0.008,
    y = 9.6,
    label = paste0("Economy-wide\nfemale share (", latest_industry_year, ")"),
    color = dark,
    hjust = 0,
    size = 3.5
  ) +
  coord_cartesian(clip = "off") +
  theme_poster() +
  theme(
    plot.title.position = "plot",
    plot.caption.position = "plot"
  ) +
  econ_bar(-0.44)

# -------------------------
# 9. Chart 4 - slope chart
# -------------------------
g4 <- ggplot(top10_change) +
  geom_segment(
    aes(
      x = .data[[y_old]],
      xend = .data[[y_new]],
      y = fct_rev(industry),
      yend = fct_rev(industry),
      color = direction
    ),
    linewidth = 1.5
  ) +
  geom_point(aes(x = .data[[y_old]], y = fct_rev(industry)), color = "#A8A29A", size = 3.2) +
  geom_point(aes(x = .data[[y_new]], y = fct_rev(industry)), color = red, size = 3.9) +
  geom_text(
    data = top10_change %>% filter(industry != "Private households"),
    aes(
      x = .data[[y_old]],
      y = fct_rev(industry),
      label = percent(.data[[y_old]], accuracy = 1)
    ),
    nudge_x = -0.02,
    hjust = 1.25,
    color = mid,
    size = 2.85
  ) +
  geom_text(
    data = top10_change %>% filter(industry != "Private households"),
    aes(
      x = .data[[y_new]],
      y = fct_rev(industry),
      label = percent(.data[[y_new]], accuracy = 1)
    ),
    nudge_x = 0.02,
    hjust = -0.25,
    color = red,
    size = 2.9,
    fontface = "bold"
  ) +
  geom_text(
    data = top10_change %>% filter(industry == "Private households"),
    aes(
      x = .data[[y_old]],
      y = fct_rev(industry),
      label = percent(.data[[y_old]], accuracy = 1)
    ),
    nudge_x = -0.045,
    nudge_y = -0.16,
    hjust = 1.35,
    color = mid,
    size = 2.85
  ) +
  geom_text(
    data = top10_change %>% filter(industry == "Private households"),
    aes(
      x = .data[[y_new]],
      y = fct_rev(industry),
      label = percent(.data[[y_new]], accuracy = 1)
    ),
    nudge_x = 0.045,
    nudge_y = 0.16,
    hjust = -0.35,
    color = red,
    size = 2.9,
    fontface = "bold"
  ) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1.02)
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.6))) +
  scale_color_manual(values = c("Increase" = red, "Decrease" = "#B7B0A4")) +
  labs(
    title = paste0(
      "The hierarchy barely changed between ",
      comparison_industry_year, " and ", latest_industry_year
    ),
    subtitle = "Female-dominated industries remained female-dominated.",
    x = "Female share",
    y = NULL,
    caption = paste0("Grey points show ", comparison_industry_year, "; red points show ", latest_industry_year, ".")
  ) +
  annotate(
    "text",
    x = Inf,
    y = Inf,
    label = "Change is modest, not transformative",
    color = mid,
    hjust = 1.12,
    vjust = 2.1,
    size = 4.3
  ) +
  annotate(
    "label",
    x = Inf,
    y = Inf,
    label = paste0("Average shift: ", percent(avg_change, accuracy = 0.1)),
    fill = "#F8EEE8",
    color = dark,
    size = 3.3,
    hjust = 1.25,
    vjust = 3.3,
    linewidth = 0.2
  ) +
  coord_cartesian(clip = "off") +
  theme_poster() +
  theme(
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(34, 14, 12, -8)
  ) +
  econ_bar(-0.44)

# ============================================================
# 10. Top ranking strip — compressed
# ============================================================
rank_df <- top4 %>%
  mutate(
    short_label = paste0(rank, ". ", industry, "\n", percent(female_share, accuracy = 1))
  )

g_top <- ggplot(rank_df, aes(x = rank - 0.3, y = 1)) +
  geom_tile(aes(fill = female_share), width = 1.0, height = 0.42, color = bg, linewidth = 2) +
  geom_text(
    aes(label = short_label),
    color = "white",
    fontface = "bold",
    size = 4.5,
    lineheight = 0.95
  ) +
  scale_x_continuous(
    limits = c(0.15, 4.5),
    expand = expansion(mult = c(0.0, 0.0))
  ) +
  scale_fill_gradient(low = "#F26A61", high = red) +
  coord_cartesian(clip = "off") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg, color = NA),
    legend.position = "none",
    plot.margin = margin(0, 18, 26, 0)
  )

# ============================================================
# 11. Title block — tighter, more editorial
# ============================================================
title_plot <- ggplot() +
  annotate("rect", xmin = -0.18, xmax = 1, ymin = 0.88, ymax = 1, fill = "#1B3A6B", color = NA) +
  annotate(
    "text",
    x = 0, y = 0.94,
    hjust = 0.5,
    label = "DATA ANALYTICS WITH R  |  LABOUR BRIEFING",
    size = 4.5,
    fontface = "bold",
    color = "white"
  ) +
  annotate(
    "text",
    x = -0.18, y = 0.66,
    hjust = 0,
    label = "A divided workforce",
    size = 15,
    fontface = "bold",
    color = dark
  ) +
  annotate(
    "text",
    x = -0.18, y = 0.42,
    hjust = 0,
    label = "Women still earn less than men, and remain concentrated in a narrow set of industries.",
    size = 10,
    color = dark
  ) +
  annotate(
    "text",
    x = -0.18, y = 0.20,
    hjust = 0,
    label = paste0(
      "Despite rising earnings over time, women still earn less than men and remain concentrated in a small number of industries. These patterns appear \nconsistently across racial groups and have changed little over the past decade, highlighting the persistent structural divide in the workforce."
    ),
    size = 6.5,
    color = mid
  ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE, clip = "off") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg, color = NA),
    plot.margin = margin(8, 18, 6, 8)
  )

# ============================================================
# 12. Side note block — not a central panel
# ============================================================
quote_plot <- ggplot() +
  annotate(
    "rect",
    xmin = -0.18, xmax = 1,
    ymin = 0, ymax = 1,
    fill = quote_bg, color = NA
  ) +
  annotate(
    "text",
    x = 0.41, y = 0.5,
    hjust = 0.5,
    label = "\"Occupational concentration is not a side story. It is a central labour-market fact.\"",
    size = 7.5,
    color = dark,
    fontface = "bold"
  ) +
  coord_cartesian(
    xlim = c(0, 1),
    ylim = c(0, 1),
    expand = FALSE,
    clip = "off"
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg, color = NA),
    plot.margin = margin(28, 18, 20, 8)
  )

# -------------------------
# 13. Footer block
# -------------------------
footer_plot <- ggplot() +
  annotate("segment", x = -0.18, xend = 1, y = 0.88, yend = 0.88, color = light, linewidth = 0.7) +
  annotate(
    "text",
    x = -0.18, y = 0.58,
    hjust = 0,
    label = paste0(
      "Source: U.S. Bureau of Labor Statistics dataset provided for class project.\n"
    ),
    size = 3.55,
    color = mid
  ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE, clip = "off") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg, color = NA),
    plot.margin = margin(8, 26, 14, 26)
  )

footer_with_logo <- ggdraw() +
  theme(
    plot.background = element_rect(fill = bg, color = NA),
    panel.background = element_rect(fill = bg, color = NA)
  ) +
  draw_plot(footer_plot, x = 0, y = 0, width = 1, height = 1) +
  draw_image("logo.jpg", x = 0.88, y = 0.08, width = 0.1, height = 0.72, hjust = 0, vjust = 0)

# -------------------------
# 14. Background buzzwords
# -------------------------
bg_word_plot <- ggplot() +
  annotate(
    "text",
    x = 0.06, y = 0.74,
    label = "WORK",
    family = "serif",
    fontface = "bold",
    size = 62,
    color = faint,
    hjust = 0
  ) +
  annotate(
    "text",
    x = 0.06, y = 0.24,
    label = "SEGREGATION",
    family = "serif",
    fontface = "bold",
    size = 34,
    color = faint,
    hjust = 0
  ) +
  xlim(0, 1) + ylim(0, 1) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg, color = NA),
    plot.margin = margin(0, 0, 0, 0)
  )

# -------------------------
# 15. Main grid
# -------------------------
charts_block <- (free(g1_compact) | g2) / quote_plot / (g3 | g4) +
  plot_layout(widths = c(1, 1), heights = c(1, 0.30, 1)) +
  plot_annotation(theme = theme(plot.margin = margin(6, 18, 6, 18)))

main_panel <- title_plot /
  g_top /
  charts_block /
  footer_with_logo +
  plot_layout(heights = c(0.95, 0.55, 4.9, 0.6))

# -------------------------
# 16. Final poster with true background overlay
# -------------------------
poster <- ggdraw() +
  draw_plot(bg_word_plot, x = 0, y = 0, width = 1, height = 1) +
  draw_plot(main_panel, x = 0.03, y = 0.03, width = 0.94, height = 0.94)

# -------------------------
# 17. Save
# -------------------------
ggsave("poster_story_supercool.png", poster, width = 18, height = 24, dpi = 320, bg = bg)
ggsave("poster_story_supercool.pdf", poster, width = 18, height = 24, bg = bg)

# Optional individual exports
ggsave("poster_chart_1_earnings_gap.png", g1, width = 10, height = 6, dpi = 320, bg = bg)
ggsave("poster_chart_2_parity_by_race.png", g2, width = 10, height = 6, dpi = 320, bg = bg)
ggsave("poster_chart_3_female_share_latest.png", g3, width = 10, height = 7, dpi = 320, bg = bg)
ggsave("poster_chart_4_slope_change.png", g4, width = 10, height = 7, dpi = 320, bg = bg)

# Preview
poster