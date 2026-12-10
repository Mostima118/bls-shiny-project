# ==============================================================================
# explore.R - Static drafts of the 6 charts
# Each chart is drafted here first; once it looks right it is moved into the
# server() section of app.R, where the plain variables below (start_year,
# end_year, min_emp, selected_industry) are replaced by Shiny inputs.
# ==============================================================================

library(tidyverse)
library(scales)
library(usmap)

# Load all cleaned objects (ts_wide, qcew_clean, wage_summary, ...) by running clean.R
source("clean.R")

# Placeholder "slider" values (later: Shiny inputs)
start_year        <- 2015                       # input$year_range[1]
end_year          <- 2025                       # input$year_range[2]
min_emp           <- 0                          # input$min_emp
selected_industry <- "Information Tech Media"   # input$selected_industry


# ==================================================
# Chart 1: Indexed line chart - wages vs. inflation
# ==================================================

chart1_data <- ts_wide |>
  filter(between(year, start_year, end_year)) |>
  select(date,
         `Avg Hourly Earnings` = Avg_Hourly_Earnings_Private,
         `CPI: All Items`      = CPI_All_Items,
         `CPI: Shelter`        = CPI_Shelter,
         `CPI: Food`           = CPI_Food,
         `CPI: Energy`         = CPI_Energy) |>
  pivot_longer(-date, names_to = "series", values_to = "value") |>
  group_by(series) |>
  arrange(date, .by_group = TRUE) |>
  mutate(index = 100 * value / first(value)) |>   # rescale: first month of window = 100
  ungroup()

ggplot(chart1_data, aes(x = date, y = index, color = series)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey60") +
  geom_line(linewidth = 0.9) +
  scale_color_manual(values = c(
    "Avg Hourly Earnings" = "#000000",
    "CPI: All Items"      = "#0072B2",
    "CPI: Shelter"        = "#D55E00",
    "CPI: Food"           = "#009E73",
    "CPI: Energy"         = "#E69F00"
  )) +
  labs(
    title    = "Are Wages Keeping Pace with Inflation?",
    subtitle = paste0("Indexed to 100 in January ", start_year,
                      "; gap in Oct 2025 = CPI not published (government shutdown)"),
    x = NULL,
    y = paste0("Index (Jan ", start_year, " = 100)"),
    color = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics (CES, CPI)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")


# ==================================================
# Chart 2: Calendar heatmap - real wage YoY %
# ==================================================

chart2_data <- ts_wide |>
  filter(year >= max(start_year, 2016), year <= end_year) |>   # 2015 has no prior-year data for YoY
  select(year, month_label, Real_Wage_YoY)

ggplot(chart2_data, aes(x = month_label, y = factor(year), fill = Real_Wage_YoY)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = ifelse(is.na(Real_Wage_YoY), "NA",
                               sprintf("%.1f", Real_Wage_YoY))),
            size = 3) +
  scale_fill_gradient2(
    low = "#B2182B", mid = "white", high = "#2166AC", midpoint = 0,
    limits = c(-4, 4), oob = scales::squish,     # cap color range so red stands out
    na.value = "grey85",
    name = "Real wage\nYoY %"
  ) +
  scale_y_discrete(limits = rev) +               # earliest year on top, read top-down
  labs(
    title    = "When Did Workers Lose Purchasing Power?",
    subtitle = "YoY % change in real hourly earnings (red = prices outpaced wages)\nColor capped at ±4%; grey = Oct 2025 CPI not published (shutdown)",
    x = NULL, y = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics (CES, CPI)"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank())


# ==================================================
# Chart 3: Grouped bar chart - annual average JOLTS turnover
# (group's code, reformatted for explore.R)
# ==================================================

chart3_data <- ts_wide |>
  filter(between(year, start_year, end_year)) |>
  group_by(year) |>
  summarise(
    Hires   = mean(JOLTS_Hires_k, na.rm = TRUE),
    Quits   = mean(JOLTS_Quits_k, na.rm = TRUE),
    Layoffs = mean(JOLTS_Layoffs_Discharges_k, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(c(Hires, Quits, Layoffs), names_to = "turnover_type", values_to = "count_k") |>
  mutate(turnover_type = factor(turnover_type, levels = c("Hires", "Quits", "Layoffs")))

ggplot(chart3_data, aes(x = factor(year), y = count_k / 1000, fill = turnover_type)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("Hires" = "#3976C5", "Quits" = "#16998B", "Layoffs" = "#D97735")) +
  labs(
    title    = "U.S. Job Turnover by Year",
    subtitle = "Average monthly hires, quits, and layoffs & discharges",
    x = NULL, y = "Average monthly count (millions)", fill = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics (JOLTS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        axis.text.x = element_text(angle = 45, hjust = 1))


# ==================================================
# Chart 4: Violin + boxplot - county weekly wages by industry
# (group's code, reformatted; industries now ordered by median wage)
# ==================================================

chart4_data <- qcew_clean |>
  filter(industry_code != "10", annual_avg_emplvl >= min_emp) |>
  mutate(industry_clean = fct_reorder(industry_clean, annual_avg_wkly_wage, .fun = median))

chart4_weighted <- chart4_data |>
  group_by(industry_clean) |>
  summarise(weighted_avg = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
            .groups = "drop")

ggplot(chart4_data, aes(x = industry_clean, y = annual_avg_wkly_wage)) +
  geom_violin(fill = "#85B8D1", alpha = 0.7, color = NA) +
  geom_boxplot(width = 0.12, outlier.shape = NA) +
  geom_point(data = chart4_weighted, aes(y = weighted_avg),
             color = "red", size = 3.5, shape = 18) +
  scale_y_log10(labels = dollar_format()) +
  coord_flip() +
  labs(
    title    = "County Wage Distribution by Industry",
    subtitle = "Violin = spread across counties; red diamond = employment-weighted average (log scale)",
    x = NULL, y = "Average weekly wage (USD, log scale)",
    caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
  ) +
  theme_minimal(base_size = 12)


# ==================================================
# Chart 5: County choropleth map - weekly wages for one industry
# (group's code, reformatted; fill now on a log scale)
# ==================================================

chart5_data <- qcew_clean |>
  filter(industry_clean == selected_industry, annual_avg_emplvl >= min_emp) |>
  select(fips = area_fips, annual_avg_wkly_wage)

plot_usmap(regions = "counties", data = chart5_data,
           values = "annual_avg_wkly_wage", color = "white", linewidth = 0.05) +
  scale_fill_viridis_c(
    option = "viridis", trans = "log10",
    labels = dollar_format(), na.value = "grey90",
    name = "Weekly wage\n(log scale)"
  ) +
  labs(
    title    = "Where Are the High-Wage Counties?",
    subtitle = paste(selected_industry, "- 2024 average weekly wage; grey = no published data"),
    caption  = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
  ) +
  theme(legend.position = "right",
        plot.title = element_text(face = "bold"))


# ==================================================
# Chart 6: Small multiples - JOLTS turnover & quits-to-layoffs ratio
# ==================================================

chart6_data <- ts_wide |>
  filter(between(year, start_year, end_year)) |>
  transmute(
    date,
    `Job Openings (millions)`         = JOLTS_Job_Openings_k / 1000,
    `Hires (millions)`                = JOLTS_Hires_k / 1000,
    `Quits (millions)`                = JOLTS_Quits_k / 1000,
    `Layoffs & Discharges (millions)` = JOLTS_Layoffs_Discharges_k / 1000,
    `Quits-to-Layoffs Ratio`          = quits_to_layoffs
  ) |>
  pivot_longer(-date, names_to = "metric", values_to = "value") |>
  mutate(metric = factor(metric, levels = unique(metric)))   # keep panel order as written

ggplot(chart6_data, aes(x = date, y = value)) +
  annotate("rect",
           xmin = as.Date("2020-01-01"), xmax = as.Date("2020-12-31"),
           ymin = -Inf, ymax = Inf, fill = "grey85", alpha = 0.6) +
  geom_line(color = "#0072B2", linewidth = 0.8) +
  facet_wrap(~ metric, scales = "free_y", ncol = 3) +
  labs(
    title    = "How Tight Was the Labor Market?",
    subtitle = "Monthly JOLTS turnover; shaded area = 2020 pandemic shock",
    x = NULL, y = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics (JOLTS)"
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold"))
