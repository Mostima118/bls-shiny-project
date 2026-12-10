# ==============================================================================
# clean.R - Data loading, cleaning & feature engineering
# Draft workspace: once verified, the code here is copied into the top of app.R
# (STEP 1). Lines marked "# Check:" are for inspection only and are NOT needed
# in app.R.
# ==============================================================================

library(tidyverse)
library(lubridate)

# ==================================================
# PART A: BLS MONTHLY TIME SERIES (2015-2025)
# ==================================================

# 1. Load the raw time series (long format: one row per metric per month)
ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)

# 2. Pivot long -> wide so each metric becomes its own column
#    (needed for cross-series formulas such as Real_Wage)
ts_wide <- ts_raw |>
  select(date, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)   # chronological order is required before using lag()

# Check: should be 132 rows (11 years x 12 months) x 13 columns (date + 12 metrics)
dim(ts_wide)
# Check: Oct 2025 CPI and unemployment are NA (2025 federal government shutdown)
ts_wide |> filter(date == as.Date("2025-10-01")) |> glimpse()

# 3. Real (inflation-adjusted) hourly wage, in constant Dec 2025 dollars
#    Real_Wage = nominal wage x (CPI_base / CPI_t)
cpi_base <- ts_wide |>
  filter(date == as.Date("2025-12-01")) |>
  pull(CPI_All_Items)

stopifnot(length(cpi_base) == 1, is.finite(cpi_base), cpi_base > 0)

ts_wide <- ts_wide |>
  mutate(Real_Wage = Avg_Hourly_Earnings_Private * cpi_base / CPI_All_Items)

# Check: Dec 2025 real wage equals the nominal wage; Oct 2025 is NA
ts_wide |>
  select(date, Avg_Hourly_Earnings_Private, CPI_All_Items, Real_Wage) |>
  filter(date %in% as.Date(c("2015-01-01", "2020-04-01", "2025-10-01", "2025-12-01"))) |>
  print(width = Inf)

# 4. Year-over-year (YoY) % change
#    lag(x, 12) looks 12 ROWS back, so rows must be sorted by date and the
#    Oct 2025 NA row must be KEPT; otherwise Nov 2025 would be compared
#    with Dec 2024 instead of Nov 2024.
yoy_pct <- function(x) {
  prev <- lag(x, 12)                                  # value 12 months earlier
  if_else(prev > 0, 100 * (x / prev - 1), NA_real_)   # guard against zero / NA
}

ts_wide <- ts_wide |>
  arrange(date) |>
  mutate(
    Wage_YoY              = yoy_pct(Avg_Hourly_Earnings_Private),
    Real_Wage_YoY         = yoy_pct(Real_Wage),
    Inflation_YoY         = yoy_pct(CPI_All_Items),
    Core_Inflation_YoY    = yoy_pct(CPI_Core_Ex_Food_Energy),  # excludes food & energy
    Food_Inflation_YoY    = yoy_pct(CPI_Food),
    Shelter_Inflation_YoY = yoy_pct(CPI_Shelter),
    Energy_Inflation_YoY  = yoy_pct(CPI_Energy)
  )

# Check: first 12 months are NA (no prior-year data); Nov 2025 is computed correctly
ts_wide |>
  select(date, Wage_YoY, Inflation_YoY, Core_Inflation_YoY, Real_Wage_YoY) |>
  filter(date %in% as.Date(c("2015-12-01", "2016-01-01", "2022-06-01",
                             "2025-10-01", "2025-11-01"))) |>
  print(width = Inf)

# 5. Quits-to-layoffs ratio: a measure of worker bargaining power
#    (> 1 means more workers quit voluntarily than are laid off)
ts_wide <- ts_wide |>
  mutate(
    quits_to_layoffs = if_else(JOLTS_Layoffs_Discharges_k > 0,
                               JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k,
                               NA_real_)
  )

# 6. Calendar fields and economic periods
ts_wide <- ts_wide |>
  mutate(
    year        = year(date),
    month       = month(date),
    month_label = month(date, label = TRUE),   # ordered factor: Jan < Feb < ... < Dec
    economic_period = factor(
      case_when(
        year <= 2019 ~ "Pre-pandemic",
        year == 2020 ~ "Pandemic shock",
        year <= 2023 ~ "Recovery and inflation",
        TRUE         ~ "Recent period"
      ),
      levels = c("Pre-pandemic", "Pandemic shock",
                 "Recovery and inflation", "Recent period")
    )
  )

# Check: months per period (60 + 12 + 36 + 24 = 132) and average quits-to-layoffs
ts_wide |>
  group_by(economic_period) |>
  summarise(months = n(),
            avg_quits_to_layoffs = mean(quits_to_layoffs, na.rm = TRUE))


# ==================================================
# PART B: QCEW COUNTY-LEVEL WAGES (2024 ANNUAL)
# ==================================================

# 7. Load county data; FIPS and industry codes must be read as text
#    so leading zeros are preserved (e.g., "01001" must not become 1001)
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips     = col_character(),
                   industry_code = col_character(),
                   qtr           = col_character(),
                   .default      = col_guess()),
  show_col_types = FALSE
)

# 8. Remove rows that are not real counties
qcew_geo <- qcew_raw |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>   # first 2 digits = state code
  filter(
    str_detect(area_fips, "^[0-9]{5}$"),     # must be exactly 5 digits
    !str_detect(area_fips, "(000|999)$"),    # drop statewide totals (000) and unknown counties (999)
    state_fips <= "56"                       # drop territories (72 Puerto Rico, 78 Virgin Islands)
  )

# Check: rows before, after, and removed (group version: 15,896 -> 15,318, 578 removed)
nrow(qcew_raw)
nrow(qcew_geo)
nrow(qcew_raw) - nrow(qcew_geo)

# 9. Lookup table: 2-digit state FIPS -> postal abbreviation & Census region
#    (provided in the app.R starter template)
state_lookup <- tibble(
  state_fips = c("01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
                 "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
                 "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
                 "50","51","53","54","55","56"),
  state_abbr = c("AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
                 "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
                 "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
                 "VT","VA","WA","WV","WI","WY"),
  region = c("South","West","West","South","West","West","Northeast","South","South","South",
             "South","West","West","Midwest","Midwest","Midwest","Midwest","South","South",
             "Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West",
             "Midwest","West","Northeast","Northeast","West","Northeast","South","Midwest",
             "Midwest","South","West","Northeast","Northeast","South","Midwest","South",
             "South","West","Northeast","South","West","South","Midwest","West")
)

# 10. Attach state abbreviation & region; clean industry labels for charts
qcew_geo <- qcew_geo |>
  left_join(state_lookup, by = "state_fips") |>
  mutate(industry_clean = str_replace_all(industry_label, "_", " "))

# Check: every county should match a state (expect 0)
sum(is.na(qcew_geo$state_abbr))
# Check: rows per region and per industry
count(qcew_geo, region)
count(qcew_geo, industry_clean)

# 11. Validate key numeric fields (guards log scales / ratios) and engineer workplace size
qcew_clean <- qcew_geo |>
  filter(
    is.finite(annual_avg_emplvl), is.finite(annual_avg_wkly_wage),
    annual_avg_emplvl > 0,        annual_avg_wkly_wage > 0
  ) |>
  mutate(
    workers_per_estab = if_else(annual_avg_estabs > 0,
                                annual_avg_emplvl / annual_avg_estabs,
                                NA_real_)
  )

# Check: rows removed by validation (expect 0)
nrow(qcew_geo) - nrow(qcew_clean)
# Check: typical workplace size by industry (total row excluded - it overlaps the industries)
qcew_clean |>
  filter(industry_code != "10") |>
  group_by(industry_clean) |>
  summarise(counties   = n(),
            median_wpe = median(workers_per_estab, na.rm = TRUE),
            max_wpe    = max(workers_per_estab, na.rm = TRUE)) |>
  arrange(desc(median_wpe))

# 12. Official national QCEW benchmarks (US000), used for Task 3 verification
qcew_national <- read_csv(
  "data/bls_qcew_national.csv",
  col_types = cols(area_fips     = col_character(),
                   industry_code = col_character(),
                   qtr           = col_character(),
                   .default      = col_guess()),
  show_col_types = FALSE
) |>
  mutate(industry_clean = str_replace_all(industry_label, "_", " "))

# Check: 6 rows (total + 5 industries)
qcew_national |> select(industry_clean, annual_avg_emplvl, annual_avg_wkly_wage)


# ==================================================
# PART C: DATA AUDIT TABLES (shown on Tab 1)
# ==================================================

# 13a. Time-series audit: missing values per metric
ts_audit <- ts_raw |>
  group_by(metric) |>
  summarise(
    observations = n(),
    missing      = sum(is.na(value)),
    missing_pct  = round(100 * mean(is.na(value)), 2),
    .groups = "drop"
  )

# 13b. QCEW audit: rows retained at each cleaning stage
qcew_audit <- tibble(
  stage = c("Raw county download",
            "After removing 999 / territory rows",
            "After wage & employment validation"),
  rows  = c(nrow(qcew_raw), nrow(qcew_geo), nrow(qcew_clean))
) |>
  mutate(
    rows_removed = first(rows) - rows,
    retained_pct = round(100 * rows / first(rows), 2)
  )

# Check
ts_audit
qcew_audit


# ==================================================
# PART D: TASK 3 - WEIGHTED vs UNWEIGHTED WAGES
# ==================================================

# 14. "Typical county" (unweighted median) vs "typical worker" (employment-weighted mean)
#     weighted avg weekly wage = sum(total annual wages) / (52 * sum(employment))
wage_summary <- qcew_clean |>
  filter(industry_code != "10") |>          # industries only; exclude the overlapping total
  group_by(industry_code, industry_clean) |>
  summarise(
    counties          = n(),
    total_employment  = sum(annual_avg_emplvl),
    unweighted_median = median(annual_avg_wkly_wage),
    weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
    .groups = "drop"
  ) |>
  mutate(gap_pct = 100 * (weighted_avg - unweighted_median) / unweighted_median) |>
  arrange(desc(gap_pct))

wage_summary |> print(width = Inf)

# 15. Verify against official BLS national totals (US000)
benchmark_check <- wage_summary |>
  left_join(
    qcew_national |>
      select(industry_code,
             official_wage       = annual_avg_wkly_wage,
             official_employment = annual_avg_emplvl),
    by = "industry_code"
  ) |>
  mutate(
    wage_diff_pct    = 100 * (weighted_avg - official_wage) / official_wage,
    employment_cover = 100 * total_employment / official_employment   # share of national jobs covered
  )

benchmark_check |>
  select(industry_clean, weighted_avg, official_wage, wage_diff_pct, employment_cover) |>
  print(width = Inf)

# ==================================================
# PART E: TASK 5A - HYPOTHESIS TEST
# ==================================================

# 16. Two-sample (Welch) t-test: real hourly wage, 2015-2019 vs 2021-2025
#     2020 is excluded (composition effect distorts average wages that year);
#     Oct 2025 is dropped automatically because Real_Wage is NA.
ttest_data <- ts_wide |>
  filter(year != 2020, !is.na(Real_Wage)) |>
  mutate(era = factor(if_else(year <= 2019, "2015-2019", "2021-2025"),
                      levels = c("2021-2025", "2015-2019")))   # estimate = post - pre

count(ttest_data, era)   # Check: sample size per group

wage_ttest      <- t.test(Real_Wage ~ era, data = ttest_data)
wage_ttest_tidy <- broom::tidy(wage_ttest)

wage_ttest
wage_ttest_tidy |>
  select(estimate, estimate1, estimate2, statistic, p.value, conf.low, conf.high) |>
  print(width = Inf)

# ==================================================
# PART F: TASK 5B - LINEAR REGRESSION MODEL (lm)
# (in app.R this block goes at the END of server(), outside any reactive())
# ==================================================

# 17. Modeling data: industries only, positive establishments, no missing predictors
model_df <- qcew_clean |>
  filter(industry_code != "10",
         annual_avg_estabs > 0,
         is.finite(workers_per_estab))

# 18. Fit: log(weekly wage) ~ log(establishments) + workplace size + industry
wage_lm <- lm(log(annual_avg_wkly_wage) ~ log(annual_avg_estabs) + workers_per_estab + industry_clean,
              data = model_df)

wage_lm_glance <- broom::glance(wage_lm)                     # R², F-statistic, N, ...
wage_lm_tidy   <- broom::tidy(wage_lm, conf.int = TRUE)      # one row per coefficient
wage_lm_aug    <- broom::augment(wage_lm, data = model_df)   # fitted values & residuals

# Check: goodness of fit
wage_lm_glance |>
  select(r.squared, adj.r.squared, sigma, statistic, p.value, nobs) |>
  print(width = Inf)

# Check: coefficients, plus % effect on wages (log model: 100 * (exp(b) - 1))
wage_lm_tidy |>
  mutate(pct_effect = 100 * (exp(estimate) - 1)) |>
  select(term, estimate, std.error, statistic, p.value, pct_effect) |>
  print(width = Inf)

# ==================================================
# Task 5B: Linear trend plot - establishments vs. weekly wage
# ==================================================

ggplot(model_df, aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = industry_clean)) +
  geom_point(alpha = 0.15, size = 0.8) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1) +
  scale_x_log10(labels = comma_format()) +
  scale_y_log10(labels = dollar_format(accuracy = 1)) +        # $1,000 instead of $1,000.00
  labs(
    title    = "Bigger Local Markets Pay More",
    subtitle = "Each point = one county x industry (log-log); lines = linear fit per industry",
    x = "Number of establishments (log scale)",
    y = "Average weekly wage (log scale)",
    color = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top") +
  guides(color = guide_legend(nrow = 2))                       # wrap legend onto 2 rows


# ==================================================
# Task 5B: Residuals vs. fitted diagnostic plot
# ==================================================

ggplot(wage_lm_aug, aes(x = .fitted, y = .resid)) +
  geom_point(alpha = 0.15, size = 0.8, color = "#0072B2") +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  geom_smooth(method = "loess", se = FALSE, color = "black", linewidth = 0.8) +
  labs(
    title    = "Residuals vs. Fitted Values",
    subtitle = "Should scatter randomly around 0; black line = loess trend",
    x = "Fitted log(weekly wage)",
    y = "Residual (actual - fitted, log scale)",
    caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
  ) +
  theme_minimal(base_size = 12)

# ==================================================
# Task 5B: Live prediction (later: inputs come from Shiny)
# ==================================================

pred_input <- tibble(
  industry_clean    = "Information Tech Media",   # input$pred_industry
  annual_avg_estabs = 200,                        # input$pred_estabs
  workers_per_estab = 25                          # input$pred_wpe
)

pred_log <- predict(wage_lm, newdata = pred_input, interval = "confidence")
pred     <- exp(pred_log)          # back-transform from log(wage) to dollars

pred       # fit = predicted weekly wage; lwr / upr = 95% confidence interval

# Benchmark: compare with the actual county median & weighted average for that industry
wage_summary |>
  filter(industry_clean == pred_input$industry_clean) |>
  select(industry_clean, unweighted_median, weighted_avg)

