# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(usmap)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.title.position   = "plot",   # align title/subtitle with the left edge of the image
      plot.caption.position = "plot",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)


# ==============================================================================
# STEP 1: LOAD, AUDIT, CLEAN & ENGINEER FEATURES (runs ONCE at app start)
# Data were downloaded beforehand by fetch_bls_data.R - no live API calls here.
# ==============================================================================

# ---------- A. BLS monthly time series (2015-2025) ----------
ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)

# Pivot long -> wide (one column per metric); sort by date before lag()
ts_wide <- ts_raw |>
  select(date, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)

# Real hourly wage in constant Dec 2025 dollars
cpi_base <- ts_wide |>
  filter(date == as.Date("2025-12-01")) |>
  pull(CPI_All_Items)
stopifnot(length(cpi_base) == 1, is.finite(cpi_base), cpi_base > 0)

ts_wide <- ts_wide |>
  mutate(Real_Wage = Avg_Hourly_Earnings_Private * cpi_base / CPI_All_Items)

# Year-over-year % change; the Oct 2025 NA row is KEPT so lag(x, 12) stays aligned
yoy_pct <- function(x) {
  prev <- lag(x, 12)
  if_else(prev > 0, 100 * (x / prev - 1), NA_real_)
}

ts_wide <- ts_wide |>
  mutate(
    Wage_YoY              = yoy_pct(Avg_Hourly_Earnings_Private),
    Real_Wage_YoY         = yoy_pct(Real_Wage),
    Inflation_YoY         = yoy_pct(CPI_All_Items),
    Core_Inflation_YoY    = yoy_pct(CPI_Core_Ex_Food_Energy),
    Food_Inflation_YoY    = yoy_pct(CPI_Food),
    Shelter_Inflation_YoY = yoy_pct(CPI_Shelter),
    Energy_Inflation_YoY  = yoy_pct(CPI_Energy),
    # Worker bargaining power: > 1 means more quits than layoffs
    quits_to_layoffs = if_else(JOLTS_Layoffs_Discharges_k > 0,
                               JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k, NA_real_),
    year        = year(date),
    month       = month(date),
    month_label = month(date, label = TRUE),   # ordered factor Jan < ... < Dec
    economic_period = factor(
      case_when(
        year <= 2019 ~ "Pre-pandemic",
        year == 2020 ~ "Pandemic shock",
        year <= 2023 ~ "Recovery and inflation",
        TRUE         ~ "Recent period"
      ),
      levels = c("Pre-pandemic", "Pandemic shock", "Recovery and inflation", "Recent period")
    )
  )

# ---------- B. QCEW county-level wages (2024 annual) ----------
qcew_col_types <- cols(area_fips = col_character(), industry_code = col_character(),
                       qtr = col_character(), .default = col_guess())

qcew_raw <- read_csv("data/bls_qcew_county.csv", col_types = qcew_col_types,
                     show_col_types = FALSE)

# Keep real counties only: 5-digit FIPS, not 000/999, 50 states + DC
qcew_geo <- qcew_raw |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  filter(
    str_detect(area_fips, "^[0-9]{5}$"),
    !str_detect(area_fips, "(000|999)$"),
    state_fips <= "56"
  ) |>
  left_join(state_lookup, by = "state_fips") |>
  mutate(industry_clean = str_replace_all(industry_label, "_", " "))

# Guard against non-positive values; engineer average workplace size
qcew_clean <- qcew_geo |>
  filter(is.finite(annual_avg_emplvl), is.finite(annual_avg_wkly_wage),
         annual_avg_emplvl > 0, annual_avg_wkly_wage > 0) |>
  mutate(workers_per_estab = if_else(annual_avg_estabs > 0,
                                     annual_avg_emplvl / annual_avg_estabs, NA_real_))

# Official national benchmarks (US000) for Task 3 verification
qcew_national <- read_csv("data/bls_qcew_national.csv", col_types = qcew_col_types,
                          show_col_types = FALSE) |>
  mutate(industry_clean = str_replace_all(industry_label, "_", " "))

# ---------- C. Audit tables (Tab 1) ----------
ts_audit <- ts_raw |>
  group_by(metric) |>
  summarise(observations = n(),
            missing      = sum(is.na(value)),
            missing_pct  = round(100 * mean(is.na(value)), 2),
            .groups = "drop")

qcew_audit <- tibble(
  stage = c("Raw county download",
            "After removing 999 / territory rows",
            "After wage & employment validation"),
  rows  = c(nrow(qcew_raw), nrow(qcew_geo), nrow(qcew_clean))
) |>
  mutate(rows_removed = first(rows) - rows,
         retained_pct = round(100 * rows / first(rows), 2))

# ---------- D. Task 3 helper: typical county vs. typical worker ----------
# Reused in server() so the table can react to the minimum-employment slider
wage_summary_fn <- function(data) {
  data |>
    filter(industry_code != "10") |>     # exclude the overlapping all-industry total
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
}

# Fixed benchmark check on the full cleaned sample (not affected by sidebar filters)
benchmark_check <- wage_summary_fn(qcew_clean) |>
  left_join(qcew_national |>
              select(industry_code,
                     official_wage       = annual_avg_wkly_wage,
                     official_employment = annual_avg_emplvl),
            by = "industry_code") |>
  mutate(wage_diff_pct    = 100 * (weighted_avg - official_wage) / official_wage,
         employment_cover = 100 * total_employment / official_employment)

# Dropdown choices: the five industries (total row excluded)
filter_choices <- qcew_clean |>
  filter(industry_code != "10") |>
  distinct(industry_clean) |>
  arrange(industry_clean) |>
  pull(industry_clean)

# Audit detail: what the 578 removed rows were (unknown "999" counties vs. territories)
qcew_removed <- qcew_raw |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  summarise(unknown_999 = sum(str_detect(area_fips, "999$") & state_fips <= "56"),
            territory   = sum(state_fips > "56"))


# ==============================================================================
# STEP 2: STATISTICAL HYPOTHESIS TEST (Task 5A)
# Welch two-sample t-test: real hourly wage, 2015-2019 vs. 2021-2025.
# 2020 is excluded (composition effect); Oct 2025 drops out because Real_Wage is NA.
# ==============================================================================
ttest_data <- ts_wide |>
  filter(year != 2020, !is.na(Real_Wage)) |>
  mutate(era = factor(if_else(year <= 2019, "2015-2019", "2021-2025"),
                      levels = c("2021-2025", "2015-2019")))   # estimate = post - pre

ttest_n         <- count(ttest_data, era)
wage_ttest      <- t.test(Real_Wage ~ era, data = ttest_data)
wage_ttest_tidy <- broom::tidy(wage_ttest)


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "Where Work Pays", titleWidth = 260),

  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),

    # --- Sidebar filters for Tab 2 (Charts) ---
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        sliderInput("year_range", "Year Range (Charts 1-4)",
                    min = 2015, max = 2025, value = c(2015, 2025), step = 1, sep = ""),
        selectInput("selected_industry", "Industry (Map & KPIs)",
                    choices = filter_choices, selected = "Information Tech Media"),
        sliderInput("min_emp", "Min. County Employment (Charts 5-6, Task 3)",
                    min = 0, max = 5000, value = 0, step = 50)
      )
    ),

    # --- Sidebar note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Model Summary"),
        p("Inspect the hypothesis test, the fitted lm(), its diagnostics, and try live predictions.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),

    div(class = "sidebar-footer-note", "Source: U.S. Bureau of Labor Statistics (BLS).")
  ),

  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (from the starter template - no need to edit)
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),

    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Work Pays: U.S. Wages, Inflation & Geography (2015-2025)",
               style = "margin-top: 0; font-weight: 600;"),
            p("Focus area: Wages, Inflation & Job Turnover. We combine the BLS monthly time series
               (CPI, CES earnings, unemployment, JOLTS; Jan 2015 - Dec 2025) with QCEW 2024 county-level
               wages for five private industries to connect national pay trends with where
               high-paying jobs are located.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Did private-sector hourly wages keep pace with inflation from 2015 to 2025,
                       and which CPI category (shelter, food, energy) rose fastest?"),
              tags$li("Was inflation-adjusted (real) hourly pay significantly different after the
                       pandemic (2021-2025) than before it (2015-2019)?"),
              tags$li("How did hires, quits, and layoffs, and the quits-to-layoffs ratio, shift across
                       the pre-pandemic, pandemic, recovery, and recent periods?"),
              tags$li("How large is the gap between the typical county's wage and the typical
                       worker's (employment-weighted) wage in each industry, and what does it reveal
                       about geographic concentration?"),
              tags$li("How well do business count, workplace size, and industry explain county-level
                       weekly wages?")
            )
          )
        ),
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),
        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary", status = "warning",
            solidHeader = TRUE, width = 6,
            p("Six values are missing in October 2025 (five CPI series and the unemployment rate)
               because BLS did not publish them during the 2025 federal government shutdown. They are
               kept as NA (no imputation) so that 12-month lags stay aligned. In QCEW, FIPS codes are
               read as text to keep leading zeros. We also drop unknown-county (999) rows and
               territories (Puerto Rico, Virgin Islands) and check that wages and employment are
               positive. Extreme small-county values are kept, not trimmed."),
            tableOutput("audit_table"),
            tableOutput("ts_audit_table")
          ),
          box(
            title = "Engineered Features", status = "success",
            solidHeader = TRUE, width = 6,
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: DATA STORY & CHARTS
      # =======================================================================
      tabItem(
        tabName = "charts",
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        fluidRow(
          box(
            title = "Chart 1: Are Wages Keeping Pace with Inflation?", status = "primary",
            solidHeader = TRUE, width = 12,
            plotOutput("chart_1", height = 380),
            p(tags$b("Insight (full 2015-2025 window): "),
              "Nominal hourly earnings rose about 50%, beating overall CPI (+39%), food (+40%), and
               energy (+43%). Shelter rose about 53%, faster than paychecks, so housing costs absorbed
               much of the wage gains. Energy was by far the most volatile series: it fell below its
               2015 level in 2016 and 2020, then spiked to about 165 in June 2022. Use the year slider
               to re-index all lines to a different starting year.")
          )
        ),
        fluidRow(
          box(
            title = "Chart 2: When Did Workers Lose Purchasing Power?", status = "primary",
            solidHeader = TRUE, width = 12,
            plotOutput("chart_2", height = 430),
            p(tags$b("Insight: "),
              "Real wages fell year over year for two straight years, from April 2021 to April 2023,
               bottoming near -3.4% as inflation outran pay. The bright blue 2020 cells reflect a
               composition effect, not a raise: millions of low-wage workers lost their jobs, which
               mechanically lifted the average wage of those still employed. Since mid-2023 real wages
               have grown again at about 1% per year.")
          )
        ),
        fluidRow(
          box(
            title = "Chart 3: Annual Job Turnover", status = "primary",
            solidHeader = TRUE, width = 12,
            plotOutput("chart_3", height = 380),
            p(tags$b("Insight: "),
              "Average monthly layoffs nearly doubled in 2020 (3.4M vs. 1.8M in 2019), while quits
               dipped. Quits then surged to a record 4.2M per month in 2022 (the Great Resignation).
               Since then hires and quits have fallen back to roughly 2015-2016 levels (about 5.2M and
               3.2M in 2025), signaling a cooling labor market.")
          )
        ),
        fluidRow(
          box(
            title = "Chart 4: How Tight Was the Labor Market? (Monthly)", status = "primary",
            solidHeader = TRUE, width = 12,
            plotOutput("chart_4", height = 460),
            p(tags$b("Insight: "),
              "Monthly data reveal shocks that annual averages hide. In March 2020 layoffs spiked to
               about 13M, and by April the quits-to-layoffs ratio collapsed to 0.22 (roughly 4.6
               layoffs per quit). Job openings peaked at 12.3M in March 2022, and the ratio peaked at
               3.4 in April 2022. Both have since eased, with the ratio near 1.9, close to its
               pre-pandemic level.")
          )
        ),
        fluidRow(
          box(
            title = "Chart 5: County Wage Distribution by Industry", status = "primary",
            solidHeader = TRUE, width = 12,
            plotOutput("chart_5", height = 400),
            p(tags$b("Insight (min. employment = 0): "),
              "Information Tech Media has the widest spread across counties (middle 50% from $958 to
               $1,578 per week) and the longest upper tail: its top county, San Mateo, CA, pays about
               $12,900 per week. In every industry the red diamond (typical worker) sits to the right
               of the box median (typical county), because large urban counties pay more. Raising the
               minimum-employment slider removes small-county noise.")
          )
        ),
        fluidRow(
          box(
            title = "Task 3: Typical County vs. Typical Worker", status = "info",
            solidHeader = TRUE, width = 12,
            tableOutput("task3_table"),
            p(tags$b("Insight (min. employment = 0): "),
              "Across all five industries, the employment-weighted average weekly wage exceeds the
               median county wage, meaning larger counties pay more. The gap is largest for Information
               Tech Media (+174%: $3,394 vs. $1,238), signaling extreme concentration in a few tech
               hubs, and smallest for Healthcare (+21%), which is spread nationwide. This table updates
               with the minimum-employment slider.")
          )
        ),
        fluidRow(
          box(
            title = "Task 3: Verification Against Official BLS US000 Totals", status = "success",
            solidHeader = TRUE, width = 12,
            tableOutput("benchmark_table"),
            p(tags$b("Insight: "),
              "Our county-based weighted averages match official BLS national figures within
               +/-1.3%. Gaps remain because suppressed small-county data and unassigned 999 rows are
               excluded from the county file but included in the US000 totals. The effect is largest
               for Information Tech Media, where county rows cover only 87% of national employment.
               This check uses the full sample and ignores the sidebar filters.")
          )
        ),
        fluidRow(
          box(
            title = "Chart 6: Where Are the High-Wage Counties?", status = "primary",
            solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 520),
            p(tags$b("Insight: "), textOutput("map_insight", inline = TRUE)),
            p("Grey counties have no published data (suppressed, absent, or filtered out); grey does
               not mean zero wages.", style = "color: #64748b; font-size: 12px;")
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, lm() & LIVE PREDICTOR
      # =======================================================================
      tabItem(
        tabName = "model",
        fluidRow(
          box(
            title = "Task 5A: Did Real Wages Change After the Pandemic? (Welch Two-Sample t-Test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p(tags$b("H0: "), "Average real hourly earnings (Dec 2025 dollars) were the same in
               2015-2019 and 2021-2025. ", tags$b("H1: "), "The averages differ."),
            tableOutput("hypothesis_test_table"),
            p(tags$b("Conclusion: "), textOutput("ttest_conclusion", inline = TRUE)),
            p(tags$b("Caveat: "), "Monthly observations are autocorrelated (one month's wage is
               close to the next), which violates the t-test's independence assumption and makes the
               p-value look smaller than it truly is. Because the gap is very large, the conclusion
               would not change.", style = "color: #64748b; font-size: 12px;")
          )
        ),
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: What Explains County Wages? (Linear Regression)",
               style = "margin-top: 0; font-weight: 600;"),
            p("Target: log(average weekly wage) for each county x industry in QCEW 2024. Predictors:
               log(number of establishments), a proxy for local market size; workers per
               establishment, a proxy for workplace size; and industry, with Accommodation & Food
               Services as the reference group. Wages and establishment counts are strongly
               right-skewed, so taking logs makes the relationships closer to linear, which suits
               lm(). Slopes on logged terms read as approximate % effects.",
              style = "color: #4a5568;"),
            uiOutput("lm_equation")
          )
        ),
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),
        fluidRow(
          box(
            title = "Enter Values for Live Prediction", status = "primary",
            solidHeader = TRUE, width = 4,
            selectInput("pred_industry", "Industry", choices = filter_choices,
                        selected = "Information Tech Media"),
            numericInput("pred_estabs", "Number of Establishments", value = 200, min = 1, max = 50000),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 250, value = 25)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison", status = "primary",
            solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)", status = "info",
            solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        fluidRow(
          box(
            title = "Linear Trend Plot", status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("lm_trend_plot", height = 380),
            p(tags$b("Insight: "),
              "Every industry slopes upward: counties with more establishments (bigger local
               markets) pay more. Information Tech Media is steepest. In small counties it pays about
               the same as manufacturing, but in the largest hubs it pays nearly twice as much.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residuals vs. Fitted", status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("lm_resid_plot", height = 380),
            p(tags$b("Diagnostics & Limitations: "),
              "Most residuals scatter evenly around 0, so the linear form fits the bulk of counties.
               However, the loess line bends upward at the highest fitted values: the model
               underpredicts top tech hubs. The model also assumes one common slope for all
               industries, whereas the trend plot shows Information Tech Media is steeper. Residual
               spread is wider near fitted values of about 7.0 (heteroskedasticity), and a few
               single-employer counties are extreme outliers. Omitted factors include cost of living,
               education, and metro status.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)


# ==============================================================================
# 4. SERVER: Tab 1 -> Tab 2 (EDA charts) -> Tab 3 (test, then lm() LAST)
# ==============================================================================
server <- function(input, output, session) {

  # ===========================================================================
  # TAB 1: OVERVIEW & DATA AUDIT
  # ===========================================================================
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(ts_wide)), "Months of BLS time series (Jan 2015 - Dec 2025)",
             icon = icon("calendar"), color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "Clean county x industry rows (QCEW 2024)",
             icon = icon("map-marker-alt"), color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(paste(length(filter_choices), "industries"), "Plus 12 monthly BLS metrics",
             icon = icon("industry"), color = "purple", width = NULL)
  })

  output$audit_table <- renderTable({
    tibble(
      `Audit Check` = c(
        "Time series: raw rows (12 metrics x 132 months)",
        "Time series: NA values (all in Oct 2025, shutdown)",
        "QCEW: raw county rows downloaded",
        "QCEW: unknown-county (999) rows removed",
        "QCEW: territory rows removed (PR, VI)",
        "QCEW: non-positive wage / employment rows removed",
        "QCEW: clean rows retained",
        "Healthcare vs. Retail counties (disclosure suppression)"
      ),
      Result = c(
        comma(nrow(ts_raw)),
        paste(sum(is.na(ts_raw$value)), "(kept as NA, not imputed)"),
        comma(nrow(qcew_raw)),
        comma(qcew_removed$unknown_999),
        comma(qcew_removed$territory),
        comma(nrow(qcew_geo) - nrow(qcew_clean)),
        paste0(comma(nrow(qcew_clean)), " (", qcew_audit$retained_pct[3], "%)"),
        paste(sum(qcew_clean$industry_clean == "Healthcare Social Assistance"), "vs.",
              sum(qcew_clean$industry_clean == "Retail Trade"))
      )
    )
  }, striped = TRUE, width = "100%")

  output$ts_audit_table <- renderTable({
    ts_audit |>
      filter(missing > 0) |>
      transmute(`Metric with missing values` = metric,
                Missing = missing, `Missing %` = missing_pct)
  }, striped = TRUE, width = "100%")

  output$features_table <- renderTable({
    tibble(
      Feature = c("Real_Wage", "Wage / Inflation YoY %", "quits_to_layoffs",
                  "economic_period", "Index (window start = 100)",
                  "workers_per_estab", "Weighted vs. unweighted gap %"),
      Formula = c("Avg_Hourly_Earnings x (CPI_Dec2025 / CPI_t)",
                  "100 x (x_t / x_t-12 - 1)",
                  "JOLTS_Quits / JOLTS_Layoffs",
                  "2015-19 / 2020 / 2021-23 / 2024-25",
                  "100 x x_t / x_first month of window",
                  "annual_avg_emplvl / annual_avg_estabs",
                  "100 x (weighted avg / county median - 1)"),
      Meaning = c("Hourly pay in constant Dec 2025 dollars (purchasing power)",
                  "Growth vs. same month last year (wages, real wages, CPI, core, food, shelter, energy)",
                  "Worker bargaining power; > 1 = more quits than layoffs",
                  "Pre-pandemic, Pandemic shock, Recovery and inflation, Recent period",
                  "Compares mixed-unit series on one axis (computed live in Chart 1)",
                  "Average workplace size in a county and industry",
                  "How concentrated an industry's jobs are in large, high-paying counties")
    )
  }, striped = TRUE, width = "100%")


  # ===========================================================================
  # TAB 2: REACTIVE DATA
  # ===========================================================================
  ts_window <- reactive({
    ts_wide |> filter(between(year, input$year_range[1], input$year_range[2]))
  })

  qcew_filtered <- reactive({            # five industries, minimum-employment filter
    qcew_clean |>
      filter(industry_code != "10", annual_avg_emplvl >= input$min_emp)
  })

  qcew_selected <- reactive({            # one industry for the map and KPI cards
    qcew_filtered() |> filter(industry_clean == input$selected_industry)
  })

  wage_summary <- reactive({ wage_summary_fn(qcew_filtered()) })

  # --- KPI cards (selected industry) ---
  output$kpi_total_emp <- renderValueBox({
    valueBox(comma(sum(qcew_selected()$annual_avg_emplvl)),
             paste("Workers:", input$selected_industry),
             icon = icon("users"), color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    d <- qcew_selected()
    val <- if (nrow(d) > 0) sum(d$total_annual_wages) / (52 * sum(d$annual_avg_emplvl)) else NA
    valueBox(ifelse(is.na(val), "N/A", dollar(val, accuracy = 1)),
             "Typical worker: employment-weighted weekly wage",
             icon = icon("money-bill"), color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    d <- qcew_selected()
    val <- if (nrow(d) > 0) median(d$annual_avg_wkly_wage) else NA
    valueBox(ifelse(is.na(val), "N/A", dollar(val, accuracy = 1)),
             "Typical county: median weekly wage",
             icon = icon("chart-bar"), color = "purple", width = NULL)
  })


  # ===========================================================================
  # Chart 1: Indexed line chart - wages vs. inflation
  # ===========================================================================
  output$chart_1 <- renderPlot({
    d <- ts_window() |>
      select(date,
             `Avg Hourly Earnings` = Avg_Hourly_Earnings_Private,
             `CPI: All Items`      = CPI_All_Items,
             `CPI: Shelter`        = CPI_Shelter,
             `CPI: Food`           = CPI_Food,
             `CPI: Energy`         = CPI_Energy) |>
      pivot_longer(-date, names_to = "series", values_to = "value") |>
      group_by(series) |>
      arrange(date, .by_group = TRUE) |>
      mutate(index = 100 * value / first(value)) |>   # first month of the window = 100
      ungroup()

    ggplot(d, aes(x = date, y = index, color = series)) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "grey60") +
      geom_line(linewidth = 0.9) +
      scale_color_manual(values = c(
        "Avg Hourly Earnings" = "#000000", "CPI: All Items" = "#0072B2",
        "CPI: Shelter" = "#D55E00", "CPI: Food" = "#009E73", "CPI: Energy" = "#E69F00"
      )) +
      labs(
        title    = "Are Wages Keeping Pace with Inflation?",
        subtitle = paste0("Jan ", input$year_range[1], " = 100; gap in Oct 2025 = CPI not published"),
        x = NULL, y = paste0("Index (Jan ", input$year_range[1], " = 100)"), color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (CES, CPI)"
      ) +
      theme_bls() +
      guides(color = guide_legend(nrow = 2))
  }, res = 96)


  # ===========================================================================
  # Chart 2: Calendar heatmap - real wage YoY %
  # ===========================================================================
  output$chart_2 <- renderPlot({
    d <- ts_window() |>
      filter(year >= 2016) |>                       # 2015 has no prior-year data
      select(year, month_label, Real_Wage_YoY)

    validate(need(nrow(d) > 0, "Select a window that includes 2016 or later (2015 has no YoY data)."))

    ggplot(d, aes(x = month_label, y = factor(year), fill = Real_Wage_YoY)) +
      geom_tile(color = "white", linewidth = 0.6) +
      geom_text(aes(label = ifelse(is.na(Real_Wage_YoY), "NA", sprintf("%.1f", Real_Wage_YoY))),
                size = 3) +
      scale_fill_gradient2(
        low = "#B2182B", mid = "white", high = "#2166AC", midpoint = 0,
        limits = c(-4, 4), oob = scales::squish, na.value = "grey85",
        name = "Real wage\nYoY %"
      ) +
      scale_y_discrete(limits = rev) +
      labs(
        title    = "When Did Workers Lose Purchasing Power?",
        subtitle = "YoY % change in real hourly earnings (red = prices outpaced wages)\nColor capped at +/-4%; grey = Oct 2025 CPI not published (shutdown)",
        x = NULL, y = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (CES, CPI)"
      ) +
      theme_bls() +
      theme(panel.grid = element_blank(), legend.position = "right")
  }, res = 96)


  # ===========================================================================
  # Chart 3: Grouped bar chart - annual average JOLTS turnover
  # ===========================================================================
  output$chart_3 <- renderPlot({
    d <- ts_window() |>
      group_by(year) |>
      summarise(
        Hires   = mean(JOLTS_Hires_k, na.rm = TRUE),
        Quits   = mean(JOLTS_Quits_k, na.rm = TRUE),
        Layoffs = mean(JOLTS_Layoffs_Discharges_k, na.rm = TRUE),
        .groups = "drop"
      ) |>
      pivot_longer(c(Hires, Quits, Layoffs), names_to = "turnover_type", values_to = "count_k") |>
      mutate(turnover_type = factor(turnover_type, levels = c("Hires", "Quits", "Layoffs")))

    ggplot(d, aes(x = factor(year), y = count_k / 1000, fill = turnover_type)) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = c("Hires" = "#3976C5", "Quits" = "#16998B", "Layoffs" = "#D97735")) +
      labs(
        title    = "U.S. Job Turnover by Year",
        subtitle = "Average monthly hires, quits, and layoffs & discharges",
        x = NULL, y = "Average monthly count (millions)", fill = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (JOLTS)"
      ) +
      theme_bls() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  }, res = 96)


  # ===========================================================================
  # Chart 4: Small multiples - monthly JOLTS turnover & quits-to-layoffs ratio
  # ===========================================================================
  output$chart_4 <- renderPlot({
    d <- ts_window() |>
      transmute(
        date,
        `Job Openings (millions)`         = JOLTS_Job_Openings_k / 1000,
        `Hires (millions)`                = JOLTS_Hires_k / 1000,
        `Quits (millions)`                = JOLTS_Quits_k / 1000,
        `Layoffs (millions)`              = JOLTS_Layoffs_Discharges_k / 1000,
        `Quits-to-Layoffs Ratio`          = quits_to_layoffs
      ) |>
      pivot_longer(-date, names_to = "metric", values_to = "value") |>
      mutate(metric = factor(metric, levels = unique(metric)))

    p <- ggplot(d, aes(x = date, y = value))
    if (input$year_range[1] <= 2020 && input$year_range[2] >= 2020) {
      p <- p + annotate("rect", xmin = as.Date("2020-01-01"), xmax = as.Date("2020-12-31"),
                        ymin = -Inf, ymax = Inf, fill = "grey85", alpha = 0.6)
    }
    p +
      geom_hline(data = tibble(metric = factor("Quits-to-Layoffs Ratio", levels = levels(d$metric)),
                               y = 1),
                 aes(yintercept = y), linetype = "dashed", color = "red") +
      geom_line(color = "#0072B2", linewidth = 0.8) +
      facet_wrap(~ metric, scales = "free_y", ncol = 3) +
      labs(
        title    = "How Tight Was the Labor Market?",
        subtitle = "Monthly JOLTS; grey = 2020 shock; red line = ratio of 1",
        x = NULL, y = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (JOLTS)"
      ) +
      theme_bls(base_size = 11)
  }, res = 96)


  # ===========================================================================
  # Chart 5: Violin + boxplot - county weekly wages by industry
  # ===========================================================================
  output$chart_5 <- renderPlot({
    d <- qcew_filtered()
    validate(need(nrow(d) > 0, "No counties match the selected employment filter."))

    d <- d |> mutate(industry_clean = fct_reorder(industry_clean, annual_avg_wkly_wage, .fun = median))
    w <- wage_summary() |> mutate(industry_clean = factor(industry_clean, levels = levels(d$industry_clean)))

    ggplot(d, aes(x = industry_clean, y = annual_avg_wkly_wage)) +
      geom_violin(fill = "#85B8D1", alpha = 0.7, color = NA) +
      geom_boxplot(width = 0.12, outlier.shape = NA) +
      geom_point(data = w, aes(y = weighted_avg), color = "red", size = 3.5, shape = 18) +
      scale_y_log10(labels = dollar_format(accuracy = 1)) +
      coord_flip() +
      labs(
        title    = "County Wage Distribution by Industry",
        subtitle = "Violin = county spread; red diamond = weighted average",
        x = NULL, y = "Average weekly wage (USD, log scale)",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls()
  }, res = 96)


  # ===========================================================================
  # Task 3 tables
  # ===========================================================================
  output$task3_table <- renderTable({
    wage_summary() |>
      transmute(
        Industry                     = industry_clean,
        Counties                     = comma(counties),
        `Typical County (Median)`    = dollar(unweighted_median, accuracy = 1),
        `Typical Worker (Weighted)`  = dollar(weighted_avg, accuracy = 1),
        `Gap (%)`                    = sprintf("%+.1f%%", gap_pct)
      )
  }, striped = TRUE, width = "100%")

  output$benchmark_table <- renderTable({
    benchmark_check |>
      transmute(
        Industry                   = industry_clean,
        `Our Weighted Wage`        = dollar(weighted_avg, accuracy = 1),
        `Official BLS US000 Wage`  = dollar(official_wage, accuracy = 1),
        `Difference (%)`           = ifelse(abs(wage_diff_pct) < 0.005, "0.00%",
                                            sprintf("%+.2f%%", wage_diff_pct)),
        `Employment Covered (%)`   = sprintf("%.1f%%", employment_cover)
      )
  }, striped = TRUE, width = "100%")


  # ===========================================================================
  # Chart 6: County choropleth map - weekly wages for one industry
  # ===========================================================================
  output$chart_6 <- renderPlot({
    d <- qcew_selected() |> select(fips = area_fips, annual_avg_wkly_wage)
    validate(need(nrow(d) > 0, "No counties match the selected filters."))

    plot_usmap(regions = "counties", data = d, values = "annual_avg_wkly_wage",
               color = "white", linewidth = 0.05) +
      scale_fill_viridis_c(option = "viridis", trans = "log10",
                           labels = dollar_format(accuracy = 1), na.value = "grey90",
                           name = "Weekly wage\n(log scale)") +
      labs(
        title    = "Where Are the High-Wage Counties?",
        subtitle = paste(input$selected_industry, "- 2024 average weekly wage"),
        caption  = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme(legend.position = "right", plot.title = element_text(face = "bold", size = 13.5))
  }, res = 96)

  output$map_insight <- renderText({
    d <- qcew_selected()
    validate(need(nrow(d) > 0, "No county wage observations match these filters."))
    top    <- d |> slice_max(annual_avg_wkly_wage, n = 1, with_ties = FALSE)
    region <- d |> group_by(region) |>
      summarise(median_wage = median(annual_avg_wkly_wage), .groups = "drop") |>
      arrange(desc(median_wage))
    paste0(
      "The current selection covers ", comma(n_distinct(d$area_fips)), " counties. ",
      region$region[1], " has the highest median county weekly wage (",
      dollar(region$median_wage[1], accuracy = 1), "), and ", region$region[nrow(region)],
      " the lowest (", dollar(region$median_wage[nrow(region)], accuracy = 1), "). ",
      "The top-paying county is FIPS ", top$area_fips, " (", top$state_abbr, ") at ",
      dollar(top$annual_avg_wkly_wage, accuracy = 1), " per week."
    )
  })


  # ===========================================================================
  # TAB 3A: HYPOTHESIS TEST OUTPUT (test itself was run at the top, STEP 2)
  # ===========================================================================
  output$hypothesis_test_table <- renderTable({
    tibble(
      Test        = "Welch two-sample t-test",
      Comparison  = "Real hourly wage: 2021-2025 vs. 2015-2019 (2020 excluded)",
      `Sample Size` = paste0("n = ", ttest_n$n[ttest_n$era == "2021-2025"], " vs. ",
                             ttest_n$n[ttest_n$era == "2015-2019"], " months"),
      `Group Means` = paste0(dollar(wage_ttest_tidy$estimate1), " vs. ", dollar(wage_ttest_tidy$estimate2)),
      Difference  = paste0(dollar(wage_ttest_tidy$estimate), " (95% CI ",
                           dollar(wage_ttest_tidy$conf.low), " to ", dollar(wage_ttest_tidy$conf.high), ")"),
      `t (df)`    = sprintf("%.2f (%.1f)", wage_ttest_tidy$statistic, wage_ttest_tidy$parameter),
      `p-value`   = format.pval(wage_ttest_tidy$p.value, digits = 3, eps = 0.001),
      `Decision (alpha = 0.05)` = ifelse(wage_ttest_tidy$p.value < 0.05, "Reject H0", "Fail to reject H0")
    )
  }, striped = TRUE, width = "100%")

  output$ttest_conclusion <- renderText({
    paste0(
      "After adjusting for inflation (Dec 2025 dollars), average private-sector hourly pay was ",
      dollar(wage_ttest_tidy$estimate), " higher in 2021-2025 (", dollar(wage_ttest_tidy$estimate1),
      ") than in 2015-2019 (", dollar(wage_ttest_tidy$estimate2), "), about ",
      round(100 * wage_ttest_tidy$estimate / wage_ttest_tidy$estimate2, 1),
      "% more purchasing power. The gap is far too large to be explained by random chance ",
      "(p < 0.001). Despite the 2021-2022 inflation squeeze, workers were better off on average ",
      "after the pandemic."
    )
  })


  # ===========================================================================
  # TAB 3B (LAST): LINEAR REGRESSION - fit ONCE per session, outside reactive()
  # ===========================================================================
  model_df <- qcew_clean |>
    filter(industry_code != "10", annual_avg_estabs > 0, is.finite(workers_per_estab)) |>
    mutate(industry_clean = factor(industry_clean))

  wage_lm <- lm(log(annual_avg_wkly_wage) ~ log(annual_avg_estabs) + workers_per_estab + industry_clean,
                data = model_df)

  wage_lm_glance <- broom::glance(wage_lm)
  wage_lm_tidy   <- broom::tidy(wage_lm)
  wage_lm_aug    <- broom::augment(wage_lm, data = model_df)
  b              <- coef(wage_lm)

  output$lm_equation <- renderUI({
    eq <- sprintf(
      "log(Weekly Wage) = %.3f + %.3f log(Establishments) + %.4f Workers per Estab + %.3f Healthcare + %.3f Info Tech + %.3f Manufacturing + %.3f Retail",
      b[1], b[2], b[3],
      b["industry_cleanHealthcare Social Assistance"], b["industry_cleanInformation Tech Media"],
      b["industry_cleanManufacturing"], b["industry_cleanRetail Trade"]
    )
    p(tags$b("Fitted equation: "), tags$code(eq), style = "font-size: 12.5px;")
  })

  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f", wage_lm_glance$adj.r.squared), "Adjusted R² (share of wage variation explained)",
             icon = icon("bullseye"), color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(wage_lm_glance$nobs), "Model sample size (county x industry rows)",
             icon = icon("database"), color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(comma(round(wage_lm_glance$statistic)),
             paste0("F-statistic (p ", format.pval(wage_lm_glance$p.value, eps = 0.001), ")"),
             icon = icon("check-circle"), color = "green", width = NULL)
  })

  output$lm_coef_table <- renderTable({
    meaning <- c(
      "(Intercept)"                                 = "Baseline log wage (Accommodation, 1 establishment); not meaningful on its own",
      "log(annual_avg_estabs)"                      = sprintf("Doubling establishments -> weekly wage about %.1f%% higher", 100 * (2^b[2] - 1)),
      "workers_per_estab"                           = sprintf("+10 workers per establishment -> wage about %.1f%% higher", 100 * (exp(10 * b[3]) - 1)),
      "industry_cleanHealthcare Social Assistance" = "Healthcare pays %s more than Accommodation (same size & market)",
      "industry_cleanInformation Tech Media"       = "Info Tech pays %s more than Accommodation (same size & market)",
      "industry_cleanManufacturing"                = "Manufacturing pays %s more than Accommodation (same size & market)",
      "industry_cleanRetail Trade"                 = "Retail pays %s more than Accommodation (same size & market)"
    )
    wage_lm_tidy |>
      mutate(
        Meaning = meaning[term],
        Meaning = str_replace(Meaning, fixed("%s"),                 # fill in % premium for industries
                              sprintf("%.0f%%", 100 * (exp(estimate) - 1)))
      ) |>
      transmute(
        Term        = term,
        Estimate    = sprintf("%.4f", estimate),
        `Std. Error` = sprintf("%.4f", std.error),
        `t`         = sprintf("%.1f", statistic),
        `p-value`   = format.pval(p.value, digits = 3, eps = 0.001),
        `Plain-English Meaning` = Meaning
      )
  }, striped = TRUE, width = "100%")

  output$lm_trend_plot <- renderPlot({
    ggplot(model_df, aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(alpha = 0.12, size = 0.7) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 1) +
      scale_x_log10(labels = comma_format()) +
      scale_y_log10(labels = dollar_format(accuracy = 1)) +
      labs(
        title    = "Bigger Local Markets Pay More",
        subtitle = "County x industry (log-log); lines = linear fit per industry",
        x = "Establishments (log scale)", y = "Weekly wage (log scale)", color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls(base_size = 11) +
      guides(color = guide_legend(nrow = 2, override.aes = list(alpha = 1, fill = NA)))
  }, res = 96)

  output$lm_resid_plot <- renderPlot({
    ggplot(wage_lm_aug, aes(x = .fitted, y = .resid)) +
      geom_point(alpha = 0.12, size = 0.7, color = "#0072B2") +
      geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "black", linewidth = 0.8) +
      labs(
        title    = "Residuals vs. Fitted Values",
        subtitle = "Should scatter randomly around 0; black = loess trend",
        x = "Fitted log(weekly wage)", y = "Residual (log scale)",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls(base_size = 11)
  }, res = 96)

  # --- Live prediction: only predict() is reactive ---
  pred_ci <- reactive({
    validate(need(is.numeric(input$pred_estabs) && !is.na(input$pred_estabs) && input$pred_estabs >= 1,
                  "Enter at least 1 establishment."))
    new_row <- tibble(
      industry_clean    = factor(input$pred_industry, levels = levels(model_df$industry_clean)),
      annual_avg_estabs = input$pred_estabs,
      workers_per_estab = input$pred_wpe
    )
    exp(predict(wage_lm, newdata = new_row, interval = "confidence"))   # back-transform to dollars
  })

  output$pred_table <- renderTable({
    ci    <- pred_ci()
    bench <- benchmark_check |> filter(industry_clean == input$pred_industry)
    tibble(
      Metric = c("Predicted weekly wage", "95% confidence interval",
                 "Industry county median (typical county)", "Industry weighted average (typical worker)",
                 "Prediction vs. county median"),
      Value  = c(dollar(ci[1, "fit"], accuracy = 1),
                 paste(dollar(ci[1, "lwr"], accuracy = 1), "to", dollar(ci[1, "upr"], accuracy = 1)),
                 dollar(bench$unweighted_median, accuracy = 1),
                 dollar(bench$weighted_avg, accuracy = 1),
                 sprintf("%+.1f%%", 100 * (ci[1, "fit"] / bench$unweighted_median - 1)))
    )
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    ci <- pred_ci()
    d  <- model_df |> filter(industry_clean == input$pred_industry)
    ggplot(d, aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 40, fill = "#85B8D1", color = "white") +
      annotate("rect", xmin = ci[1, "lwr"], xmax = ci[1, "upr"], ymin = -Inf, ymax = Inf,
               fill = "red", alpha = 0.15) +
      geom_vline(xintercept = ci[1, "fit"], color = "red", linewidth = 1) +
      geom_vline(xintercept = median(d$annual_avg_wkly_wage), color = "black", linetype = "dashed") +
      scale_x_log10(labels = dollar_format(accuracy = 1)) +
      labs(
        title    = "Where Does the Prediction Fall?",
        subtitle = "Red = prediction (band = 95% CI); dashed = county median",
        x = "Weekly wage (log scale)", y = "Number of counties",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls(base_size = 11)
  }, res = 96)
}


# ==============================================================================
# 5. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
