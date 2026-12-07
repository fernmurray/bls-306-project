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
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
oews_msa <- read_csv(
  "data/bls_oews_msa.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)


# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------

# auditing

# QCEW data cleaning
# Remove non-county rows and territories
qcew_clean <- qcew_raw |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  filter(!str_ends(area_fips, "000"),
         !str_ends(area_fips, "999"),
         state_fips <= "56") |>
  left_join(state_lookup, by = "state_fips") |>
  distinct() |>
  
  # Remove invalid employment and wage values
  filter(!is.na(annual_avg_emplvl),
         annual_avg_emplvl > 0,
         !is.na(avg_annual_pay),
         avg_annual_pay > 0)

#OEWS data cleaning
# Filter to detailed cross-industry occupations
oews_clean <- oews_msa |>
  filter(o_group == "detailed",
         i_group == "cross-industry") |>
  distinct() |>
  
  # Clean annual wages
  filter(!is.na(a_median), a_median > 0) |>
  
  # Clean employment
  filter(!is.na(tot_emp), tot_emp > 0) |>
  
  # Clean local job mix
  filter(!is.na(jobs_1000), jobs_1000 > 0) |>
  
  # Clean occupational specialization
  filter(!is.na(loc_quotient), loc_quotient > 0)

# FEATURE ENGINEERING

# Calculate geographic wage premiums
oews_clean <- oews_clean |>
  group_by(occ_code) |>
  mutate(
    avg_metro_wage = mean(a_median),
    wage_premium = 100 * (a_median / avg_metro_wage - 1)
  ) |>
  ungroup() |>
  
  # Convert local employment concentration to a percentage
  mutate(job_percentage = jobs_1000 / 10)
# Select metropolitan areas
oews_selected <- oews_clean |>
  filter(area %in% c("14460", "19820", "29820",
                     "41940", "47900")) |>
  mutate(
    metro = case_when(
      area == "14460" ~ "Boston",
      area == "19820" ~ "Detroit",
      area == "29820" ~ "Las Vegas",
      area == "41940" ~ "San Jose",
      area == "47900" ~ "Washington"
    )
  )

# Select corresponding central counties
qcew_selected <- qcew_clean |>
  filter(area_fips %in% c("25025", "26163", "32003",
                          "06085", "11001")) |>
  mutate(
    metro = case_when(
      area_fips == "25025" ~ "Boston",
      area_fips == "26163" ~ "Detroit",
      area_fips == "32003" ~ "Las Vegas",
      area_fips == "06085" ~ "San Jose",
      area_fips == "11001" ~ "Washington"
    )
  )
# ADDITIONAL DATA AUDIT


# # Check county coverage by industry
# print(
#   qcew_clean |>
#     filter(own_code == 5) |>
#     group_by(industry_label) |>
#     summarise(counties = n_distinct(area_fips))
# )
# 
# # Inspect extreme location quotients
# print(
#   oews_selected |>
#     arrange(desc(loc_quotient)) |>
#     select(metro, occ_title, tot_emp, loc_quotient) |>
#     head(10)
# )
# 
# # Test minimum employment cutoffs
# # No additional employment cutoff
# print(
#   oews_selected |>
#     summarise(
#       observations = n(),
#       max_lq = max(loc_quotient),
#       median_lq = median(loc_quotient)
#     )
# )
# 
# # Minimum 500 employees
# print(
#   oews_selected |>
#     filter(tot_emp >= 500) |>
#     summarise(
#       observations = n(),
#       max_lq = max(loc_quotient),
#       median_lq = median(loc_quotient)
#     )
# )
# 
# # Minimum 1000 employees
# print(
#   oews_selected |>
#     filter(tot_emp >= 1000) |>
#     summarise(
#       observations = n(),
#       max_lq = max(loc_quotient),
#       median_lq = median(loc_quotient)
#     )
# )
# 
# # Check employment cutoff effects by metro
# print(
#   oews_selected |>
#     group_by(metro) |>
#     summarise(
#       total = n(),
#       retained_500 = sum(tot_emp >= 500),
#       retained_1000 = sum(tot_emp >= 1000),
#       pct_retained_500 = mean(tot_emp >= 500) * 100
#     )
# )
# # Inspect county wage outliers
# print(
#   qcew_clean |>
#     arrange(desc(annual_avg_wkly_wage)) |>
#     select(area_fips, industry_label,
#            annual_avg_emplvl, annual_avg_wkly_wage) |>
#     head(10)
# )

# Clean industry display labels
qcew_selected <- qcew_selected |>
  mutate(
    industry_clean = str_replace_all(industry_label, "_", " "),
    qtr = as.character(qtr)
  )


# Calculate total employment in each county
county_totals <- qcew_selected |>
  filter(industry_code == "10",
         own_code == 0,
         agglvl_code == 70) |>
  select(area_fips, year,
         total_employment = annual_avg_emplvl)

# Calculate local industry mix
qcew_selected <- qcew_selected |>
  filter(own_code == 5, agglvl_code == 74) |>
  left_join(county_totals, by = c("area_fips", "year")) |>
  filter(total_employment > 0) |>
  mutate(
    industry_percentage = 100 * annual_avg_emplvl /
      total_employment
  )


# ---- DATA AUDIT (computed once at startup; displayed on Tab 1) ----------------
# OEWS: missing values and rows removed by the o_group / i_group filters
audit_oews <- list(
  raw_rows     = nrow(oews_msa),
  miss_wage    = sum(is.na(oews_msa$a_median)),
  miss_emp     = sum(is.na(oews_msa$tot_emp)),
  miss_lq      = sum(is.na(oews_msa$loc_quotient)),
  non_detailed = sum(!(oews_msa$o_group %in% "detailed")),
  non_cross    = sum(oews_msa$o_group %in% "detailed" & !(oews_msa$i_group %in% "cross-industry")),
  clean_rows   = nrow(oews_clean),
  metro_rows   = nrow(oews_selected)
)

# QCEW: non-county rows (ending 000/999), territories (state FIPS > "56"), invalid values
qcew_noncounty <- str_ends(qcew_raw$area_fips, "000") | str_ends(qcew_raw$area_fips, "999")
qcew_territory <- !qcew_noncounty & str_sub(qcew_raw$area_fips, 1, 2) > "56"
audit_qcew <- list(
  raw_rows   = nrow(qcew_raw),
  non_county = sum(qcew_noncounty),
  territory  = sum(qcew_territory),
  invalid    = sum(!qcew_noncounty & !qcew_territory) - nrow(qcew_clean),
  clean_rows = nrow(qcew_clean),
  counties   = n_distinct(qcew_clean$area_fips),
  county_rows = nrow(qcew_selected)
)

# County coverage by industry (private sector): shows disclosure suppression
county_coverage <- qcew_clean |>
  filter(own_code == 5) |>
  group_by(industry_label) |>
  summarise(Counties = n_distinct(area_fips), .groups = "drop") |>
  mutate(Industry = str_replace_all(industry_label, "_", " ")) |>
  select(Industry, Counties)

# Employment-cutoff test on the five selected metros
cutoff_summary <- tibble(floor = c(0, 500, 1000)) |>
  mutate(
    `Employment floor` = ifelse(floor == 0, "None", paste0("tot_emp >= ", comma(floor))),
    `Rows kept`  = map_int(floor, ~ sum(oews_selected$tot_emp >= .x)),
    `% kept`     = round(100 * `Rows kept` / nrow(oews_selected), 1),
    `Max LQ`     = map_dbl(floor, ~ max(oews_selected$loc_quotient[oews_selected$tot_emp >= .x])),
    `Median LQ`  = map_dbl(floor, ~ median(oews_selected$loc_quotient[oews_selected$tot_emp >= .x]))
  ) |>
  select(-floor)

cutoff_by_metro <- oews_selected |>
  group_by(Metro = metro) |>
  summarise(
    Occupations = n(),
    `% kept at 500`   = round(100 * mean(tot_emp >= 500), 1),
    `% kept at 1,000` = round(100 * mean(tot_emp >= 1000), 1),
    .groups = "drop"
  )

# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
# Metropolitan area dropdown choices
filter_choices <- sort(unique(oews_selected$metro))

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------

# Test whether wage premiums differ across metropolitan areas
my_test <- aov(wage_premium ~ occ_code + metro,
               data = oews_selected)

my_test_summary <- broom::tidy(my_test)

# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "BLS Final Project", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),
    
    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", 
                    "Metropolitan Area",
                    choices = c("All", filter_choices)),
        
        sliderInput("min_emp", 
                    "Minimum Occupational Employment",
                    min = 0, max = 5000, value = 0, step = 50),
        
        selectInput("selected_region",
                    "U.S. Region (Chart 1 & Task 3)",
                    choices = c("All", sort(unique(state_lookup$region)))),
        
        checkboxGroupInput("chart6_metros",
                           "Counties in Chart 6",
                           choices = filter_choices,
                           selected = filter_choices),
        
        p("Metro and employment filters apply to Charts 2, 4, and 5 (Chart 3 uses only the employment filter). 
          The region filter applies to Chart 1 and the Task 3 table and KPIs.",
          style = "font-size: 11.5px; color: #64748b;")
      )
    ),
    
    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Review the ANOVA result, the regression model and its diagnostics, then test live predictions of wage premium by metro and location quotient.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),
    
    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),
  
  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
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
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Geographic Divides in the U.S. Labor Market", style = "margin-top: 0; font-weight: 600;"),
            p("This project examines the Geographic Divide: how occupational wages, occupational specialization, and industry employment differ across five U.S. metropolitan areas 
              (Boston, Detroit, Las Vegas, San Jose, and Washington, DC). It uses two BLS datasets: OEWS (metro-level occupational wages and employment) and QCEW (county-level industry employment and wages).
              Note that OEWS covers whole metropolitan areas while QCEW covers counties, so the central county of each metro is used for the industry comparison. The industry comparison focuses on 
              Retail Trade, Information, Tech and Media, and Healthcare and Social Assistance.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("How do wages for the same occupations vary between different metropolitan areas?"),
              tags$li("How does occupational specialization differ across metropolitan areas?"),
              tags$li("How does industry employment concentration differ across geographic areas?")
            )
          )
        ),
        
        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            p("Both datasets were checked for missing values, duplicates, data types, and geographic coverage. Non-county rows, 
              territories, and invalid values were removed from QCEW. ORows with missing median wages, employment, or location quotients were removed.
              Some missing values result from suppression or top-coding, meaning that certain occupations, including some of the highest-paid occupations,
              may be underrepresented. Employment cutoffs of 500 and 1,000 were tested (see the table below) but not applied by default; 
              use the minimum-employment slider on the charts tab to apply one."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("avg_metro_wage: Average median wage across available metros for each occupation.
              wage_premium: Percentage above or below the occupational wage benchmark.
              job_percentage: Percentage of metropolitan employment within an occupation.
              industry_percentage: Percentage of total county employment within a private-sector industry."),
            tableOutput("features_table")
          )
        ),
        
        fluidRow(
          box(
            title = "County Coverage by Industry (QCEW suppression check)",
            status = "warning", solidHeader = TRUE, width = 6,
            p("Number of counties reporting each private-sector industry after cleaning. Fewer counties means more county-level disclosure suppression.",
              style = "color: #4a5568;"),
            tableOutput("coverage_table")
          ),
          box(
            title = "Employment Cutoff Test (OEWS, five selected metros)",
            status = "warning", solidHeader = TRUE, width = 6,
            p("Effect of a minimum occupational employment floor on retained rows and location quotients.",
              style = "color: #4a5568;"),
            tableOutput("cutoff_table"),
            tableOutput("cutoff_metro_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        
        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3): Typical County vs. Typical Worker, Weekly Wages by Industry",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), "The calculated employment-weighted average weekly wages were compared with the official
            2024 BLS national (US000) figures for each private-sector industry. Healthcare matched at $1,250, Information, 
            Tech and Media was $3,394 compared to $3,355, and Retail Trade was $799 compared to $809. All three calculated 
            values were within 1.25% of the official figures.
            Small discrepancies may result from disclosure suppression and differences in geographic coverage."
              , style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),
        
        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Distribution of Occupational Wage Premiums",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "Most occupations have wages close to or slightly above their occupational wage benchmark. However, 
            the distribution is right-skewed, meaning some occupations earn substantially more than their benchmark, 
              while relatively few earn substantially less. This suggests that geographic wage advantages are not equally distributed across occupations.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: Geographic Wage Gaps",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 500),
            p(tags$b("Insight: "), "Annual median wages for the same occupation can vary substantially across metropolitan areas. Training and development managers have the 
            largest wage gap, ranging from approximately $78,000 to $232,000. Registered nurses and several other management occupations also experience large wage differences. 
            This suggests that geographic location plays an important role in earnings, 
              even among workers in the same occupation. However, these differences do not account for local costs of living.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Occupational Specialization",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 500),
            p(tags$b("Insight: "), "Occupational specialization varies considerably across metropolitan areas. Political scientists in Washington have the highest location quotient of 32.5,
              meaning they are 32.5 times as concentrated in Washington as they are nationally. Las Vegas specializes heavily in gambling-related occupations, while Boston specializes in 
              biochemistry and San Jose in computer hardware engineering. These patterns reflect the different industries and economic activities that characterize each metropolitan area.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: Specialization vs. Relative Pay",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "Higher occupational specialization does not necessarily correspond to higher wages. Some occupations with high location quotients earn close to or below their 
              wage benchmark, while some less specialized occupations earn substantially above it. San Jose and Washington appear to have more occupations with high wage premiums compared to 
              Detroit and Las Vegas. Overall, the plot suggests that occupational specialization alone does not explain geographic wage differences.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Industry Employment Concentration",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "Healthcare and social assistance accounts for the largest share of employment among the three selected industries in all five counties, with Boston having the 
              highest percentage at 21.5%. San Jose has the highest concentration of information, technology, and media employment at 8.3%, while Las Vegas has the highest retail employment 
              share at 9.7%. These differences highlight how local economies rely on different industries. However, these percentages represent the selected central counties rather than the 
              entire metropolitan areas.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (Two-Way ANOVA)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("Question: after accounting for which occupation is being measured, do average wage premiums (percent above or below the occupational wage benchmark) differ across the five metropolitan areas? The table below states the hypotheses, the test result, and what it means.",
              style = "color: #4a5568;"),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p(tags$b("Outcome: "), "wage_premium, the percent by which an occupation's median annual wage in a metro is above or below its occupational wage benchmark. ",
              tags$b("Predictors: "), "location_quotient (how specialized the metro is in that occupation; 1 = U.S. average) and metro (Boston is the baseline). ",
              tags$b("Why lm(): "), "the outcome is a continuous measure with several thousand occupation-metro observations, and the question is how much of relative pay is associated with specialization after allowing each metro to have its own overall pay level. A straight-line relationship with LQ is a reasonable first model to test.",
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
        
        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            # TODO: Replace these controls with the exact predictors in your lm()
            selectInput("pred_metro", "Metropolitan Area",
                        choices = filter_choices),
            sliderInput("pred_lq", "Location Quotient",
                        min = 0.1, max = 32.5,
                        value = 1, step = 0.1)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            uiOutput("lm_trend_note")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "The residuals are generally centered around zero with no clear curved pattern, suggesting that a linear model is reasonable. 
              However, the spread of residuals increases at higher fitted values, suggesting a violation of the constant variance assumption. Several large outliers
              indicate that the model predicts some occupations poorly. Omitted variables, such as cost of living, education, experience, and occupation-specific 
              characteristics, may explain some of the remaining variation.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(audit_oews$clean_rows), "Clean OEWS Rows (metro x occupation)",
             color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(audit_qcew$clean_rows), "Clean QCEW Rows (county x industry)",
             color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(paste(n_distinct(oews_selected$metro), "Metros"),
             "Boston, Detroit, Las Vegas, San Jose, Washington DC",
             color = "purple", width = NULL)
  })
  
  output$audit_table <- renderTable({
    tibble(
      `Audit Check` = c("OEWS missing values (raw file)",
                        "OEWS rows removed by filters",
                        "QCEW rows removed",
                        "Final dataset sizes"),
      Result = c(
        paste0(comma(audit_oews$miss_wage), " missing median wages, ",
               comma(audit_oews$miss_emp), " missing employment values, and ",
               comma(audit_oews$miss_lq), " missing location quotients (of ",
               comma(audit_oews$raw_rows), " rows)."),
        paste0(comma(audit_oews$non_detailed), " non-detailed occupation rows and ",
               comma(audit_oews$non_cross), " detailed rows that were not cross-industry, plus rows with missing wage, employment, or LQ."),
        paste0(comma(audit_qcew$non_county), " non-county rows (ending 000/999), ",
               comma(audit_qcew$territory), " territory rows (FIPS > 56), and ",
               comma(audit_qcew$invalid), " rows with invalid values or duplicates."),
        paste0("OEWS: ", comma(audit_oews$raw_rows), " to ", comma(audit_oews$clean_rows),
               " cleaned rows (", comma(audit_oews$metro_rows), " in the five selected metros). ",
               "QCEW: ", comma(audit_qcew$raw_rows), " to ", comma(audit_qcew$clean_rows),
               " cleaned rows across ", comma(audit_qcew$counties), " counties (",
               audit_qcew$county_rows, " county-industry rows for the five central counties).")
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$coverage_table <- renderTable(county_coverage, striped = TRUE, width = "100%")
  output$cutoff_table <- renderTable(cutoff_summary, striped = TRUE, width = "100%")
  output$cutoff_metro_table <- renderTable(cutoff_by_metro, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    # TODO (Task 2): List the derived features you engineered and what each measures
    tibble(
      Feature = c("avg_metro_wage",
                  "wage_premium",
                  "job_percentage",
                  "industry_percentage"),
      Meaning = c(
        "Average occupational median wage across metros.",
        "Percent difference from the occupational wage benchmark.",
        "Percent of metro jobs in an occupation.",
        "Percent of county jobs in a private-sector industry."
      )
    )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  filtered_data <- reactive({
    data <- oews_selected |>
      filter(tot_emp >= input$min_emp)
    
    if (input$selected_industry != "All") {
      data <- data |>
        filter(metro == input$selected_industry)
    }
    
    data
  })
  
  # Shared Task 3 data (three private-sector industries; filtered by the region control)
  task3_data <- reactive({
    data <- qcew_clean |>
      filter(industry_label != "Total_All_Industries")
    
    if (input$selected_region != "All") {
      data <- data |>
        filter(region == input$selected_region)
    }
    
    data
  })
  
  output$kpi_total_emp <- renderValueBox({
    valueBox(
      comma(sum(task3_data()$annual_avg_emplvl)),
      "Employment in the 3 Selected Industries",
      color = "light-blue", width = NULL
    )
  })
  output$kpi_weighted_avg <- renderValueBox({
    data <- task3_data()
    valueBox(
      dollar(sum(data$total_annual_wages) /
               (52 * sum(data$annual_avg_emplvl))),
      "Weighted Average Weekly Wage (Typical Worker)",
      color = "teal", width = NULL
    )
  })
  output$kpi_unweighted_med <- renderValueBox({
    valueBox(
      dollar(median(task3_data()$annual_avg_wkly_wage)),
      "Unweighted Median Weekly Wage (Typical County)",
      color = "purple", width = NULL
    )
  })
  
  output$task3_table <- renderTable({
    weighted_summary <- task3_data() |>
      group_by(industry_label) |>
      summarise(
        unweighted_median = median(annual_avg_wkly_wage),
        weighted_avg = sum(total_annual_wages) /
          (52 * sum(annual_avg_emplvl)),
        .groups = "drop"
      )
    tibble(
      Group = str_replace_all(weighted_summary$industry_label, "_", " "),
      `Unweighted Median` = dollar(weighted_summary$unweighted_median),
      `Weighted Average`  = dollar(weighted_summary$weighted_avg),
      `Gap (%)`           = paste0(round(100 * (weighted_summary$weighted_avg -
                                                  weighted_summary$unweighted_median) /
                                           weighted_summary$unweighted_median, 1), "%")
    )
  }, striped = TRUE, width = "100%")
  
  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$chart_1 <- renderPlot({
    wage_data <- task3_data()
    
    weighted_summary <- wage_data |>
      group_by(industry_label) |>
      summarise(
        weighted_avg = sum(total_annual_wages) /
          (52 * sum(annual_avg_emplvl)),
        .groups = "drop"
      )
    
    ggplot(wage_data, aes(x = industry_label,
                          y = annual_avg_wkly_wage)) +
      geom_boxplot(outlier.size = 1, outlier.alpha = 0.3) +
      geom_point(data = weighted_summary,
                 aes(y = weighted_avg),
                 color = "red", size = 3) +
      scale_y_continuous(labels = dollar) +
      scale_x_discrete(labels = c(
        "Healthcare_Social_Assistance" = "Healthcare\n& Social Assistance",
        "Information_Tech_Media" = "Information,\nTech & Media",
        "Retail_Trade" = "Retail Trade"
      )) +
      labs(
        title = "Typical County vs. Typical Worker",
        subtitle = "Boxes show county weekly wages (median line); red points show employment-weighted averages",
        x = "Industry",
        y = "Average Weekly Wage ($ per week)",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, county level)"
      ) +
      theme_bls()
  }, res = 96)
  output$chart_2 <- renderPlot({
    ggplot(filtered_data(), aes(x = wage_premium)) +
      geom_histogram(aes(y = after_stat(density)),
                     bins = 30,
                     fill = "lightblue",
                     color = "white") +
      geom_density(color = "darkblue", linewidth = 1) +
      geom_vline(xintercept = 0, linetype = "dashed") +
      labs(
        title = "Distribution of Occupational Wage Premiums",
        subtitle = "Relative pay compared to the occupational wage benchmark",
        x = "Wage Premium (%)",
        y = "Density",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls()
  }, res = 96)
  output$chart_3 <- renderPlot({
    wage_ranges <- oews_selected |>
      filter(tot_emp >= input$min_emp) |>
      group_by(occ_code, occ_title) |>
      filter(n_distinct(metro) == 5) |>
      summarise(
        min_wage = min(a_median),
        max_wage = max(a_median),
        wage_gap = max_wage - min_wage,
        .groups = "drop"
      ) |>
      slice_max(wage_gap, n = 10, with_ties = FALSE)
    
    ggplot(wage_ranges,
           aes(y = reorder(occ_title, wage_gap))) +
      geom_segment(aes(x = min_wage, xend = max_wage,
                       yend = occ_title),
                   color = "gray", linewidth = 1) +
      geom_point(aes(x = min_wage, color = "Lowest"),
                 size = 3) +
      geom_point(aes(x = max_wage, color = "Highest"),
                 size = 3) +
      scale_x_continuous(labels = dollar) +
      scale_y_discrete(labels = function(x)
        str_wrap(x, width = 25)) +
      labs(
        title = "Geographic Wage Gaps",
        subtitle = "10 occupations with the largest wage differences",
        x = "Annual Median Wage ($)",
        y = "Occupation",
        color = "Metro Wage",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls()
  }, res = 96)
  output$chart_4 <- renderPlot({
    top_occupations <- filtered_data() |>
      slice_max(loc_quotient, n = 10, with_ties = FALSE) |>
      mutate(occupation_metro = paste(occ_title, metro, sep = " - "))
    
    ggplot(top_occupations,
           aes(x = reorder(occupation_metro, loc_quotient),
               y = loc_quotient, fill = metro)) +
      geom_col() +
      geom_hline(yintercept = 1, linetype = "dashed") +
      coord_flip() +
      scale_x_discrete(labels = function(x)
        str_wrap(x, width = 25)) +
      labs(
        title = "Most Specialized Occupations",
        subtitle = "Top 10 occupation-metro pairs by location quotient",
        x = "Occupation and Metro",
        y = "Location Quotient",
        fill = "Metro",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls()
  }, res = 96)
  output$chart_5 <- renderPlot({
    ggplot(filtered_data(),
           aes(x = loc_quotient, y = wage_premium,
               size = tot_emp, color = metro)) +
      geom_point(alpha = 0.5) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_vline(xintercept = 1, linetype = "dashed") +
      labs(
        title = "Specialization vs. Relative Pay",
        subtitle = "Bubble size represents occupational employment",
        x = "Location Quotient",
        y = "Wage Premium (%)",
        size = "Employment",
        color = "Metro",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls()
  }, res = 96)
  output$chart_6 <- renderPlot({
    req(input$chart6_metros)
    
    ggplot(qcew_selected |>
             filter(metro %in% input$chart6_metros),
           aes(x = metro, y = industry_clean,
               fill = industry_percentage)) +
      geom_tile(color = "white") +
      geom_text(aes(label = paste0(
        round(industry_percentage, 1), "%")),
        color = "black", size = 4) +
      scale_fill_gradient(low = "white", high = "steelblue") +
      scale_y_discrete(labels = function(x)
        str_wrap(x, width = 25)) +
      labs(
        title = "Industry Employment Concentration",
        subtitle = "Private-sector industry shares across selected central counties",
        x = "Metropolitan Area (Central County)",
        y = "Industry",
        fill = "Employment (%)",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls()
  }, res = 96)
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    metro_test <- my_test_summary |>
      filter(term == "metro")
    
    n_test    <- length(residuals(my_test))
    df_resid  <- df.residual(my_test)
    p_text    <- ifelse(metro_test$p.value < 0.001, "< 0.001",
                        paste("=", round(metro_test$p.value, 3)))
    reject    <- metro_test$p.value < 0.05
    
    metro_means <- oews_selected |>
      group_by(metro) |>
      summarise(avg_premium = mean(wage_premium), .groups = "drop") |>
      arrange(desc(avg_premium))
    
    tibble(
      Test = "Two-way (additive) ANOVA: wage_premium ~ occ_code + metro",
      `Groups & Sample Size` = paste0("5 metropolitan areas (", paste(metro_means$metro, collapse = ", "),
                                      "); N = ", comma(n_test), " occupation-metro observations."),
      `H0 vs. H1` = "Null hypothesis: After accounting for occupation differences, average wage premiums are equal across all 5 metropolitan areas. Alternative hypothesis: After accounting for occupation differences, average wage premium differs between at least two metropolitan areas.",
      `Statistic & p-value` = paste0("F(", metro_test$df, ", ", df_resid, ") = ",
                                     round(metro_test$statistic, 1), "; p ", p_text),
      `Decision (alpha = 0.05)` = ifelse(reject, "Reject H0", "Fail to reject H0"),
      `Average Premium by Metro` = paste0(metro_means$metro, " (", round(metro_means$avg_premium, 1), "%)",
                                          collapse = ", "),
      `Plain-English Conclusion` = paste0(
        ifelse(reject,
               "There is statistically significant evidence that average wage premiums differ across the five metropolitan areas after accounting for occupation. ",
               "There is not enough evidence that average wage premiums differ across the five metropolitan areas after accounting for occupation. "),
        "With this many observations even small differences can be significant, so look at the size of the gaps in the row above. ",
        "The test shows that metros differ, not why (for example cost of living or industry mix). ",
        "Occupations repeat across metros and premiums are right-skewed with uneven spread, so treat the p-value as approximate."
      )
    )
  }, striped = TRUE, width = "100%")
  
  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
  my_lm <- lm(wage_premium ~ loc_quotient + metro, data = oews_selected)
  my_lm_glance <- broom::glance(my_lm)
  my_lm_tidy <- broom::tidy(my_lm)
  my_lm_aug <- broom::augment(my_lm, data = oews_selected)
  
  # --- END STEP 7 -------------------------------------------------------------
  
  output$kpi_r2 <- renderValueBox({
    valueBox(
      round(my_lm_glance$adj.r.squared, 3),
      paste0("Adjusted R² (R² = ", round(my_lm_glance$r.squared, 3), ")"),
      color = "light-blue", width = NULL
    )
  })
  
  output$kpi_n <- renderValueBox({
    valueBox(
      comma(my_lm_glance$nobs),
      "Model Sample Size (N)",
      color = "teal", width = NULL
    )
  })
  
  output$kpi_fstat <- renderValueBox({
    valueBox(
      paste0(
        round(my_lm_glance$statistic, 1),
        ifelse(my_lm_glance$p.value < 0.001, " (p < 0.001)",
               paste0(" (p = ", round(my_lm_glance$p.value, 3), ")"))
      ),
      "F-Statistic & p-value",
      color = "green", width = NULL
    )
  })
  
  # Fitted equation (built from the model coefficients)
  output$lm_equation <- renderUI({
    b   <- round(coef(my_lm), 2)
    sgn <- function(x) ifelse(x < 0, paste0("- ", abs(x)), paste0("+ ", x))
    p(tags$b("Fitted equation: "),
      paste0("Predicted wage premium (%) = ", b[["(Intercept)"]], " ",
             sgn(b[["loc_quotient"]]), " x LQ + metro adjustment, where the adjustment is 0 for Boston, ",
             b[["metroDetroit"]], " for Detroit, ", b[["metroLas Vegas"]], " for Las Vegas, ",
             b[["metroSan Jose"]], " for San Jose, and ", b[["metroWashington"]], " for Washington."),
      style = "color: #1e293b;")
  })
  
  # Notes beside the trend and residual plots (built from the model results)
  output$lm_trend_note <- renderUI({
    slope <- round(coef(my_lm)[["loc_quotient"]], 2)
    p(tags$b("Insight: "),
      paste0("After accounting for metro, a one-unit increase in location quotient is associated with a ",
             slope, " percentage-point change in wage premium (adjusted R² = ",
             round(my_lm_glance$adj.r.squared, 3), "; the model explains about ",
             round(100 * my_lm_glance$r.squared, 1), "% of the variation). ",
             "Points are colored by metro and the black line is the pooled linear trend; in the model, each metro shifts the line up or down but shares the same LQ slope. ",
             "Occupational specialization alone is not a strong predictor of relative pay."),
      style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$lm_coef_table <- renderTable({
    my_lm_tidy |>
      mutate(
        Meaning = case_when(
          term == "(Intercept)" ~ "Predicted wage premium in Boston when LQ is zero.",
          term == "loc_quotient" ~ "Change in wage premium for a one-unit increase in LQ, holding metro constant.",
          term == "metroDetroit" ~ "Difference in wage premium between Detroit and Boston.",
          term == "metroLas Vegas" ~ "Difference in wage premium between Las Vegas and Boston.",
          term == "metroSan Jose" ~ "Difference in wage premium between San Jose and Boston.",
          term == "metroWashington" ~ "Difference in wage premium between Washington and Boston."
        )
      ) |>
      transmute(
        Term = term,
        Estimate = round(estimate, 3),
        `Std. Error` = round(std.error, 3),
        `t-statistic` = round(statistic, 3),
        `p-value` = format.pval(p.value, digits = 3),
        `Plain-English Meaning` = Meaning
      )
  }, striped = TRUE, width = "100%")
  pred_ci <- reactive({
    user_row <- tibble(
      loc_quotient = input$pred_lq,
      metro = input$pred_metro
    )
    
    predict(my_lm, newdata = user_row,
            interval = "confidence")
  })
  output$pred_table <- renderTable({
    prediction <- pred_ci()
    
    tibble(
      Metric = c("Predicted Wage Premium",
                 "95% Confidence Interval",
                 "Benchmark Comparison"),
      Value = c(
        paste0(round(prediction[1, "fit"], 2), "%"),
        paste0(round(prediction[1, "lwr"], 2), "% to ",
               round(prediction[1, "upr"], 2), "%"),
        ifelse(prediction[1, "fit"] > 0,
               "Above occupational wage benchmark",
               "At or below occupational wage benchmark")
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    ggplot(oews_selected |>
             filter(metro == input$pred_metro),
           aes(x = wage_premium)) +
      geom_histogram(bins = 30, fill = "lightblue",
                     color = "white") +
      geom_vline(xintercept = pred_ci()[1, "fit"],
                 color = "red", linewidth = 1) +
      geom_vline(xintercept = 0, linetype = "dashed") +
      labs(
        title = "Predicted vs. Observed Wage Premiums",
        subtitle = "Red line represents the predicted wage premium",
        x = "Wage Premium (%)",
        y = "Number of Occupations",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls()
  }, res = 96)
  output$lm_trend_plot <- renderPlot({
    ggplot(oews_selected,
           aes(x = loc_quotient, y = wage_premium)) +
      geom_point(aes(color = metro), alpha = 0.3) +
      geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = 1) +
      labs(
        title = "Specialization and Relative Pay",
        subtitle = "Black line = pooled linear trend across all five metros",
        x = "Location Quotient (1 = U.S. average)",
        y = "Wage Premium (%)",
        color = "Metro",
        caption = "Source: U.S. Bureau of Labor Statistics (OEWS)"
      ) +
      theme_bls()
  }, res = 96)
  output$lm_resid_plot <- renderPlot({
    ggplot(my_lm_aug, aes(x = .fitted, y = .resid)) +
      geom_point(alpha = 0.3, color = "steelblue") +
      geom_hline(yintercept = 0, linetype = "dashed",
                 color = "red") +
      labs(
        title = "Residuals vs. Fitted Values",
        x = "Fitted Wage Premium (%)",
        y = "Residual (Percentage Points)",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)