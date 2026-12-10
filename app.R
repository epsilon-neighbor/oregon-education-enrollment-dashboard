# ==============================================================================
# app.R
# Oregon School Enrollment & Community Transparency Dashboard
# Built with R Shiny, bslib (Bootstrap 5), tidyverse, plotly, and reactable
# on top of 10 years (2016-17 through 2025-26) of official ODE Fall Membership data.
#
# Run locally from this folder:
#   shiny::runApp("app.R")
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(readr)
  library(stringr)
  library(forcats)
  library(rlang)
  library(plotly)
  library(reactable)
  library(scales)
})

source(file.path("R", "dashboard_helpers.R"))

# Load cleaned ODE datasets once at startup
ode_data <- load_dashboard_data(file.path("data", "processed"))
panel_df <- ode_data$panel
grade_df <- ode_data$by_grade
race_df  <- ode_data$by_race

# Build sorted District selector choices (Regular School Districts first, then ESDs/State)
district_choices_df <- panel_df |>
  filter(school_year == "2025-26") |>
  group_by(district_id, district_name_clean, county, district_type) |>
  summarise(enr_2526 = sum(total_enrollment, na.rm = TRUE), .groups = "drop") |>
  arrange(district_type != "School District", district_name_clean) |>
  mutate(
    label = sprintf("%s (%s County)", district_name_clean, county)
  )

district_choices <- setNames(district_choices_df$district_id, district_choices_df$label)

# Default to Salem-Keizer SD 24J (ID 2142), falling back to Portland SD 1J or first district
default_district_id <- if ("2142" %in% district_choices) {
  "2142"
} else if ("2180" %in% district_choices) {
  "2180"
} else {
  unname(district_choices[1])
}

county_choices <- c("All 36 Oregon Counties" = "ALL",
                    setNames(sort(unique(panel_df$county)), sort(unique(panel_df$county))))

# ------------------------------------------------------------------------------
# Custom Civic Editorial Theme & CSS
# ------------------------------------------------------------------------------

civic_theme <- bs_theme(
  version   = 5,
  bg        = "#F8FAFC",
  fg        = "#0F172A",
  primary   = "#1E3A8A",
  secondary = "#475569",
  success   = "#0D9488",
  warning   = "#D97706",
  danger    = "#B91C1C",
  base_font = font_collection("Segoe UI", "Inter", "system-ui", "-apple-system", "sans-serif")
)

civic_table_theme <- reactableTheme(
  backgroundColor = "#FFFFFF",
  stripedColor    = "#EEF2F6",
  highlightColor  = "#DBEAFE",
  borderColor     = "#E2E8F0",
  headerStyle     = list(
    backgroundColor = "#F8FAFC",
    color           = "#0F172A",
    fontWeight      = 700,
    borderBottom    = "2px solid #CBD5E1"
  )
)

custom_css <- tags$head(
  tags$style(HTML("
    .navbar {
      border-bottom: 1px solid #CBD5E1;
      box-shadow: 0 1px 3px rgba(15, 23, 42, 0.05);
      background-color: #FFFFFF !important;
      padding-top: 10px !important;
      padding-bottom: 10px !important;
    }
    .navbar > .container-fluid {
      display: flex !important;
      flex-direction: column !important;
      align-items: flex-start !important;
      gap: 10px !important;
    }
    .navbar-header {
      width: 100%;
    }
    .navbar-brand {
      display: block;
      width: 100%;
      white-space: normal !important;
      margin-right: 0 !important;
      padding: 2px 0 10px 0 !important;
      border-bottom: 1px solid #E2E8F0;
    }
    .masthead-main-title {
      font-weight: 700;
      font-size: 1.4rem;
      letter-spacing: -0.015em;
      color: #0F172A;
      line-height: 1.22;
    }
    .masthead-subtitle {
      font-weight: 400;
      font-size: 0.93rem;
      color: #475569;
      margin-top: 3px;
      line-height: 1.4;
    }
    .navbar-nav {
      display: flex !important;
      flex-direction: row !important;
      flex-wrap: wrap !important;
      width: 100%;
      gap: 10px !important;
      padding-top: 2px;
    }
    /* Prominent button styling for the 4 main navigation links */
    .navbar-nav .nav-item .nav-link,
    .navbar-nav > li > a {
      display: inline-flex !important;
      align-items: center;
      gap: 6px;
      background-color: #F1F5F9 !important;
      color: #1E3A8A !important;
      border: 1.5px solid #CBD5E1 !important;
      border-radius: 8px !important;
      padding: 8px 16px !important;
      font-weight: 600 !important;
      font-size: 0.94rem !important;
      text-decoration: none !important;
      box-shadow: 0 1px 2px rgba(15, 23, 42, 0.05);
      transition: all 0.15s ease-in-out;
    }
    .navbar-nav .nav-item .nav-link:hover,
    .navbar-nav > li > a:hover {
      background-color: #DBEAFE !important;
      border-color: #60A5FA !important;
      color: #1E3A8A !important;
    }
    .navbar-nav .nav-item .nav-link.active,
    .navbar-nav > li.active > a,
    .navbar-nav .nav-link[aria-selected='true'] {
      background-color: #1E3A8A !important;
      color: #FFFFFF !important;
      border-color: #1E3A8A !important;
      box-shadow: 0 2px 6px rgba(30, 58, 138, 0.28) !important;
    }
    /* Remove default nav-underline bar since links are now full buttons */
    .navbar-nav .nav-link::after {
      display: none !important;
    }
    .citizen-banner {
      background: linear-gradient(135deg, #EFF6FF 0%, #F8FAFC 100%);
      border-left: 5px solid #1D4ED8;
      border-radius: 8px;
      padding: 16px 20px;
      margin-bottom: 16px;
      color: #1E293B;
      line-height: 1.55;
      box-shadow: 0 1px 3px rgba(15, 23, 42, 0.05);
    }
    .citizen-banner h5 {
      margin: 0 0 6px 0;
      font-weight: 700;
      color: #1E3A8A;
      font-size: 1.05rem;
    }
    .citizen-banner p {
      margin: 0;
      font-size: 0.95rem;
    }
    .scope-pill {
      display: inline-block;
      padding: 4px 10px;
      border-radius: 999px;
      font-size: 0.78rem;
      font-weight: 600;
      background-color: #DBEAFE;
      color: #1E40AF;
      margin-bottom: 8px;
    }
    .caption-note {
      font-size: 0.83rem;
      color: #64748B;
      margin-top: 4px;
    }
    .card-header {
      font-weight: 600;
      background-color: #FFFFFF;
      border-bottom: 1px solid #E2E8F0;
    }
    .bslib-value-box .value-box-title {
      font-weight: 700;
      font-size: 0.85rem;
      text-transform: uppercase;
      letter-spacing: 0.03em;
    }
    /* Custom 4-color highlight infographic cards with crisp black text & icons */
    .vbox-coral {
      background-color: #F79256 !important;
      color: #0F172A !important;
      border: 1px solid rgba(15, 23, 42, 0.08) !important;
    }
    .vbox-apricot {
      background-color: #FBD1A2 !important;
      color: #0F172A !important;
      border: 1px solid rgba(15, 23, 42, 0.08) !important;
    }
    .vbox-mint {
      background-color: #7DCFB6 !important;
      color: #0F172A !important;
      border: 1px solid rgba(15, 23, 42, 0.08) !important;
    }
    .vbox-teal {
      background-color: #00B2CA !important;
      color: #0F172A !important;
      border: 1px solid rgba(15, 23, 42, 0.08) !important;
    }
    .vbox-coral *, .vbox-apricot *, .vbox-mint *, .vbox-teal * {
      color: #0F172A !important;
    }
    .vbox-coral .value-box-showcase,
    .vbox-apricot .value-box-showcase,
    .vbox-mint .value-box-showcase,
    .vbox-teal .value-box-showcase {
      opacity: 0.78;
    }
    /* Inline control bar placed directly above individual plots */
    .plot-control-bar {
      background-color: #F8FAFC;
      border: 1px solid #E2E8F0;
      border-radius: 6px;
      padding: 8px 14px;
      margin-bottom: 10px;
    }
    .plot-control-bar .shiny-input-container {
      margin-bottom: 0 !important;
    }
    .plot-control-bar .control-label {
      font-weight: 600;
      font-size: 0.88rem;
      color: #1E293B;
      margin-right: 10px;
      margin-bottom: 2px;
    }
    /* Spacious, unclipped filter boxes so opened selectize dropdowns never get cut off */
    .filter-card,
    .filter-card > .card-body,
    .filter-card .bslib-grid,
    .filter-card .bslib-mb-spacing,
    .filter-card .html-fill-item,
    .filter-card .html-fill-container {
      overflow: visible !important;
    }
    .filter-card {
      position: relative;
      z-index: 35;
    }
    .filter-card > .card-body {
      padding: 18px 22px !important;
    }
    .selectize-dropdown {
      z-index: 1060 !important;
      box-shadow: 0 10px 25px rgba(15, 23, 42, 0.14) !important;
      border: 1px solid #94A3B8 !important;
    }
    .selectize-dropdown-content {
      max-height: 320px !important;
    }
    .selectize-input {
      min-height: 44px !important;
      padding: 8px 12px !important;
    }
    /* Crisp alternating white & light-grey rows in Reactable tables */
    .ReactTable .rt-tbody .rt-tr-group:nth-child(odd) .rt-tr {
      background-color: #FFFFFF;
    }
    .ReactTable .rt-tbody .rt-tr-group:nth-child(even) .rt-tr {
      background-color: #EEF2F6;
    }
    .ReactTable .rt-tbody .rt-tr-group .rt-tr:hover {
      background-color: #DBEAFE !important;
    }
    /* Mobile layout: pin Community Filters cleanly at the top above content
       with zero internal scroll clipping on the District selectize dropdown */
    @media (max-width: 767.98px) {
      html, body {
        overflow-x: hidden !important;
        max-width: 100vw !important;
      }
      .navbar-brand {
        max-width: 100% !important;
        padding-bottom: 8px !important;
      }
      .masthead-main-title {
        font-size: 1.12rem !important;
        line-height: 1.25 !important;
      }
      .masthead-subtitle {
        font-size: 0.82rem !important;
        line-height: 1.35 !important;
      }
      .navbar-nav {
        display: grid !important;
        grid-template-columns: 1fr 1fr !important;
        gap: 8px !important;
        padding-bottom: 2px !important;
      }
      .navbar-nav .nav-item .nav-link,
      .navbar-nav > li > a {
        width: 100% !important;
        justify-content: center;
        font-size: 0.84rem !important;
        padding: 8px 8px !important;
      }
      .bslib-sidebar-layout {
        display: flex !important;
        flex-direction: column !important;
      }
      .bslib-sidebar-layout > .sidebar {
        order: -1 !important;
        width: 100% !important;
        max-width: 100% !important;
        max-height: none !important;
        overflow: visible !important;
        border-right: none !important;
        border-bottom: 2px solid #CBD5E1 !important;
        background-color: #FFFFFF !important;
        z-index: 20;
      }
      .bslib-sidebar-layout > .sidebar .sidebar-content {
        overflow: visible !important;
        padding: 12px 16px !important;
        gap: 4px !important;
      }
      .bslib-sidebar-layout > .sidebar .shiny-input-container {
        margin-bottom: 6px !important;
      }
      .bslib-sidebar-layout > .collapse-toggle {
        display: none !important;
      }
      .bslib-sidebar-layout > .main {
        order: 1 !important;
        width: 100% !important;
      }
    }
  "))
)

# ------------------------------------------------------------------------------
# UI Definition (4 Citizen-Focused Views + Persistent Sidebar)
# ------------------------------------------------------------------------------

ui <- page_navbar(
  title = div(
    class = "masthead-title-wrap",
    div(class = "masthead-main-title", "Oregon's Neighborhood Schools Are Changing"),
    div(
      class = "masthead-subtitle",
      "Public K–12 enrollment is down over 43,000 students since 2019. Explore 10 years of official Oregon Department of Education data about your district and local schools."
    )
  ),
  window_title   = "Oregon's Neighborhood Schools Are Changing",
  theme          = civic_theme,
  navbar_options = navbar_options(collapsible = FALSE, underline = FALSE),
  header         = custom_css,
  fillable       = FALSE,

  sidebar = sidebar(
    width             = 310,
    title             = "Community Filters",
    open              = list(desktop = "open", mobile = "always-above"),
    max_height_mobile = "auto",

    selectizeInput(
      inputId  = "district_id",
      label    = "1. Choose Your School District",
      choices  = district_choices,
      selected = default_district_id,
      options  = list(placeholder = "Type a district or county...")
    ),

    radioButtons(
      inputId  = "baseline_yr",
      label    = "2. Compare Fall 2025–26 Against:",
      choices  = c(
        "2019–20 (Pre-Pandemic Peak)" = "2019-20",
        "2016–17 (10-Year Baseline)"  = "2016-17"
      ),
      selected = "2019-20"
    ),

    hr(style = "margin: 10px 0;"),
    tags$label(class = "control-label fw-semibold mb-1", "3. Which Schools to Count?"),
    div(
      class = "caption-note mb-2",
      "By default, only regular brick-and-mortar public schools are counted so online academies don't mask physical building trends."
    ),
    checkboxInput("inc_charter",  "Include Charter Schools", value = FALSE),
    checkboxInput("inc_virtual",  "Include Virtual / Online Schools", value = FALSE),
    checkboxInput("inc_programs", "Include District & Special Programs", value = FALSE),

    hr(style = "margin: 12px 0;"),
    div(
      class = "caption-note",
      tags$strong("Official Data Source:"), br(),
      "Oregon Dept. of Education (ODE) Fall Membership Reports (first school day of October, 2016–2025).",
      br(),
      tags$a(
        href = "https://www.oregon.gov/ode/transparency/Pages/default.aspx",
        target = "_blank",
        "Verify on ODE Public Transparency Portal"
      )
    ),
    br(),
    downloadButton(
      "download_full_panel",
      "Download All 10-Yr Data (CSV)",
      class = "btn-sm btn-outline-primary w-100"
    )
  ),

  # ============================================================================
  # VIEW 1: MY DISTRICT AT A GLANCE
  # ============================================================================
  nav_panel(
    title = "1. My District",
    icon  = icon("school"),

    uiOutput("district_story_banner"),

    layout_columns(
      col_widths = c(3, 3, 3, 3),
      uiOutput("vbox_dist_curr"),
      uiOutput("vbox_dist_change"),
      uiOutput("vbox_dist_k5"),
      uiOutput("vbox_dist_gap")
    ),

    layout_columns(
      col_widths = c(6, 6),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("10-Year Enrollment by School Level"),
          radioButtons(
            "dist_trend_mode",
            label = NULL,
            choices = c("Students" = "headcount", "% Change" = "indexed"),
            selected = "indexed",
            inline = TRUE
          )
        ),
        card_body(
          plotlyOutput("plot_dist_levels", height = "395px"),
          div(class = "caption-note",
              "How to read this: Students in multi-level schools (such as K–8, 6–12, or K–12 campuses) are separated into their respective Elementary (K–5), Middle (6–8), and High (9–12) grade levels. Switching to '% Change' shows why elementary grades often face consolidation pressure while high schools still appear stable.")
        )
      ),
      card(
        full_screen = TRUE,
        card_header(uiOutput("dist_bar_header")),
        card_body(
          plotlyOutput("plot_dist_schools_bar", height = "380px"),
          div(class = "caption-note",
              "How to read this: Bars extending left of 0% lost students; bars extending right gained students. Hover over any school for exact headcounts.")
        )
      )
    ),

    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Every School in Selected District — Side-by-Side Detail"),
        downloadButton("download_district_table", "Download This Table (CSV)",
                       class = "btn-sm btn-outline-secondary")
      ),
      card_body(
        reactableOutput("table_district_schools")
      )
    )
  ),

  # ============================================================================
  # VIEW 2: THE COHORT WAVE (WHY NOW & WHAT'S NEXT)
  # ============================================================================
  nav_panel(
    title = "2. Cohort Wave",
    icon  = icon("water"),

    uiOutput("wave_story_banner"),

    layout_columns(
      col_widths = c(7, 5),
      card(
        full_screen = TRUE,
        card_header("The Replacement Gap: Incoming Kindergartners vs. Graduating 12th Graders"),
        card_body(
          div(
            class = "plot-control-bar",
            radioButtons(
              "wave_scope",
              label = "View Demographic Pipeline For:",
              choices = c(
                "Selected District (from Sidebar)" = "DISTRICT",
                "Entire State of Oregon"           = "STATEWIDE"
              ),
              selected = "STATEWIDE",
              inline = TRUE
            )
          ),
          plotlyOutput("plot_replacement_gap", height = "350px"),
          div(class = "caption-note",
              "How to read this: When the amber Kindergarten line sits below the slate Grade 12 line, total K–12 enrollment naturally shrinks each year as larger senior classes graduate.")
        )
      ),
      card(
        card_header("Why Closures Happen in Waves"),
        card_body(
          uiOutput("wave_explainer_box")
        )
      )
    ),

    card(
      full_screen = TRUE,
      card_header("The Grade Staircase: Enrollment from Kindergarten to Grade 12"),
      card_body(
        div(
          class = "plot-control-bar",
          radioButtons(
            "staircase_mode",
            label = "Staircase Display:",
            choices = c(
              "Student Headcount (Baseline vs. 2025–26)" = "headcount",
              "% Change by Grade vs. Baseline"           = "pct_change"
            ),
            selected = "headcount",
            inline = TRUE
          )
        ),
        plotlyOutput("plot_grade_staircase_out", height = "490px"),
        div(class = "caption-note",
            "How to read this: Grades are stacked from Kindergarten at the top down to Grade 12 at the bottom. Shorter bars in the younger grades show the smaller incoming cohorts that will step downward through Middle and High School over the next 5 to 10 years.")
      )
    )
  ),

  # ============================================================================
  # VIEW 3: INSIDE A SCHOOL & MERGER COMPARATOR
  # ============================================================================
  nav_panel(
    title = "3. School & Merger Check",
    icon  = icon("people-arrows"),

    card(
      class = "filter-card mb-3",
      card_body(
        selectizeInput(
          "compare_school_ids",
          label    = "Choose 1 to 3 Schools in Your Selected District to Inspect or Compare:",
          choices  = NULL,
          multiple = TRUE,
          width    = "100%",
          options  = list(
            maxItems    = 3,
            placeholder = "Click to browse or type 1 to 3 schools in this district..."
          )
        ),
        div(
          class = "mt-1",
          checkboxInput(
            "show_combined_scenario",
            label = "Overlay 'If Consolidated' Combined Grade & Demographic Totals",
            value = TRUE,
            width = "100%"
          )
        )
      )
    ),

    uiOutput("school_viability_banner"),

    layout_columns(
      col_widths = c(6, 6),
      card(
        full_screen = TRUE,
        card_header("10-Year Enrollment History of Selected School(s)"),
        card_body(
          plotlyOutput("plot_comp_trends", height = "350px")
        )
      ),
      card(
        full_screen = TRUE,
        card_header("2025–26 Students per Grade Level (Dotted line = ~45 students / 2 classrooms)"),
        card_body(
          plotlyOutput("plot_comp_grades", height = "370px"),
          div(class = "caption-note",
              "Why ~45 students/grade matters: At ~22–25 students per classroom, 45–50 students per grade supports two full classrooms per grade without split-grade classes, plus stable per-pupil specialist funding.")
        )
      )
    ),

    card(
      full_screen = TRUE,
      card_header("Student Demographic Composition (Selected Schools vs. District Overall, 2025–26)"),
      card_body(
        plotlyOutput("plot_comp_demographics", height = "370px"),
        div(class = "caption-note",
            "Transparency check: Shows how student racial/ethnic composition compares across neighboring buildings, a potential combined school, and the district average.")
      )
    )
  ),

  # ============================================================================
  # VIEW 4: STATEWIDE CONTEXT & CLOSURES LOG
  # ============================================================================
  nav_panel(
    title = "4. Statewide & Closures",
    icon  = icon("map-location-dot"),

    card(
      class = "filter-card mb-3",
      card_body(
        selectInput(
          "state_min_size",
          label    = "Filter by District Size (Baseline Enrollment):",
          choices  = c(
            "All Reportable Districts (10+ students at baseline)" = "10",
            "Mid & Large Districts (500+ students)"               = "500",
            "Large Districts (2,500+ students)"                   = "2500"
          ),
          selected = "500",
          width    = "100%"
        )
      )
    ),

    layout_columns(
      col_widths = c(4, 4, 4),
      uiOutput("vbox_state_declining"),
      uiOutput("vbox_state_median_chg"),
      uiOutput("vbox_state_closures")
    ),

    card(
      full_screen = TRUE,
      card_header(uiOutput("state_scatter_header")),
      card_body(
        plotlyOutput("plot_state_scatter", height = "405px"),
        div(class = "caption-note",
            "How to read this: Each dot is an Oregon school district (districts with fewer than 10 baseline students are censored). Dots below 0% have fewer students in 2025–26 than in the baseline year—showing that declining enrollment affects rural, coastal, suburban, and metro districts alike.")
      )
    ),

    navset_card_tab(
      title = "Statewide Tables & Official Closure Records",
      nav_panel(
        "All Districts Comparison",
        div(
          class = "d-flex justify-content-end mb-2",
          downloadButton("download_state_districts", "Download Districts CSV",
                         class = "btn-sm btn-outline-secondary")
        ),
        reactableOutput("table_state_districts")
      ),
      nav_panel(
        "Official 10-Year School Closures & Mergers Log",
        div(
          class = "d-flex justify-content-between align-items-center mb-2",
          span(class = "caption-note",
               "Recorded directly from official ODE status notes in the 2016–17 through 2025–26 Fall Membership workbooks."),
          downloadButton("download_closures_log", "Download Closures Log CSV",
                         class = "btn-sm btn-outline-secondary")
        ),
        reactableOutput("table_closures_log")
      )
    )
  )
)

# ------------------------------------------------------------------------------
# Server Logic
# ------------------------------------------------------------------------------

server <- function(input, output, session) {

  # Reactive filtered datasets based on sidebar School Scope checkboxes
  panel_scoped <- reactive({
    filter_school_scope(
      panel_df,
      include_charter  = isTRUE(input$inc_charter),
      include_virtual  = isTRUE(input$inc_virtual),
      include_programs = isTRUE(input$inc_programs)
    )
  })

  grade_scoped <- reactive({
    # Join school_type if needed or filter by active keys in panel_scoped
    valid_keys <- panel_scoped() |>
      select(school_year, district_id, school_id)
    grade_df |>
      inner_join(valid_keys, by = c("school_year", "district_id", "school_id"))
  })

  race_scoped <- reactive({
    valid_keys <- panel_scoped() |>
      select(school_year, district_id, school_id)
    race_df |>
      inner_join(valid_keys, by = c("school_year", "district_id", "school_id"))
  })

  # Full cleaned panel download
  output$download_full_panel <- downloadHandler(
    filename = function() sprintf("ode_school_enrollment_2016_2026_cleaned.csv"),
    content  = function(file) write_csv(panel_df, file, na = "")
  )

  # ============================================================================
  # VIEW 1 OUTPUTS
  # ============================================================================

  dist_kpis <- reactive({
    req(input$district_id, input$baseline_yr)
    compute_district_kpis(panel_scoped(), input$district_id, input$baseline_yr)
  })

  dist_schools_comp <- reactive({
    req(input$district_id, input$baseline_yr)
    build_district_schools_comparison(panel_scoped(), input$district_id, input$baseline_yr)
  })

  output$district_story_banner <- renderUI({
    k <- dist_kpis()
    if (k$enr_curr == 0 && k$enr_base == 0) {
      return(div(
        class = "citizen-banner",
        tags$h5(paste(k$district_name, "— No Matching Schools under Current Filter")),
        tags$p("Try enabling Charter Schools, Virtual Schools, or District Programs in the left sidebar if this institution operates primarily charter or specialized programs.")
      ))
    }

    direction_word <- if (k$enr_diff < 0) "fewer" else "more"
    equiv_schools  <- round(abs(k$k5_diff) / 350, 1)
    k5_clause <- if (k$k5_diff <= -150) {
      sprintf(
        " In elementary grades (K–5) alone, enrollment changed by <strong>%s students (%s)</strong>—roughly the capacity of <strong>%.1f typical 350-student elementary schools</strong>.",
        fmt_signed_int(k$k5_diff), fmt_signed_pct(k$k5_pct), equiv_schools
      )
    } else if (k$k5_base > 0) {
      sprintf(
        " Elementary (K–5) enrollment shifted by <strong>%s students (%s)</strong> over the same period.",
        fmt_signed_int(k$k5_diff), fmt_signed_pct(k$k5_pct)
      )
    } else {
      ""
    }

    gap_clause <- if (k$g12_curr > 0 && k$k_curr > 0) {
      if (k$k_g12_gap < 0) {
        sprintf(
          " Today, incoming Kindergarten classes (<strong>%s</strong> students) are <strong>%s smaller</strong> than graduating 12th-grade classes (<strong>%s</strong> students).",
          comma(k$k_curr), percent(abs(k$k_g12_pct), accuracy = 0.1), comma(k$g12_curr)
        )
      } else {
        sprintf(
          " Incoming Kindergarten enrollment (<strong>%s</strong>) currently exceeds or matches 12th-grade enrollment (<strong>%s</strong>).",
          comma(k$k_curr), comma(k$g12_curr)
        )
      }
    } else {
      ""
    }

    div(
      class = "citizen-banner",
      tags$h5(sprintf("What the Numbers Say in %s (%s County)", k$district_name, k$county)),
      tags$p(HTML(sprintf(
        "Compared with <strong>%s</strong> (%s students), %s enrolls <strong>%s students</strong> in 2025–26—<strong>%s %s students (%s)</strong> across %d active schools.%s%s",
        k$baseline_yr, comma(k$enr_base), k$district_name,
        comma(k$enr_curr), comma(abs(k$enr_diff)), direction_word,
        fmt_signed_pct(k$enr_pct), k$active_schools_curr,
        k5_clause, gap_clause
      )))
    )
  })

  output$vbox_dist_curr <- renderUI({
    k <- dist_kpis()
    value_box(
      title           = "2025–26 Students",
      value           = comma(k$enr_curr),
      showcase        = icon("users"),
      showcase_layout = "top right",
      theme           = value_box_theme(bg = "#F79256", fg = "#0F172A"),
      class           = "h-100 vbox-coral",
      p(class = "mb-0 small", sprintf("Across %d active schools", k$active_schools_curr))
    )
  })

  output$vbox_dist_change <- renderUI({
    k <- dist_kpis()
    value_box(
      title           = sprintf("Overall vs. %s", k$baseline_yr),
      value           = fmt_signed_pct(k$enr_pct),
      showcase        = icon("chart-line"),
      showcase_layout = "top right",
      theme           = value_box_theme(bg = "#FBD1A2", fg = "#0F172A"),
      class           = "h-100 vbox-apricot",
      p(class = "mb-0 small", sprintf("%s students overall", fmt_signed_int(k$enr_diff)))
    )
  })

  output$vbox_dist_k5 <- renderUI({
    k <- dist_kpis()
    value_box(
      title           = sprintf("Elem (K–5) vs. %s", k$baseline_yr),
      value           = fmt_signed_pct(k$k5_pct),
      showcase        = icon("child-reaching"),
      showcase_layout = "top right",
      theme           = value_box_theme(bg = "#7DCFB6", fg = "#0F172A"),
      class           = "h-100 vbox-mint",
      p(class = "mb-0 small", sprintf("%s K–5 students", fmt_signed_int(k$k5_diff)))
    )
  })

  output$vbox_dist_gap <- renderUI({
    k <- dist_kpis()
    value_box(
      title           = "Incoming K vs. Gr 12",
      value           = fmt_signed_int(k$k_g12_gap),
      showcase        = icon("scale-unbalanced"),
      showcase_layout = "top right",
      theme           = value_box_theme(bg = "#00B2CA", fg = "#0F172A"),
      class           = "h-100 vbox-teal",
      p(class = "mb-0 small",
        sprintf("K: %s | Gr 12: %s", comma(k$k_curr), comma(k$g12_curr)))
    )
  })

  output$dist_bar_header <- renderUI({
    sprintf("School-by-School %% Change (%s to 2025–26)", input$baseline_yr)
  })

  output$plot_dist_levels <- renderPlotly({
    plot_district_level_trends(
      panel_scoped(),
      district_id_sel = input$district_id,
      metric_mode     = input$dist_trend_mode,
      baseline_yr     = input$baseline_yr
    )
  })

  output$plot_dist_schools_bar <- renderPlotly({
    plot_district_school_changes(dist_schools_comp(), baseline_yr = input$baseline_yr)
  })

  output$table_district_schools <- renderReactable({
    df <- dist_schools_comp() |>
      select(
        School          = school_name_clean,
        Level           = school_level,
        Grades          = grade_span,
        Type            = school_type,
        Baseline        = base_enrollment,
        `Fall 2025-26`  = curr_enrollment,
        `Change (#)`    = student_change,
        `Change (%)`    = pct_change,
        `Avg / Grade`   = avg_students_per_grd,
        Status          = status_display
      )

    base_col_label <- sprintf("Fall %s", input$baseline_yr)

    reactable(
      df,
      theme           = civic_table_theme,
      searchable      = TRUE,
      striped         = TRUE,
      highlight       = TRUE,
      defaultPageSize = 15,
      defaultSorted   = list(School = "asc"),
      columns = list(
        School         = colDef(minWidth = 210, style = list(fontWeight = 600)),
        Level          = colDef(minWidth = 110),
        Grades         = colDef(minWidth = 75, align = "center"),
        Type           = colDef(minWidth = 130),
        Baseline       = colDef(name = base_col_label, format = colFormat(separators = TRUE), minWidth = 95),
        `Fall 2025-26` = colDef(format = colFormat(separators = TRUE), minWidth = 105),
        `Change (#)`   = colDef(
          minWidth = 95,
          cell = function(value) fmt_signed_int(value),
          style = function(value) {
            col <- if (is.na(value)) "#64748B" else if (value < 0) "#B91C1C" else if (value > 0) "#0F766E" else "#334155"
            list(color = col, fontWeight = 600)
          }
        ),
        `Change (%)`   = colDef(
          minWidth = 100,
          format = colFormat(percent = TRUE, digits = 1),
          style = function(value) {
            col <- if (is.na(value)) "#64748B" else if (value < 0) "#B91C1C" else if (value > 0) "#0F766E" else "#334155"
            list(color = col, fontWeight = 600)
          }
        ),
        `Avg / Grade`  = colDef(minWidth = 100, format = colFormat(digits = 1)),
        Status         = colDef(minWidth = 140)
      )
    )
  })

  output$download_district_table <- downloadHandler(
    filename = function() {
      sprintf("oregon_district_%s_schools_%s_vs_2025-26.csv",
              input$district_id, input$baseline_yr)
    },
    content = function(file) {
      write_csv(dist_schools_comp(), file, na = "")
    }
  )

  # ============================================================================
  # VIEW 2 OUTPUTS (COHORT WAVE)
  # ============================================================================

  wave_target_id <- reactive({
    if (identical(input$wave_scope, "DISTRICT")) input$district_id else "STATEWIDE"
  })

  output$wave_story_banner <- renderUI({
    target <- wave_target_id()
    df <- if (target == "STATEWIDE") panel_scoped() else panel_scoped() |> filter(district_id == target)
    scope_title <- if (target == "STATEWIDE") {
      "State of Oregon"
    } else {
      dist_kpis()$district_name
    }

    curr <- df |> filter(school_year == "2025-26", !is.na(total_enrollment))
    k_now   <- sum(curr$grade_k, na.rm = TRUE)
    g12_now <- sum(curr$grade_12, na.rm = TRUE)
    gap_now <- k_now - g12_now
    gap_pct <- if (g12_now > 0) abs(gap_now) / g12_now else 0

    div(
      class = "citizen-banner",
      tags$h5(sprintf("The Demographic Pipeline in %s", scope_title)),
      tags$p(HTML(sprintf(
        "In 2025–26, <strong>%s</strong> has <strong>%s</strong> graduating 12th graders compared with <strong>%s</strong> incoming Kindergartners (a difference of <strong>%s students</strong>, or <strong>%s</strong>). Because smaller Kindergarten classes advance one grade each autumn, elementary buildings experience empty classrooms 5 to 8 years before high schools feel the same shift.",
        scope_title, comma(g12_now), comma(k_now),
        fmt_signed_int(gap_now), percent(gap_pct, accuracy = 0.1)
      )))
    )
  })

  output$wave_explainer_box <- renderUI({
    target <- wave_target_id()
    df <- if (target == "STATEWIDE") panel_scoped() else panel_scoped() |> filter(district_id == target)

    s19 <- df |> filter(school_year == "2019-20", !is.na(total_enrollment))
    s25 <- df |> filter(school_year == "2025-26", !is.na(total_enrollment))

    calc_chg <- function(col) {
      b <- sum(s19[[col]], na.rm = TRUE)
      c <- sum(s25[[col]], na.rm = TRUE)
      if (b == 0) return("N/A")
      sprintf("%s (%s)", fmt_signed_int(c - b), fmt_signed_pct((c - b) / b))
    }

    tagList(
      tags$p(
        "Parents often ask: ",
        tags$em("\"If our high school is still near capacity, why is the district talking about closing an elementary school?\"")
      ),
      tags$ul(
        class = "mb-3",
        tags$li(tags$strong("Elementary (Grades K–5) since 2019–20: "), calc_chg("enrollment_k_05")),
        tags$li(tags$strong("Middle School (Grades 6–8) since 2019–20: "), calc_chg("enrollment_06_08")),
        tags$li(tags$strong("High School (Grades 9–12) since 2019–20: "), calc_chg("enrollment_09_12"))
      ),
      div(
        class = "p-3 rounded",
        style = "background-color: #FFFBEB; border: 1px solid #FDE68A; font-size: 0.9rem;",
        tags$strong("What happens next:"),
        " Today's High School classes were born around 2008–2011, before Oregon birth rates dropped sharply. Today's smaller K–5 cohorts will move through Middle School and High School over the next 3 to 7 years."
      )
    )
  })

  output$plot_replacement_gap <- renderPlotly({
    plot_k_vs_g12_gap(panel_scoped(), scope_district_id = wave_target_id())
  })

  output$plot_grade_staircase_out <- renderPlotly({
    plot_grade_staircase(
      grade_scoped(),
      scope_district_id = wave_target_id(),
      baseline_yr       = input$baseline_yr,
      mode              = input$staircase_mode
    )
  })

  # ============================================================================
  # VIEW 3 OUTPUTS (INSIDE A SCHOOL & MERGER COMPARATOR)
  # ============================================================================

  observeEvent(list(input$district_id, input$inc_charter, input$inc_virtual, input$inc_programs), {
    d_schools <- panel_scoped() |>
      filter(district_id == input$district_id, school_year == "2025-26",
             !is.na(total_enrollment), total_enrollment > 0) |>
      arrange(school_level != "Elementary", total_enrollment)

    if (nrow(d_schools) == 0) {
      # Fallback to all schools in district if filters excluded everything
      d_schools <- panel_df |>
        filter(district_id == input$district_id, school_year == "2025-26",
               !is.na(total_enrollment), total_enrollment > 0) |>
        arrange(school_level != "Elementary", total_enrollment)
    }

    choices_vec <- setNames(
      d_schools$school_id,
      sprintf("%s (%s — %s students)",
              d_schools$school_name_clean, d_schools$school_level,
              comma(d_schools$total_enrollment))
    )

    # Pre-select the 2 smallest active elementary schools (or first 2 schools)
    # so citizens immediately see a realistic side-by-side comparison
    elem_ids <- d_schools |> filter(school_level == "Elementary") |> pull(school_id)
    default_sel <- if (length(elem_ids) >= 2) {
      elem_ids[1:2]
    } else {
      head(d_schools$school_id, 2)
    }

    updateSelectizeInput(
      session,
      "compare_school_ids",
      choices  = choices_vec,
      selected = default_sel,
      server   = FALSE
    )
  })

  output$school_viability_banner <- renderUI({
    req(input$district_id)
    sel_ids <- input$compare_school_ids
    if (length(sel_ids) == 0) {
      return(div(
        class = "citizen-banner",
        tags$h5("Pick 1 to 3 Schools Above"),
        tags$p("Select a school—and optionally 1 or 2 neighboring schools—to inspect grade-level class sizes, 10-year enrollment history, and combined consolidation scenarios.")
      ))
    }

    curr_sel <- panel_df |>
      filter(district_id == input$district_id,
             school_id %in% sel_ids,
             school_year == "2025-26")

    grade_sub <- grade_df |>
      filter(district_id == input$district_id,
             school_id %in% sel_ids,
             school_year == "2025-26",
             student_count > 0)

    per_school_notes <- curr_sel |>
      left_join(
        grade_sub |>
          group_by(school_id) |>
          summarise(avg_grd = round(mean(student_count), 1), .groups = "drop"),
        by = "school_id"
      ) |>
      mutate(
        summary_str = sprintf(
          "<strong>%s</strong> (%s total; ~<strong>%s</strong> students/grade)",
          school_name_clean, comma(total_enrollment), coalesce(as.character(avg_grd), "N/A")
        )
      ) |>
      pull(summary_str)

    comb_clause <- ""
    if (length(sel_ids) > 1 && nrow(grade_sub) > 0) {
      comb_avg <- grade_sub |>
        group_by(grade_order) |>
        summarise(tot = sum(student_count), .groups = "drop") |>
        summarise(m = round(mean(tot), 1)) |>
        pull(m)
      comb_tot <- sum(curr_sel$total_enrollment, na.rm = TRUE)
      comb_clause <- sprintf(
        " Combined, these %d schools represent <strong>%s total students</strong> (~<strong>%s students per grade</strong>), helping maintain multiple classrooms per grade and full-time specialist staffing (art, music, PE, reading support, counseling) since Oregon's State School Fund allocates funding per student.",
        length(sel_ids), comma(comb_tot), comb_avg
      )
    }

    div(
      class = "citizen-banner",
      tags$h5("Translating Enrollment into Classroom Experience"),
      tags$p(HTML(paste0(
        "Selected for 2025–26: ",
        paste(per_school_notes, collapse = " &bull; "),
        ".",
        comb_clause
      )))
    )
  })

  output$plot_comp_trends <- renderPlotly({
    plot_school_comparator_trends(panel_df, input$district_id, input$compare_school_ids)
  })

  output$plot_comp_grades <- renderPlotly({
    plot_school_grade_bars(
      grade_df,
      district_id_sel = input$district_id,
      school_ids_sel  = input$compare_school_ids,
      show_combined   = isTRUE(input$show_combined_scenario)
    )
  })

  output$plot_comp_demographics <- renderPlotly({
    plot_school_demographics_compare(race_df, input$district_id, input$compare_school_ids)
  })

  # ============================================================================
  # VIEW 4 OUTPUTS (STATEWIDE CONTEXT & CLOSURES LOG)
  # ============================================================================

  state_dist_summary <- reactive({
    build_statewide_district_summary(
      panel_scoped(),
      baseline_yr = input$baseline_yr,
      min_size    = as.numeric(input$state_min_size)
    )
  })

  closures_log_df <- reactive({
    extract_closures_and_mergers_log(panel_df, county_filter = "ALL")
  })

  output$vbox_state_declining <- renderUI({
    df <- state_dist_summary()
    n_tot <- nrow(df)
    n_dec <- sum(df$pct_change < 0, na.rm = TRUE)
    share_dec <- if (n_tot > 0) percent(n_dec / n_tot, accuracy = 1) else "0%"
    value_box(
      title           = sprintf("Districts Declining Since %s", input$baseline_yr),
      value           = sprintf("%d of %d (%s)", n_dec, n_tot, share_dec),
      showcase        = icon("arrow-trend-down"),
      showcase_layout = "top right",
      theme           = value_box_theme(bg = "#F79256", fg = "#0F172A"),
      class           = "h-100 vbox-coral",
      p(class = "mb-0 small", "Matching selected District Size filter (10+ baseline)")
    )
  })

  output$vbox_state_median_chg <- renderUI({
    df <- state_dist_summary()
    med_all <- if (nrow(df) > 0) median(df$pct_change, na.rm = TRUE) else NA_real_
    med_k5  <- if (nrow(df) > 0) median(df$k5_pct_change, na.rm = TRUE) else NA_real_
    value_box(
      title           = "Median District Shift",
      value           = fmt_signed_pct(med_all),
      showcase        = icon("building-columns"),
      showcase_layout = "top right",
      theme           = value_box_theme(bg = "#FBD1A2", fg = "#0F172A"),
      class           = "h-100 vbox-apricot",
      p(class = "mb-0 small", sprintf("Median K–5 shift: %s", fmt_signed_pct(med_k5)))
    )
  })

  output$vbox_state_closures <- renderUI({
    cl <- closures_log_df()
    value_box(
      title           = "ODE Logged Closures & Mergers",
      value           = comma(nrow(cl)),
      showcase        = icon("door-closed"),
      showcase_layout = "top right",
      theme           = value_box_theme(bg = "#7DCFB6", fg = "#0F172A"),
      class           = "h-100 vbox-mint",
      p(class = "mb-0 small", "Recorded across 2016–17 through 2025–26")
    )
  })

  output$state_scatter_header <- renderUI({
    sprintf("Oregon School Districts: Size vs. %% Enrollment Change (%s to 2025–26)",
            input$baseline_yr)
  })

  output$plot_state_scatter <- renderPlotly({
    plot_statewide_district_scatter(state_dist_summary(), baseline_yr = input$baseline_yr)
  })

  output$table_state_districts <- renderReactable({
    df <- state_dist_summary() |>
      select(
        District          = district_name_clean,
        County            = county,
        `Active Schools`  = active_schools,
        Baseline          = base_enrollment,
        `Fall 2025-26`    = curr_enrollment,
        `Change (#)`      = student_change,
        `Change (%)`      = pct_change,
        `K-5 Change (%)`  = k5_pct_change,
        `K minus Gr 12`   = k_minus_12
      )

    reactable(
      df,
      theme           = civic_table_theme,
      searchable      = TRUE,
      striped         = TRUE,
      highlight       = TRUE,
      defaultPageSize = 15,
      defaultSorted   = "Change (%)",
      columns = list(
        District         = colDef(minWidth = 200, style = list(fontWeight = 600)),
        County           = colDef(minWidth = 110),
        `Active Schools` = colDef(minWidth = 95, align = "center"),
        Baseline         = colDef(name = sprintf("Fall %s", input$baseline_yr),
                                  format = colFormat(separators = TRUE), minWidth = 95),
        `Fall 2025-26`   = colDef(format = colFormat(separators = TRUE), minWidth = 105),
        `Change (#)`     = colDef(
          minWidth = 95,
          cell = function(v) fmt_signed_int(v),
          style = function(v) list(
            color = if (is.na(v)) "#64748B" else if (v < 0) "#B91C1C" else "#0F766E",
            fontWeight = 600
          )
        ),
        `Change (%)`     = colDef(
          minWidth = 100,
          format = colFormat(percent = TRUE, digits = 1),
          style = function(v) list(
            color = if (is.na(v)) "#64748B" else if (v < 0) "#B91C1C" else "#0F766E",
            fontWeight = 600
          )
        ),
        `K-5 Change (%)` = colDef(minWidth = 115, format = colFormat(percent = TRUE, digits = 1)),
        `K minus Gr 12`  = colDef(minWidth = 110, cell = function(v) fmt_signed_int(v))
      )
    )
  })

  output$table_closures_log <- renderReactable({
    df <- closures_log_df() |>
      rename(
        `School Year`           = school_year,
        County                  = county,
        District                = district_name,
        School                  = school_name,
        Level                   = school_level,
        `Prior-Year Enrollment` = prior_year_enrollment,
        `Official ODE Note`     = ode_status_note
      )

    reactable(
      df,
      theme           = civic_table_theme,
      searchable      = TRUE,
      striped         = TRUE,
      highlight       = TRUE,
      defaultPageSize = 15,
      columns = list(
        `School Year`           = colDef(minWidth = 95),
        County                  = colDef(minWidth = 105),
        District                = colDef(minWidth = 180),
        School                  = colDef(minWidth = 210, style = list(fontWeight = 600)),
        Level                   = colDef(minWidth = 115),
        `Prior-Year Enrollment` = colDef(minWidth = 130, format = colFormat(separators = TRUE)),
        `Official ODE Note`     = colDef(minWidth = 240)
      )
    )
  })

  output$download_state_districts <- downloadHandler(
    filename = function() sprintf("oregon_districts_enrollment_comparison_%s_vs_2025-26.csv", input$baseline_yr),
    content  = function(file) write_csv(state_dist_summary(), file, na = "")
  )

  output$download_closures_log <- downloadHandler(
    filename = function() "oregon_ode_school_closures_mergers_2016_2026.csv",
    content  = function(file) write_csv(closures_log_df(), file, na = "")
  )
}

shinyApp(ui = ui, server = server)
