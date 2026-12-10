# ==============================================================================
# R/dashboard_helpers.R
# Pure tidyverse + ggplot2/plotly helper functions powering the Oregon School
# Enrollment & Community Transparency Shiny Dashboard (app.R).
#
# Keeping data transformations and chart builders in this standalone script makes
# it straightforward to inspect the calculations in RStudio, run unit checks, or
# customize thresholds and colors.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(forcats)
  library(rlang)
  library(scales)
  library(plotly)
})

# Civic editorial color palette (accessible, high-contrast)
PALETTE_LEVELS <- c(
  "Elementary"             = "#1D4ED8",  # Civic Blue
  "Middle"                 = "#0D9488",  # Teal
  "High"                   = "#334155",  # Deep Slate
  "Combined / Multi-Level" = "#7C3AED",  # Violet
  "District Program"       = "#94A3B8",  # Muted Slate
  "Unassigned / Inactive"  = "#CBD5E1"
)

PALETTE_GRADE_BANDS <- c(
  "Elementary (K–5)" = "#1D4ED8",  # Civic Blue
  "Middle (6–8)"     = "#0D9488",  # Teal
  "High (9–12)"      = "#334155"   # Deep Slate
)

PALETTE_RACE <- c(
  "White"                              = "#475569",
  "Hispanic / Latino"                  = "#D97706",
  "Multi-Racial"                       = "#0D9488",
  "Asian"                              = "#2563EB",
  "Black / African American"           = "#7C3AED",
  "American Indian / Alaska Native"    = "#DC2626",
  "Native Hawaiian / Pacific Islander" = "#0891B2"
)

# ------------------------------------------------------------------------------
# 1. Load Processed Datasets
# ------------------------------------------------------------------------------

load_dashboard_data <- function(processed_dir = file.path("data", "processed")) {
  rds_path   <- file.path(processed_dir, "ode_school_enrollment_panel.rds")
  csv_path   <- file.path(processed_dir, "ode_school_enrollment_panel.csv")
  grade_path <- file.path(processed_dir, "ode_school_enrollment_by_grade.csv")
  race_path  <- file.path(processed_dir, "ode_school_enrollment_by_race.csv")

  id_col_types <- cols(
    district_id = col_character(),
    school_id   = col_character(),
    .default    = col_guess()
  )

  panel <- if (file.exists(rds_path)) {
    readRDS(rds_path)
  } else {
    read_csv(csv_path, col_types = id_col_types, show_col_types = FALSE)
  }

  by_grade <- read_csv(
    grade_path,
    col_types = cols(
      district_id = col_character(),
      school_id   = col_character(),
      grade_code  = col_character(),
      .default    = col_guess()
    ),
    show_col_types = FALSE
  )
  by_race <- read_csv(race_path, col_types = id_col_types, show_col_types = FALSE)

  list(
    panel    = panel,
    by_grade = by_grade,
    by_race  = by_race
  )
}

# ------------------------------------------------------------------------------
# 2. Consistent Citizen-Friendly School Scope Filter
# ------------------------------------------------------------------------------
# Why this matters: Districts that sponsor statewide virtual charters or report
# district-level umbrella programs can look like they grew overall even while
# their neighborhood brick-and-mortar elementary schools lost 20%+ of students.

filter_school_scope <- function(df,
                                include_charter  = FALSE,
                                include_virtual  = FALSE,
                                include_programs = FALSE) {
  out <- df

  if (!include_virtual) {
    out <- out |> filter(!is_virtual)
  }

  if (!include_charter) {
    out <- out |> filter(!is_charter)
  }

  if (!include_programs) {
    # Exclude district/ESD umbrella program rows and private/LTCT out-of-district
    # placement rows (including pre-2025 closed placements that served multiple
    # sending districts or specialized treatment/hospital facilities)
    non_building_types <- c(
      "District", "ESD program", "Private",
      "Long Term Care and Treatment", "JDEP", "YCEP",
      "Hospital program", "Pediatric Nursing Facility", "Community College"
    )
    multi_district_ids <- out |>
      distinct(school_year, school_id, district_id) |>
      count(school_year, school_id) |>
      filter(n > 1L) |>
      pull(school_id) |>
      unique()

    if ("school_type" %in% names(out)) {
      out <- out |>
        filter(
          !is_district_program,
          !(school_type %in% non_building_types),
          !(school_id %in% multi_district_ids),
          !(school_type == "Not Reported (Pre-2025)" &
              str_detect(str_to_lower(school_name_clean),
                         "treatment|hospital|pediatric|nursing|detention|correctional|serendipity|park academy|adtp|boys & girls aid|morrison child"))
        )
    } else {
      out <- out |>
        filter(!is_district_program, !(school_id %in% multi_district_ids))
    }
  }

  out
}

# Format signed integers and percentages cleanly for citizen banners & tables
fmt_signed_int <- function(x) {
  ifelse(is.na(x), "N/A",
         ifelse(x > 0, paste0("+", comma(x)), comma(x)))
}

fmt_signed_pct <- function(x, accuracy = 0.1) {
  ifelse(is.na(x), "N/A",
         ifelse(x > 0,
                paste0("+", percent(x, accuracy = accuracy)),
                percent(x, accuracy = accuracy)))
}

# Lock Plotly axes and disable drag/pinch/scroll/double-click zooming across
# desktop & mobile while preserving hover/tap tooltips
finalize_plotly_no_zoom <- function(p) {
  p |>
    config(
      displayModeBar = FALSE,
      scrollZoom     = FALSE,
      doubleClick    = FALSE
    )
}

empty_locked_plot <- function(msg) {
  plotly_empty(type = "scatter", mode = "markers") |>
    layout(
      title    = msg,
      dragmode = FALSE,
      xaxis    = list(fixedrange = TRUE),
      yaxis    = list(fixedrange = TRUE)
    ) |>
    finalize_plotly_no_zoom()
}

# ------------------------------------------------------------------------------
# 3. View 1 Helpers: District Summary, Narrative Banner & Plots
# ------------------------------------------------------------------------------

compute_district_kpis <- function(panel_scoped, district_id_sel, baseline_yr = "2019-20") {
  d_df <- panel_scoped |>
    filter(district_id == district_id_sel, !is.na(total_enrollment))

  curr_yr <- "2025-26"
  base_df <- d_df |> filter(school_year == baseline_yr)
  curr_df <- d_df |> filter(school_year == curr_yr)

  enr_base <- sum(base_df$total_enrollment, na.rm = TRUE)
  enr_curr <- sum(curr_df$total_enrollment, na.rm = TRUE)
  enr_diff <- enr_curr - enr_base
  enr_pct  <- if (enr_base > 0) enr_diff / enr_base else NA_real_

  k5_base  <- sum(base_df$enrollment_k_05, na.rm = TRUE)
  k5_curr  <- sum(curr_df$enrollment_k_05, na.rm = TRUE)
  k5_diff  <- k5_curr - k5_base
  k5_pct   <- if (k5_base > 0) k5_diff / k5_base else NA_real_

  k_curr   <- sum(curr_df$grade_k, na.rm = TRUE)
  g12_curr <- sum(curr_df$grade_12, na.rm = TRUE)
  k_g12_gap <- k_curr - g12_curr
  k_g12_pct <- if (g12_curr > 0) k_g12_gap / g12_curr else NA_real_

  active_schools_curr <- sum(curr_df$total_enrollment > 0, na.rm = TRUE)

  list(
    district_name       = first(curr_df$district_name_clean) %||% first(d_df$district_name_clean) %||% "Selected District",
    county              = first(curr_df$county) %||% first(d_df$county) %||% "",
    baseline_yr         = baseline_yr,
    curr_yr             = curr_yr,
    enr_base            = enr_base,
    enr_curr            = enr_curr,
    enr_diff            = enr_diff,
    enr_pct             = enr_pct,
    k5_base             = k5_base,
    k5_curr             = k5_curr,
    k5_diff             = k5_diff,
    k5_pct              = k5_pct,
    k_curr              = k_curr,
    g12_curr            = g12_curr,
    k_g12_gap           = k_g12_gap,
    k_g12_pct           = k_g12_pct,
    active_schools_curr = active_schools_curr
  )
}

plot_district_level_trends <- function(panel_scoped, district_id_sel,
                                       metric_mode = "headcount",
                                       baseline_yr = "2019-20") {
  # Separate all schools (including multi-level K-8, 6-12, and K-12 schools)
  # into their exact Elementary (K-5), Middle (6-8), and High (9-12) components
  d_sub <- panel_scoped |>
    filter(district_id == district_id_sel, !is.na(total_enrollment)) |>
    group_by(school_year, fall_year) |>
    summarise(
      elem = sum(enrollment_k_05, na.rm = TRUE),
      mid  = sum(enrollment_06_08, na.rm = TRUE),
      high = sum(enrollment_09_12, na.rm = TRUE),
      .groups = "drop"
    )

  d_trend <- bind_rows(
    d_sub |> transmute(school_year, fall_year, level_band = "Elementary (K–5)", enrollment = elem),
    d_sub |> transmute(school_year, fall_year, level_band = "Middle (6–8)",     enrollment = mid),
    d_sub |> transmute(school_year, fall_year, level_band = "High (9–12)",      enrollment = high)
  ) |>
    filter(enrollment > 0) |>
    mutate(
      level_band = factor(level_band,
                          levels = c("Elementary (K–5)", "Middle (6–8)", "High (9–12)"))
    ) |>
    arrange(fall_year, level_band)

  if (nrow(d_trend) == 0) {
    return(empty_locked_plot("No schools match the current filter settings in this district."))
  }

  split_note_annotation <- list(
    list(
      x         = 0,
      y         = 1.07,
      xref      = "paper",
      yref      = "paper",
      text      = "<i>Note: Multi-level schools split into K–5, 6–8 & 9–12 levels.</i>",
      showarrow = FALSE,
      xanchor   = "left",
      yanchor   = "bottom",
      font      = list(size = 11, color = "#475569")
    )
  )

  if (metric_mode == "indexed") {
    base_lookup <- d_trend |>
      filter(school_year == baseline_yr) |>
      select(level_band, base_enr = enrollment)

    d_trend <- d_trend |>
      left_join(base_lookup, by = "level_band") |>
      filter(!is.na(base_enr), base_enr > 0) |>
      mutate(
        pct_vs_base = (enrollment - base_enr) / base_enr,
        hover_txt = sprintf(
          "<b>%s (%s)</b><br>Enrollment: %s<br>vs. %s: %s (%s)",
          level_band, school_year,
          comma(enrollment), baseline_yr,
          fmt_signed_int(enrollment - base_enr),
          fmt_signed_pct(pct_vs_base)
        )
      )

    p <- plot_ly(
      data = d_trend,
      x = ~school_year,
      y = ~(pct_vs_base * 100),
      color = ~level_band,
      colors = PALETTE_GRADE_BANDS,
      type = "scatter",
      mode = "lines+markers",
      opacity = 0.6,
      line = list(width = 3),
      marker = list(size = 8),
      text = ~hover_txt,
      hoverinfo = "text"
    ) |>
      layout(
        dragmode = FALSE,
        xaxis = list(title = "School Year (October 1 Count)", fixedrange = TRUE),
        yaxis = list(title = sprintf("%% Change vs. %s", baseline_yr),
                     ticksuffix = "%", zeroline = TRUE, zerolinecolor = "#94A3B8",
                     fixedrange = TRUE),
        annotations = split_note_annotation,
        legend = list(orientation = "h", y = -0.28, yanchor = "top", x = 0),
        hovermode = "x unified",
        margin = list(t = 34, r = 15, b = 95, l = 55)
      )
  } else {
    d_trend <- d_trend |>
      mutate(
        hover_txt = sprintf(
          "<b>%s (%s)</b><br>Students: %s",
          level_band, school_year, comma(enrollment)
        )
      )

    p <- plot_ly(
      data = d_trend,
      x = ~school_year,
      y = ~enrollment,
      color = ~level_band,
      colors = PALETTE_GRADE_BANDS,
      type = "scatter",
      mode = "lines+markers",
      opacity = 0.6,
      line = list(width = 3),
      marker = list(size = 8),
      text = ~hover_txt,
      hoverinfo = "text"
    ) |>
      layout(
        dragmode = FALSE,
        xaxis = list(title = "School Year (October 1 Count)", fixedrange = TRUE),
        yaxis = list(title = "Enrolled Students", separatethousands = TRUE,
                     fixedrange = TRUE),
        annotations = split_note_annotation,
        legend = list(orientation = "h", y = -0.28, yanchor = "top", x = 0),
        hovermode = "x unified",
        margin = list(t = 34, r = 15, b = 95, l = 60)
      )
  }

  finalize_plotly_no_zoom(p)
}

build_district_schools_comparison <- function(panel_scoped, district_id_sel,
                                              baseline_yr = "2019-20") {
  d_sch <- panel_scoped |>
    filter(district_id == district_id_sel)

  base_tbl <- d_sch |>
    filter(school_year == baseline_yr) |>
    select(school_id, base_enrollment = total_enrollment)

  curr_tbl <- d_sch |>
    filter(school_year == "2025-26") |>
    select(
      school_id, school_name_clean, school_level, school_level_simple,
      grade_span, school_type, is_charter, is_virtual,
      curr_enrollment = total_enrollment,
      enrollment_status_note,
      lowest_grade, highest_grade,
      starts_with("grade_")
    )

  # Full join so schools that closed between baseline_yr and 2025-26 are ALSO visible!
  meta_fallback <- d_sch |>
    arrange(fall_year) |>
    group_by(school_id) |>
    summarise(
      name_any   = last(school_name_clean),
      level_any  = last(school_level),
      simple_any = last(school_level_simple),
      span_any   = last(na.omit(grade_span)),
      type_any   = last(school_type),
      virt_any   = any(is_virtual),
      chrt_any   = any(is_charter),
      status_any = last(enrollment_status_note),
      .groups    = "drop"
    )

  grade_cols <- c("grade_k", sprintf("grade_%02d", 1:12))

  combined <- full_join(base_tbl, curr_tbl, by = "school_id") |>
    left_join(meta_fallback, by = "school_id") |>
    mutate(
      school_name_clean   = coalesce(school_name_clean, name_any),
      school_level        = coalesce(school_level, level_any),
      school_level_simple = coalesce(school_level_simple, simple_any),
      grade_span          = coalesce(grade_span, span_any, "N/A"),
      school_type         = coalesce(school_type, type_any),
      is_virtual          = coalesce(is_virtual, virt_any),
      is_charter          = coalesce(is_charter, chrt_any),
      status_display      = case_when(
        !is.na(curr_enrollment) & curr_enrollment > 0 ~ "Open (2025-26)",
        !is.na(enrollment_status_note) & enrollment_status_note != "Reported" ~ enrollment_status_note,
        is.na(curr_enrollment) & !is.na(base_enrollment) ~ "Closed / Not Listed in 2025-26",
        TRUE ~ coalesce(status_any, "Inactive")
      ),
      curr_for_calc = coalesce(curr_enrollment, 0L),
      student_change = case_when(
        !is.na(base_enrollment) & !is.na(curr_enrollment) ~ curr_enrollment - base_enrollment,
        !is.na(base_enrollment) & is.na(curr_enrollment)  ~ -base_enrollment,
        TRUE ~ NA_integer_
      ),
      pct_change = if_else(
        !is.na(base_enrollment) & base_enrollment > 0L & !is.na(student_change),
        student_change / base_enrollment,
        NA_real_
      )
    )

  # Calculate average students per active grade in 2025-26
  active_grade_counts <- combined |>
    select(any_of(grade_cols)) |>
    as.matrix()
  n_grades_served <- apply(!is.na(active_grade_counts) & active_grade_counts > 0, 1, sum)

  combined |>
    mutate(
      grades_served_2526   = if_else(n_grades_served > 0L, n_grades_served, NA_integer_),
      avg_students_per_grd = if_else(
        !is.na(curr_enrollment) & curr_enrollment > 0L & !is.na(grades_served_2526),
        round(curr_enrollment / grades_served_2526, 1),
        NA_real_
      )
    ) |>
    select(
      school_id, school_name_clean, school_level, school_level_simple,
      grade_span, school_type, is_charter, is_virtual,
      base_enrollment, curr_enrollment, student_change, pct_change,
      avg_students_per_grd, status_display
    ) |>
    filter(!is.na(base_enrollment) | !is.na(curr_enrollment)) |>
    arrange(school_name_clean)
}

plot_district_school_changes <- function(sch_comp_df, baseline_yr = "2019-20") {
  df_plot <- sch_comp_df |>
    filter(!is.na(pct_change)) |>
    arrange(pct_change, student_change) |>
    # If a very large district (like Portland SD 1J with 80+ schools) is selected,
    # cap visual height cleanly or show top/bottom 35 while table shows all
    mutate(
      short_name = str_trunc(school_name_clean, 34),
      hover_txt = sprintf(
        "<b>%s</b> (%s, Grades %s)<br>%s: %s students<br>2025-26: %s students<br>Change: <b>%s (%s)</b><br>Avg Students/Grade (2025-26): %s<br>Status: %s",
        school_name_clean, school_level, grade_span,
        baseline_yr, comma(base_enrollment),
        ifelse(is.na(curr_enrollment), "0 (Closed)", comma(curr_enrollment)),
        fmt_signed_int(student_change), fmt_signed_pct(pct_change),
        ifelse(is.na(avg_students_per_grd), "N/A", avg_students_per_grd),
        status_display
      )
    )

  if (nrow(df_plot) == 0) {
    return(empty_locked_plot("No schools with baseline comparison data."))
  }

  if (nrow(df_plot) > 35) {
    # Show the 25 steepest declines and 10 largest gains for readability in large districts
    df_plot <- bind_rows(
      slice_head(df_plot, n = 25),
      slice_tail(df_plot, n = 10)
    ) |>
      distinct(school_id, .keep_all = TRUE) |>
      arrange(pct_change)
  }

  df_plot <- df_plot |>
    mutate(
      unique_label = make.unique(short_name, sep = " "),
      unique_label = factor(unique_label, levels = rev(unique_label))
    )

  plot_ly(
    data = df_plot,
    x = ~(pct_change * 100),
    y = ~unique_label,
    color = ~school_level_simple,
    colors = PALETTE_LEVELS,
    type = "bar",
    orientation = "h",
    opacity = 0.6,
    hovertext = ~hover_txt,
    textposition = "none",
    hovertemplate = "%{hovertext}<extra></extra>"
  ) |>
    layout(
      dragmode = FALSE,
      xaxis = list(title = sprintf("%% Enrollment Change (%s to 2025-26)", baseline_yr),
                   ticksuffix = "%", zeroline = TRUE, zerolinewidth = 2,
                   zerolinecolor = "#475569", fixedrange = TRUE),
      yaxis = list(title = "", tickfont = list(size = 11), fixedrange = TRUE),
      legend = list(orientation = "h", y = -0.26, yanchor = "top", x = 0),
      margin = list(t = 15, r = 20, b = 95, l = 190)
    ) |>
    finalize_plotly_no_zoom()
}

# ------------------------------------------------------------------------------
# 4. View 2 Helpers: Cohort Wave (Kindergarten vs Grade 12 & Grade Heatmap)
# ------------------------------------------------------------------------------

plot_k_vs_g12_gap <- function(panel_scoped, scope_district_id = "STATEWIDE") {
  df <- if (scope_district_id == "STATEWIDE") {
    panel_scoped
  } else {
    panel_scoped |> filter(district_id == scope_district_id)
  }

  yr_summary <- df |>
    filter(!is.na(total_enrollment)) |>
    group_by(school_year, fall_year) |>
    summarise(
      grade_k  = sum(grade_k, na.rm = TRUE),
      grade_12 = sum(grade_12, na.rm = TRUE),
      gap      = grade_k - grade_12,
      .groups  = "drop"
    ) |>
    arrange(fall_year)

  if (nrow(yr_summary) == 0 || sum(yr_summary$grade_k + yr_summary$grade_12) == 0) {
    return(empty_locked_plot("No K or Grade 12 enrollment for current selection."))
  }

  plot_ly(yr_summary, x = ~school_year) |>
    add_trace(
      y = ~grade_12,
      name = "Graduating Seniors (Grade 12)",
      type = "scatter",
      mode = "lines+markers",
      line = list(color = "rgba(51, 65, 85, 0.6)", width = 3),
      marker = list(color = "rgba(51, 65, 85, 0.6)", size = 8),
      hovertemplate = "<b>Grade 12 (%{x}):</b> %{y:,} students<extra></extra>"
    ) |>
    add_trace(
      y = ~grade_k,
      name = "Incoming Kindergartners (Grade K)",
      type = "scatter",
      mode = "lines+markers",
      fill = "tonexty",
      fillcolor = "rgba(217, 119, 6, 0.14)",
      line = list(color = "rgba(217, 119, 6, 0.6)", width = 3),
      marker = list(color = "rgba(217, 119, 6, 0.6)", size = 8),
      text = ~sprintf(
        "<b>Kindergarten (%s):</b> %s students<br><b>Replacement Gap (K minus 12):</b> %s students",
        school_year, comma(grade_k), fmt_signed_int(gap)
      ),
      hovertemplate = "%{text}<extra></extra>"
    ) |>
    layout(
      dragmode = FALSE,
      xaxis = list(title = "School Year", fixedrange = TRUE),
      yaxis = list(title = "Students per Cohort", separatethousands = TRUE, fixedrange = TRUE),
      legend = list(orientation = "h", y = -0.22, yanchor = "top", x = 0),
      hovermode = "x unified",
      margin = list(t = 15, r = 20, b = 80, l = 65)
    ) |>
    finalize_plotly_no_zoom()
}

plot_grade_staircase <- function(by_grade_scoped,
                                 scope_district_id = "STATEWIDE",
                                 baseline_yr = "2019-20",
                                 mode = "headcount") {
  df <- if (scope_district_id == "STATEWIDE") {
    by_grade_scoped
  } else {
    by_grade_scoped |> filter(district_id == scope_district_id)
  }

  grd_yr <- df |>
    filter(school_year %in% c(baseline_yr, "2025-26")) |>
    group_by(school_year, grade_order, grade_band) |>
    summarise(students = sum(student_count, na.rm = TRUE), .groups = "drop")

  if (nrow(grd_yr) == 0 || sum(grd_yr$students) == 0) {
    return(empty_locked_plot("No grade-level data for current selection."))
  }

  # Compact mobile-friendly labels ("Grade K", "Grade 1" .. "Grade 12")
  # Ordered so Grade K sits at the top and Grade 12 sits at the bottom
  all_grades <- tibble(
    grade_order   = 0:12,
    grade_short   = c("Grade K", paste("Grade", 1:12)),
    grade_band_ui = case_when(
      grade_order <= 5L ~ "Elementary (K–5)",
      grade_order <= 8L ~ "Middle (6–8)",
      TRUE              ~ "High (9–12)"
    )
  )

  base_df <- grd_yr |>
    filter(school_year == baseline_yr) |>
    select(grade_order, base_students = students)

  curr_df <- grd_yr |>
    filter(school_year == "2025-26") |>
    select(grade_order, curr_students = students)

  stair_df <- all_grades |>
    left_join(base_df, by = "grade_order") |>
    left_join(curr_df, by = "grade_order") |>
    mutate(
      base_students = coalesce(base_students, 0L),
      curr_students = coalesce(curr_students, 0L),
      diff_students = curr_students - base_students,
      pct_change    = if_else(base_students > 0L,
                              diff_students / base_students * 100,
                              NA_real_),
      grade_short   = factor(grade_short, levels = rev(all_grades$grade_short)),
      grade_band_ui = factor(grade_band_ui,
                             levels = c("Elementary (K–5)", "Middle (6–8)", "High (9–12)"))
    )

  if (mode == "pct_change") {
    stair_plot <- stair_df |>
      filter(!is.na(pct_change)) |>
      mutate(
        hover_txt = sprintf(
          "<b>%s</b> (%s)<br>Fall %s: %s students<br>Fall 2025–26: %s students<br>Change: <b>%s (%+.1f%%)</b>",
          grade_short, grade_band_ui,
          baseline_yr, comma(base_students),
          comma(curr_students),
          fmt_signed_int(diff_students), pct_change
        )
      )

    p <- plot_ly(
      data = stair_plot,
      x = ~pct_change,
      y = ~grade_short,
      color = ~grade_band_ui,
      colors = PALETTE_GRADE_BANDS,
      type = "bar",
      orientation = "h",
      opacity = 0.6,
      hovertext = ~hover_txt,
      textposition = "none",
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
      layout(
        dragmode = FALSE,
        xaxis = list(
          title = sprintf("%% Change vs. Fall %s", baseline_yr),
          ticksuffix = "%",
          zeroline = TRUE,
          zerolinewidth = 2,
          zerolinecolor = "#475569",
          fixedrange = TRUE
        ),
        yaxis = list(title = "", fixedrange = TRUE),
        legend = list(orientation = "h", y = -0.18, yanchor = "top", x = 0),
        margin = list(t = 15, r = 18, b = 85, l = 78)
      )
  } else {
    stair_df <- stair_df |>
      mutate(
        pct_str = ifelse(is.na(pct_change), "N/A", sprintf("%+.1f%%", pct_change)),
        hover_curr = sprintf(
          "<b>%s — Fall 2025–26</b><br>2025–26 Students: <b>%s</b><br>%s Baseline: %s<br>Change: %s (%s)",
          grade_short, comma(curr_students),
          baseline_yr, comma(base_students),
          fmt_signed_int(diff_students), pct_str
        ),
        hover_base = sprintf(
          "<b>%s — Fall %s (Baseline)</b><br>%s Students: <b>%s</b><br>2025–26 Students: %s",
          grade_short, baseline_yr,
          baseline_yr, comma(base_students),
          comma(curr_students)
        )
      )

    p <- plot_ly(data = stair_df, y = ~grade_short) |>
      add_trace(
        x = ~base_students,
        name = sprintf("Fall %s (Baseline)", baseline_yr),
        type = "bar",
        orientation = "h",
        opacity = 0.6,
        marker = list(color = "#94A3B8"),
        hovertext = ~hover_base,
        textposition = "none",
        hovertemplate = "%{hovertext}<extra></extra>"
      ) |>
      add_trace(
        x = ~curr_students,
        name = "Fall 2025–26 (Current)",
        type = "bar",
        orientation = "h",
        opacity = 0.6,
        marker = list(color = "#1D4ED8"),
        hovertext = ~hover_curr,
        textposition = "none",
        hovertemplate = "%{hovertext}<extra></extra>"
      ) |>
      layout(
        dragmode = FALSE,
        barmode = "group",
        xaxis = list(
          title = "Enrolled Students by Grade",
          separatethousands = TRUE,
          rangemode = "tozero",
          fixedrange = TRUE
        ),
        yaxis = list(title = "", fixedrange = TRUE),
        legend = list(orientation = "h", y = -0.18, yanchor = "top", x = 0),
        margin = list(t = 15, r = 18, b = 85, l = 78)
      )
  }

  finalize_plotly_no_zoom(p)
}

# ------------------------------------------------------------------------------
# 5. View 3 Helpers: Inside a School & Merger / Neighbor Comparator
# ------------------------------------------------------------------------------

plot_school_comparator_trends <- function(panel_df, district_id_sel, school_ids_sel) {
  df <- panel_df |>
    filter(district_id == district_id_sel,
           school_id %in% school_ids_sel,
           !is.na(total_enrollment)) |>
    arrange(fall_year)

  if (nrow(df) == 0) {
    return(empty_locked_plot("Select at least one school to view its 10-year enrollment history."))
  }

  df <- df |>
    mutate(
      hover_txt = sprintf(
        "<b>%s (%s)</b><br>Total Enrollment: %s<br>Grades Served: %s",
        school_name_clean, school_year, comma(total_enrollment),
        coalesce(grade_span, "N/A")
      )
    )

  plot_ly(
    data = df,
    x = ~school_year,
    y = ~total_enrollment,
    color = ~school_name_clean,
    colors = c("#1D4ED8", "#D97706", "#0D9488", "#7C3AED"),
    type = "scatter",
    mode = "lines+markers",
    opacity = 0.6,
    line = list(width = 3),
    marker = list(size = 8),
    text = ~hover_txt,
    hovertemplate = "%{text}<extra></extra>"
  ) |>
    layout(
      dragmode = FALSE,
      xaxis = list(title = "School Year", fixedrange = TRUE),
      yaxis = list(title = "Total Students", separatethousands = TRUE,
                   rangemode = "tozero", fixedrange = TRUE),
      legend = list(orientation = "h", y = -0.22, yanchor = "top", x = 0),
      hovermode = "x unified",
      margin = list(t = 15, r = 15, b = 85, l = 60)
    ) |>
    finalize_plotly_no_zoom()
}

plot_school_grade_bars <- function(by_grade_df, district_id_sel, school_ids_sel,
                                   show_combined = TRUE) {
  df <- by_grade_df |>
    filter(district_id == district_id_sel,
           school_id %in% school_ids_sel,
           school_year == "2025-26")

  if (nrow(df) == 0 || sum(df$student_count, na.rm = TRUE) == 0) {
    return(empty_locked_plot("No active 2025-26 grade counts for selected school(s)."))
  }

  # Restrict x-axis to grades where at least one selected school has >0 students
  active_orders <- df |>
    group_by(grade_order) |>
    summarise(tot = sum(student_count, na.rm = TRUE), .groups = "drop") |>
    filter(tot > 0) |>
    pull(grade_order)

  min_ord <- min(active_orders)
  max_ord <- max(active_orders)

  df_trim <- df |>
    filter(grade_order >= min_ord, grade_order <= max_ord) |>
    mutate(grade_code = fct_reorder(grade_code, grade_order))

  if (show_combined && length(unique(df_trim$school_id)) > 1L) {
    comb <- df_trim |>
      group_by(grade_code, grade_label, grade_order) |>
      summarise(student_count = sum(student_count, na.rm = TRUE), .groups = "drop") |>
      mutate(school_name_clean = "Combined (If Consolidated)")
    df_trim <- bind_rows(df_trim, comb)
  }

  max_y <- max(c(df_trim$student_count, 52), na.rm = TRUE) * 1.12

  p <- plot_ly(
    data = df_trim,
    x = ~grade_code,
    y = ~student_count,
    color = ~school_name_clean,
    colors = c("#1D4ED8", "#D97706", "#0D9488", "#0F172A"),
    type = "bar",
    opacity = 0.6,
    hovertemplate = "<b>%{fullData.name}</b><br>Grade %{x}: %{y:,} students<extra></extra>"
  ) |>
    layout(
      dragmode = FALSE,
      barmode = "group",
      xaxis = list(title = "Grade Level (2025-26)", fixedrange = TRUE),
      yaxis = list(title = "Students in Grade", range = c(0, max_y), fixedrange = TRUE),
      shapes = list(
        list(
          type = "line",
          x0 = 0, x1 = 1, xref = "paper",
          y0 = 45, y1 = 45,
          line = list(color = "#475569", width = 2, dash = "dot")
        )
      ),
      legend = list(orientation = "h", y = -0.22, yanchor = "top", x = 0),
      margin = list(t = 15, r = 15, b = 85, l = 55)
    ) |>
    finalize_plotly_no_zoom()

  p
}

plot_school_demographics_compare <- function(by_race_df, district_id_sel, school_ids_sel) {
  d_year <- by_race_df |>
    filter(district_id == district_id_sel, school_year == "2025-26")

  sch_df <- d_year |>
    filter(school_id %in% school_ids_sel) |>
    group_by(entity = school_name_clean, race_ethnicity) |>
    summarise(students = sum(student_count, na.rm = TRUE), .groups = "drop")

  if (nrow(sch_df) == 0 || sum(sch_df$students) == 0) {
    return(empty_locked_plot("No 2025-26 demographic counts for selected school(s)."))
  }

  dist_avg <- d_year |>
    group_by(race_ethnicity) |>
    summarise(students = sum(student_count, na.rm = TRUE), .groups = "drop") |>
    mutate(entity = "District Overall (2025-26)")

  blocks <- list(sch_df, dist_avg)

  if (length(unique(school_ids_sel)) > 1L) {
    comb_df <- sch_df |>
      group_by(race_ethnicity) |>
      summarise(students = sum(students, na.rm = TRUE), .groups = "drop") |>
      mutate(entity = "Combined Schools (If Consolidated)")
    blocks <- list(sch_df, comb_df, dist_avg)
  }

  plot_df <- bind_rows(blocks) |>
    group_by(entity) |>
    mutate(
      total = sum(students, na.rm = TRUE),
      share = if_else(total > 0, students / total * 100, 0)
    ) |>
    ungroup() |>
    mutate(
      race_ethnicity = factor(race_ethnicity, levels = names(PALETTE_RACE)),
      hover_txt = sprintf(
        "<b>%s</b><br>%s: %.1f%% (%s of %s students)",
        entity, race_ethnicity, share, comma(students), comma(total)
      )
    )

  plot_ly(
    data = plot_df,
    x = ~share,
    y = ~entity,
    color = ~race_ethnicity,
    colors = PALETTE_RACE,
    type = "bar",
    orientation = "h",
    opacity = 0.6,
    hovertext = ~hover_txt,
    textposition = "none",
    hovertemplate = "%{hovertext}<extra></extra>"
  ) |>
    layout(
      dragmode = FALSE,
      barmode = "stack",
      xaxis = list(title = "Share of Enrolled Students (2025-26)", ticksuffix = "%",
                   range = c(0, 100), fixedrange = TRUE),
      yaxis = list(title = "", fixedrange = TRUE),
      legend = list(orientation = "h", y = -0.32, yanchor = "top", x = 0),
      margin = list(t = 15, r = 20, b = 120, l = 215)
    ) |>
    finalize_plotly_no_zoom()
}

# ------------------------------------------------------------------------------
# 6. View 4 Helpers: Statewide District Context & 10-Year Closures Log
# ------------------------------------------------------------------------------

build_statewide_district_summary <- function(panel_scoped,
                                             baseline_yr = "2019-20",
                                             min_size = 10) {
  d_only <- panel_scoped |>
    filter(district_type == "School District", !is.na(total_enrollment))

  base <- d_only |>
    filter(school_year == baseline_yr) |>
    group_by(district_id) |>
    summarise(
      base_enrollment = sum(total_enrollment, na.rm = TRUE),
      base_k5         = sum(enrollment_k_05, na.rm = TRUE),
      .groups         = "drop"
    )

  curr <- d_only |>
    filter(school_year == "2025-26") |>
    group_by(district_id, district_name_clean, county) |>
    summarise(
      curr_enrollment = sum(total_enrollment, na.rm = TRUE),
      curr_k5         = sum(enrollment_k_05, na.rm = TRUE),
      active_schools  = sum(total_enrollment > 0, na.rm = TRUE),
      grade_k         = sum(grade_k, na.rm = TRUE),
      grade_12        = sum(grade_12, na.rm = TRUE),
      .groups         = "drop"
    )

  joined <- inner_join(curr, base, by = "district_id")
  n_censored_under_10 <- sum(joined$base_enrollment < 10, na.rm = TRUE)

  # Always censor districts with < 10 students at baseline
  effective_min <- max(10, min_size)

  out <- joined |>
    filter(base_enrollment >= effective_min) |>
    mutate(
      student_change = curr_enrollment - base_enrollment,
      pct_change     = student_change / base_enrollment,
      k5_pct_change  = if_else(base_k5 > 0, (curr_k5 - base_k5) / base_k5, NA_real_),
      k_minus_12     = grade_k - grade_12
    ) |>
    arrange(pct_change)

  attr(out, "n_censored_under_10") <- n_censored_under_10
  out
}

plot_statewide_district_scatter <- function(dist_sum_df, baseline_yr = "2019-20") {
  if (nrow(dist_sum_df) == 0) {
    return(empty_locked_plot("No districts match the selected District Size filter."))
  }

  n_cens <- attr(dist_sum_df, "n_censored_under_10") %||% 0L
  censor_note <- if (n_cens > 0L) {
    sprintf(
      "<i>Note: School districts with fewer than 10 students in %s (%d districts) are censored.</i>",
      baseline_yr, n_cens
    )
  } else {
    sprintf(
      "<i>Note: School districts with fewer than 10 students in %s are censored.</i>",
      baseline_yr
    )
  }

  df <- dist_sum_df |>
    mutate(
      trend_group = if_else(pct_change < 0, "Declining Enrollment", "Stable or Growing"),
      hover_txt = sprintf(
        "<b>%s</b> (%s County)<br>%s: %s students<br>2025-26: %s students<br>Overall Change: <b>%s (%s)</b><br>Elementary (K-5) Change: %s<br>2025-26 Active Schools: %d",
        district_name_clean, county,
        baseline_yr, comma(base_enrollment),
        comma(curr_enrollment),
        fmt_signed_int(student_change), fmt_signed_pct(pct_change),
        fmt_signed_pct(k5_pct_change),
        active_schools
      )
    )

  plot_ly(
    data = df,
    x = ~curr_enrollment,
    y = ~(pct_change * 100),
    color = ~trend_group,
    colors = c("Declining Enrollment" = "#C2410C", "Stable or Growing" = "#0D9488"),
    type = "scatter",
    mode = "markers",
    marker = list(size = 10, opacity = 0.6, line = list(width = 1, color = "#FFFFFF")),
    text = ~hover_txt,
    hovertemplate = "%{text}<extra></extra>"
  ) |>
    layout(
      dragmode = FALSE,
      xaxis = list(title = "2025-26 District Enrollment (Log Scale)", type = "log",
                   fixedrange = TRUE),
      yaxis = list(title = sprintf("%% Change (%s to 2025-26)", baseline_yr),
                   ticksuffix = "%", zeroline = TRUE, zerolinewidth = 2,
                   zerolinecolor = "#475569", fixedrange = TRUE),
      annotations = list(
        list(
          x         = 0,
          y         = 1.07,
          xref      = "paper",
          yref      = "paper",
          text      = censor_note,
          showarrow = FALSE,
          xanchor   = "left",
          yanchor   = "bottom",
          font      = list(size = 11.5, color = "#475569")
        )
      ),
      legend = list(orientation = "h", y = -0.20, yanchor = "top", x = 0),
      margin = list(t = 36, r = 20, b = 80, l = 60)
    ) |>
    finalize_plotly_no_zoom()
}

extract_closures_and_mergers_log <- function(panel_df, county_filter = "ALL") {
  out <- panel_df |>
    filter(
      str_detect(str_to_lower(enrollment_status_note), "closed|merg|convert|tuition") |
        str_detect(str_to_lower(prior_year_status_note), "closed|merg")
    )

  if (county_filter != "ALL") {
    out <- out |> filter(county == county_filter)
  }

  out |>
    transmute(
      school_year,
      county,
      district_name = district_name_clean,
      school_name   = school_name_clean,
      school_level,
      prior_year_enrollment = prior_year_total_enrollment,
      ode_status_note = if_else(
        enrollment_status_note != "Reported",
        enrollment_status_note,
        prior_year_status_note
      )
    ) |>
    arrange(desc(school_year), county, district_name, school_name)
}
