# ==============================================================================
# 02_clean_ode_enrollment.R
# Combines and cleans 10 years (2016-17 through 2025-26) of Oregon Department
# of Education (ODE) Fall Membership school-level enrollment reports using
# tidyverse.
#
# Key ODE schema & data quirks handled transparently:
#   1. Worksheet names shift across years: e.g. "School (16-17)",
#      "School 2021-22", "School 20252026" (and similarly for District/Statewide).
#   2. Institution ID & name headers vary across years:
#      - "Attending District Institution ID", "Attending District Institutional ID",
#        "District Institution ID" (and omitted from the School tab in 2025-26,
#        recovered by joining the annual District tab + historical ID lookup for
#        "Oregon Department of Education" = 2336).
#      - "Attending School Institution ID", "Attending School Institutional ID",
#        "Attending School ID", "School Institution ID".
#   3. Non-numeric status strings appear inside enrollment columns ("Closed",
#      "Opened mid-year", "Merged...", "Change of Admin...", "-", "--").
#      - Status notes are preserved in `enrollment_status_note`.
#      - In 2018-19, ODE formatted zero counts in grade/race columns as "-" even
#        when Total Enrollment was positive; when `total_enrollment` is present,
#        "-" / "--" in grade and race count columns are converted to 0L. When
#        `total_enrollment` itself is missing/closed, counts remain NA.
#   4. In 2024-25, 6 (district_id, school_id) pairs were split across two rows
#      (one row holding prior-year 2023-24 enrollment and "-"/"Closed" for
#      2024-25, and a second row holding active 2024-25 enrollment). These are
#      reconciled into single unique (school_year, district_id, school_id) rows.
#   5. Adds explicit District indicators (`county`, `district_id`,
#      `district_name`, `district_name_clean`, `district_type`) and School-Level
#      indicators (`institution_level`, `is_district_program`, `school_level`,
#      `school_level_simple`, `grade_span`, `school_type`, `is_charter`,
#      `is_virtual`).
#
# Outputs written to data/processed/:
#   - ode_school_enrollment_panel.csv  (& .rds): 1 row per school_year x district x school
#   - ode_school_enrollment_by_grade.csv       : Tidy long grade counts (K-12)
#   - ode_school_enrollment_by_race.csv        : Tidy long race/ethnicity counts & shares
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(janitor)
})

raw_dir <- file.path("data", "raw")
out_dir <- file.path("data", "processed")
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

# ------------------------------------------------------------------------------
# 1. Helper functions for normalizing dynamic ODE sheet & column names
# ------------------------------------------------------------------------------

find_sheet <- function(sheets, pattern) {
  hit <- sheets[str_detect(str_to_lower(str_squish(sheets)), pattern)]
  if (length(hit) == 0) {
    stop(sprintf("Could not find worksheet matching '%s' in: %s",
                 pattern, paste(sheets, collapse = ", ")))
  }
  hit[[1]]
}

# Strip leading school-year prefixes like "2016-17 ", "2023-2024 ", "2022-23Multi-Racial"
strip_year_prefix <- function(col_names) {
  col_names |>
    str_replace_all("[\r\n]+", " ") |>
    str_squish() |>
    str_replace("^\\d{4}-\\d{2,4}\\s*", "") |>
    str_squish()
}

# Parse integer count column safely
parse_count_raw <- function(x) {
  x_trim <- str_squish(as.character(x))
  suppressWarnings(as.integer(round(as.numeric(x_trim))))
}

# Parse proportion/share column safely
parse_share_raw <- function(x) {
  x_trim <- str_squish(as.character(x))
  suppressWarnings(as.numeric(x_trim))
}

# Read and standardize the annual District tab (used for County + District ID join
# and district-level reconciliation checks)
read_ode_district_year <- function(path, fall_yr) {
  spring_yr   <- fall_yr + 1L
  school_year <- sprintf("%d-%02d", fall_yr, spring_yr %% 100L)
  sheets      <- excel_sheets(path)
  dist_sheet  <- find_sheet(sheets, "^district")

  raw_df <- read_excel(path, sheet = dist_sheet, col_types = "text") |>
    # Identify the 2 total enrollment columns in positional order (prior year, current year)
    (\(df) {
      tot_idx <- which(str_detect(str_to_lower(names(df)), "total\\s+enrollment"))
      names(df)[tot_idx[1]] <- "prior_year_total_enrollment"
      names(df)[tot_idx[2]] <- "district_total_enrollment"
      df
    })()

  names(raw_df) <- strip_year_prefix(names(raw_df)) |> make_clean_names()

  # Harmonize ID and Name columns
  id_col   <- intersect(names(raw_df), c("attending_district_institution_id",
                                         "attending_district_institutional_id",
                                         "district_institution_id"))[1]
  name_col <- intersect(names(raw_df), c("district_name", "district"))[1]

  raw_df |>
    transmute(
      school_year               = school_year,
      fall_year                 = fall_yr,
      county                    = str_squish(county),
      district_id               = str_squish(.data[[id_col]]),
      district_name             = str_squish(.data[[name_col]]),
      district_total_enrollment = parse_count_raw(district_total_enrollment)
    ) |>
    filter(!is.na(district_id), district_id != "")
}

# Read and standardize the annual School tab
read_ode_school_year <- function(path, fall_yr) {
  spring_yr   <- fall_yr + 1L
  school_year <- sprintf("%d-%02d", fall_yr, spring_yr %% 100L)
  sheets      <- excel_sheets(path)
  sch_sheet   <- find_sheet(sheets, "^school")

  raw_df <- read_excel(path, sheet = sch_sheet, col_types = "text") |>
    (\(df) {
      tot_idx <- which(str_detect(str_to_lower(names(df)), "total\\s+enrollment"))
      if (length(tot_idx) != 2) {
        stop(sprintf("Expected 2 Total Enrollment columns in %s (%s), found %d",
                     basename(path), sch_sheet, length(tot_idx)))
      }
      names(df)[tot_idx[1]] <- "prior_year_total_enrollment_raw"
      names(df)[tot_idx[2]] <- "total_enrollment_raw"
      df
    })()

  # Strip year prefixes (e.g. "2024-25 % Multi-Racial" -> "percent_multi_racial")
  cleaned_headers <- strip_year_prefix(names(raw_df)) |>
    str_replace("^%\\s*", "pct_") |>
    make_clean_names()
  names(raw_df) <- cleaned_headers

  # Map flexible column names across the 10-year span
  pick_col <- function(candidates, required = TRUE) {
    hit <- intersect(candidates, names(raw_df))
    if (length(hit) == 0) {
      if (required) {
        stop(sprintf("Missing required column (%s) in %s. Available: %s",
                     paste(candidates, collapse = "/"), basename(path),
                     paste(names(raw_df), collapse = ", ")))
      }
      return(rep(NA_character_, nrow(raw_df)))
    }
    raw_df[[hit[1]]]
  }

  tibble(
    school_year                     = school_year,
    fall_year                       = fall_yr,
    spring_year                     = spring_yr,
    district_id_raw                 = str_squish(pick_col(c(
      "attending_district_institution_id",
      "attending_district_institutional_id",
      "district_institution_id"
    ), required = FALSE)),
    district_name                   = str_squish(pick_col(c("district_name", "district"))),
    school_id                       = str_squish(pick_col(c(
      "attending_school_institution_id",
      "attending_school_institutional_id",
      "attending_school_id",
      "school_institution_id"
    ))),
    school_name                     = str_squish(pick_col(c("school_name", "school"))),
    school_type_reported            = str_squish(pick_col(c("school_type"), required = FALSE)),
    virtual_reported                = str_squish(pick_col(c("virtual"), required = FALSE)),
    prior_year_total_enrollment_raw = str_squish(pick_col(c("prior_year_total_enrollment_raw"))),
    total_enrollment_raw            = str_squish(pick_col(c("total_enrollment_raw"))),

    # Race / Ethnicity counts & shares
    n_aian_raw        = pick_col(c("american_indian_alaska_native")),
    pct_aian_raw      = pick_col(c("pct_american_indian_alaska_native")),
    n_asian_raw       = pick_col(c("asian")),
    pct_asian_raw     = pick_col(c("pct_asian")),
    n_nhpi_raw        = pick_col(c("native_hawaiian_pacific_islander")),
    pct_nhpi_raw      = pick_col(c("pct_native_hawaiian_pacific_islander")),
    n_black_raw       = pick_col(c("black_african_american")),
    pct_black_raw     = pick_col(c("pct_black_african_american")),
    n_hispanic_raw    = pick_col(c("hispanic_latino")),
    pct_hispanic_raw  = pick_col(c("pct_hispanic_latino")),
    n_white_raw       = pick_col(c("white")),
    pct_white_raw     = pick_col(c("pct_white")),
    n_multiracial_raw = pick_col(c("multiracial", "multi_racial")),
    pct_multiracial_raw = pick_col(c("pct_multiracial", "pct_multi_racial")),

    # Gender counts & shares (reported by ODE at school level in 2016-17 & 2017-18 only)
    n_male_raw        = pick_col(c("male"), required = FALSE),
    pct_male_raw      = pick_col(c("pct_male"), required = FALSE),
    n_female_raw      = pick_col(c("female"), required = FALSE),
    pct_female_raw    = pick_col(c("pct_female"), required = FALSE),

    # Grade-level counts (K through 12)
    grade_k_raw       = pick_col(c("kindergarten")),
    grade_01_raw      = pick_col(c("grade_one")),
    grade_02_raw      = pick_col(c("grade_two")),
    grade_03_raw      = pick_col(c("grade_three")),
    grade_04_raw      = pick_col(c("grade_four")),
    grade_05_raw      = pick_col(c("grade_five")),
    grade_06_raw      = pick_col(c("grade_six")),
    grade_07_raw      = pick_col(c("grade_seven")),
    grade_08_raw      = pick_col(c("grade_eight")),
    grade_09_raw      = pick_col(c("grade_nine")),
    grade_10_raw      = pick_col(c("grade_ten")),
    grade_11_raw      = pick_col(c("grade_eleven")),
    grade_12_raw      = pick_col(c("grade_twelve"))
  ) |>
    filter(!is.na(school_id), school_id != "")
}

# ------------------------------------------------------------------------------
# 2. Read all 10 workbooks (2016-17 through 2025-26)
# ------------------------------------------------------------------------------

start_years <- 2016:2025

file_manifest <- tibble(
  fall_year = start_years,
  file_path = file.path(
    raw_dir,
    sprintf("fallmembershipreport_%d%d.xlsx", start_years, start_years + 1L)
  )
)

missing_files <- file_manifest |> filter(!file.exists(file_path))
if (nrow(missing_files) > 0) {
  stop("Missing raw Excel files. Run R/01_download_ode_enrollment.R first:\n",
       paste(missing_files$file_path, collapse = "\n"))
}

message("Reading District and School tabs across 10 workbooks...")
districts_all <- map2_dfr(file_manifest$file_path, file_manifest$fall_year,
                          read_ode_district_year)
schools_raw   <- map2_dfr(file_manifest$file_path, file_manifest$fall_year,
                          read_ode_school_year)

# ------------------------------------------------------------------------------
# 3. Recover missing District IDs (2025-26) and attach County to every school
# ------------------------------------------------------------------------------

# Annual District lookup by (school_year, district_name) for 2025-26 where ODE
# omitted District Institution ID from the School tab
district_by_year_name <- districts_all |>
  distinct(school_year, district_name, .keep_all = TRUE) |>
  select(school_year, district_name,
         district_id_from_dist = district_id,
         county_from_name      = county)

# Historical District lookup by district_name (handles state-sponsored rows under
# "Oregon Department of Education" -> District Institution ID 2336)
historical_district_name_lookup <- schools_raw |>
  filter(!is.na(district_id_raw), district_id_raw != "") |>
  count(district_name, district_id_raw, sort = TRUE) |>
  group_by(district_name) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(district_name, district_id_hist = district_id_raw)

# Master County lookup by (school_year, district_id) + fallback modal county per district_id
county_by_year_id <- districts_all |>
  distinct(school_year, district_id, county)

county_modal_by_id <- districts_all |>
  filter(!is.na(county), county != "") |>
  count(district_id, county, sort = TRUE) |>
  group_by(district_id) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(district_id, county_modal = county)

schools_with_district <- schools_raw |>
  left_join(district_by_year_name, by = c("school_year", "district_name")) |>
  left_join(historical_district_name_lookup, by = "district_name") |>
  mutate(
    district_id = coalesce(
      na_if(district_id_raw, ""),
      district_id_from_dist,
      district_id_hist
    )
  ) |>
  left_join(county_by_year_id, by = c("school_year", "district_id")) |>
  left_join(county_modal_by_id, by = "district_id") |>
  mutate(
    # ODE headquarters / Oregon School for the Deaf (ID 2336) is in Marion County
    county = case_when(
      !is.na(county) & county != ""             ~ county,
      !is.na(county_from_name) & county_from_name != "" ~ county_from_name,
      !is.na(county_modal) & county_modal != "" ~ county_modal,
      district_id == "2336"                     ~ "Marion",
      TRUE                                      ~ NA_character_
    )
  ) |>
  select(-district_id_raw, -district_id_from_dist, -district_id_hist,
         -county_from_name, -county_modal)

# ------------------------------------------------------------------------------
# 4. Parse counts, shares, status notes, and reconcile 2024-25 split rows
# ------------------------------------------------------------------------------

count_raw_cols <- c(
  "n_aian_raw", "n_asian_raw", "n_nhpi_raw", "n_black_raw",
  "n_hispanic_raw", "n_white_raw", "n_multiracial_raw",
  "grade_k_raw", "grade_01_raw", "grade_02_raw", "grade_03_raw",
  "grade_04_raw", "grade_05_raw", "grade_06_raw", "grade_07_raw",
  "grade_08_raw", "grade_09_raw", "grade_10_raw", "grade_11_raw",
  "grade_12_raw"
)

parse_subgroup_count <- function(raw_vec, total_enr) {
  trimmed <- str_squish(as.character(raw_vec))
  parsed  <- parse_count_raw(trimmed)
  case_when(
    is.na(total_enr)                          ~ NA_integer_,
    !is.na(parsed)                            ~ parsed,
    trimmed %in% c("-", "--", "")             ~ 0L,
    TRUE                                      ~ NA_integer_
  )
}

parse_subgroup_share <- function(raw_vec, sub_count, total_enr) {
  parsed <- parse_share_raw(raw_vec)
  case_when(
    is.na(total_enr) | total_enr == 0L        ~ NA_real_,
    !is.na(parsed)                            ~ round(parsed, 6),
    !is.na(sub_count) & total_enr > 0L        ~ round(sub_count / total_enr, 6),
    TRUE                                      ~ NA_real_
  )
}

schools_parsed <- schools_with_district |>
  mutate(
    total_enrollment            = parse_count_raw(total_enrollment_raw),
    prior_year_total_enrollment = parse_count_raw(prior_year_total_enrollment_raw),

    # Capture operational notes ("Closed", "Opened mid-year", "Merged...", etc.)
    enrollment_status_note = case_when(
      !is.na(total_enrollment) ~ "Reported",
      total_enrollment_raw %in% c("-", "--", "") | is.na(total_enrollment_raw) ~
        "No enrollment data submitted",
      TRUE ~ total_enrollment_raw
    ),
    prior_year_status_note = case_when(
      !is.na(prior_year_total_enrollment) ~ "Reported",
      prior_year_total_enrollment_raw %in% c("-", "--", "") |
        is.na(prior_year_total_enrollment_raw) ~ "No prior-year data",
      TRUE ~ prior_year_total_enrollment_raw
    ),

    # Parse race/ethnicity counts (handling 2018-19 "-" = 0 when total_enrollment is active)
    n_aian        = parse_subgroup_count(n_aian_raw, total_enrollment),
    n_asian       = parse_subgroup_count(n_asian_raw, total_enrollment),
    n_nhpi        = parse_subgroup_count(n_nhpi_raw, total_enrollment),
    n_black       = parse_subgroup_count(n_black_raw, total_enrollment),
    n_hispanic    = parse_subgroup_count(n_hispanic_raw, total_enrollment),
    n_white       = parse_subgroup_count(n_white_raw, total_enrollment),
    n_multiracial = parse_subgroup_count(n_multiracial_raw, total_enrollment),

    pct_aian        = parse_subgroup_share(pct_aian_raw, n_aian, total_enrollment),
    pct_asian       = parse_subgroup_share(pct_asian_raw, n_asian, total_enrollment),
    pct_nhpi        = parse_subgroup_share(pct_nhpi_raw, n_nhpi, total_enrollment),
    pct_black       = parse_subgroup_share(pct_black_raw, n_black, total_enrollment),
    pct_hispanic    = parse_subgroup_share(pct_hispanic_raw, n_hispanic, total_enrollment),
    pct_white       = parse_subgroup_share(pct_white_raw, n_white, total_enrollment),
    pct_multiracial = parse_subgroup_share(pct_multiracial_raw, n_multiracial, total_enrollment),

    # Legacy binary gender columns (only reported by ODE in 2016-17 and 2017-18)
    n_male     = if_else(fall_year <= 2017L,
                         parse_subgroup_count(n_male_raw, total_enrollment),
                         NA_integer_),
    pct_male   = if_else(fall_year <= 2017L,
                         parse_subgroup_share(pct_male_raw, n_male, total_enrollment),
                         NA_real_),
    n_female   = if_else(fall_year <= 2017L,
                         parse_subgroup_count(n_female_raw, total_enrollment),
                         NA_integer_),
    pct_female = if_else(fall_year <= 2017L,
                         parse_subgroup_share(pct_female_raw, n_female, total_enrollment),
                         NA_real_),

    # Grade-by-grade counts
    grade_k  = parse_subgroup_count(grade_k_raw, total_enrollment),
    grade_01 = parse_subgroup_count(grade_01_raw, total_enrollment),
    grade_02 = parse_subgroup_count(grade_02_raw, total_enrollment),
    grade_03 = parse_subgroup_count(grade_03_raw, total_enrollment),
    grade_04 = parse_subgroup_count(grade_04_raw, total_enrollment),
    grade_05 = parse_subgroup_count(grade_05_raw, total_enrollment),
    grade_06 = parse_subgroup_count(grade_06_raw, total_enrollment),
    grade_07 = parse_subgroup_count(grade_07_raw, total_enrollment),
    grade_08 = parse_subgroup_count(grade_08_raw, total_enrollment),
    grade_09 = parse_subgroup_count(grade_09_raw, total_enrollment),
    grade_10 = parse_subgroup_count(grade_10_raw, total_enrollment),
    grade_11 = parse_subgroup_count(grade_11_raw, total_enrollment),
    grade_12 = parse_subgroup_count(grade_12_raw, total_enrollment)
  ) |>
  select(-ends_with("_raw"))

# Reconcile the 6 split (school_year, district_id, school_id) pairs in 2024-25:
# Keep the active current-year row first, and backfill prior_year_total_enrollment
# from the stub row when the active row had 0 or NA in prior_year_total_enrollment.
schools_dedup <- schools_parsed |>
  arrange(school_year, district_id, school_id,
          desc(!is.na(total_enrollment)), desc(coalesce(total_enrollment, -1L))) |>
  group_by(school_year, district_id, school_id) |>
  mutate(
    prior_year_positive = if (any(!is.na(prior_year_total_enrollment) &
                                  prior_year_total_enrollment > 0L)) {
      max(prior_year_total_enrollment[prior_year_total_enrollment > 0L], na.rm = TRUE)
    } else {
      NA_integer_
    },
    prior_year_total_enrollment = if_else(
      n() > 1L & !is.na(prior_year_positive) &
        (is.na(prior_year_total_enrollment) | prior_year_total_enrollment == 0L),
      prior_year_positive,
      prior_year_total_enrollment
    )
  ) |>
  slice(1L) |>
  ungroup() |>
  select(-prior_year_positive)

# ------------------------------------------------------------------------------
# 5. Construct clean District and School-Level indicators for dashboarding
# ------------------------------------------------------------------------------

grade_cols <- c(
  "grade_k", "grade_01", "grade_02", "grade_03", "grade_04", "grade_05",
  "grade_06", "grade_07", "grade_08", "grade_09", "grade_10", "grade_11", "grade_12"
)
grade_labels <- c("K", as.character(1:12))

# Compute active grade spans per row from actual K-12 student counts
grade_matrix <- as.matrix(schools_dedup[, grade_cols])
active_mask  <- !is.na(grade_matrix) & grade_matrix > 0L

min_grade_num <- apply(active_mask, 1, function(m) {
  idx <- which(m)
  if (length(idx) == 0L) NA_integer_ else idx[1L] - 1L  # 0 = K, 1..12 = Grades 1..12
})

max_grade_num <- apply(active_mask, 1, function(m) {
  idx <- which(m)
  if (length(idx) == 0L) NA_integer_ else idx[length(idx)] - 1L
})

# Standardize latest district name and school name across the 10-year window
latest_district_names <- schools_dedup |>
  arrange(fall_year) |>
  group_by(district_id) |>
  summarise(district_name_clean = last(district_name), .groups = "drop")

latest_school_meta <- schools_dedup |>
  arrange(fall_year) |>
  group_by(school_id) |>
  summarise(
    school_name_latest = last(school_name),
    # Backfill ODE's official 2025-26 School Type & Virtual flags across historical years
    school_type_2526   = last(na.omit(na_if(school_type_reported, ""))),
    virtual_2526       = any(virtual_reported == "Virtual", na.rm = TRUE),
    .groups            = "drop"
  )

schools_enriched <- schools_dedup |>
  mutate(
    lowest_grade_num  = min_grade_num,
    highest_grade_num = max_grade_num,
    lowest_grade      = if_else(!is.na(lowest_grade_num),
                                grade_labels[lowest_grade_num + 1L],
                                NA_character_),
    highest_grade     = if_else(!is.na(highest_grade_num),
                                grade_labels[highest_grade_num + 1L],
                                NA_character_),
    grade_span        = case_when(
      is.na(lowest_grade)              ~ NA_character_,
      lowest_grade == highest_grade    ~ lowest_grade,
      TRUE                             ~ paste0(lowest_grade, "-", highest_grade)
    )
  ) |>
  left_join(latest_district_names, by = "district_id") |>
  left_join(latest_school_meta, by = "school_id") |>
  mutate(
    # District-type indicator
    district_type = case_when(
      district_id == "2336" | district_name_clean == "Oregon Department of Education" ~
        "State Agency (ODE)",
      str_detect(district_name_clean, "\\bESD\\b|Education Service District") ~
        "Education Service District (ESD)",
      TRUE ~ "School District"
    ),

    # School Type & Virtual indicators (using ODE 2025-26 classification + clean fallbacks)
    school_type = case_when(
      !is.na(school_type_reported) & school_type_reported != "" ~ school_type_reported,
      !is.na(school_type_2526) & school_type_2526 != ""         ~ school_type_2526,
      school_id == district_id & district_type == "Education Service District (ESD)" ~ "ESD program",
      school_id == district_id                                  ~ "District",
      str_detect(str_to_lower(school_name), "charter")          ~ "Charter School",
      TRUE                                                      ~ "Not Reported (Pre-2025)"
    ),

    is_virtual = case_when(
      !is.na(virtual_reported) & virtual_reported == "Virtual" ~ TRUE,
      virtual_2526                                             ~ TRUE,
      str_detect(str_to_lower(school_name),
                 "virtual|online|cyber|connections academy|insight school of oregon") ~ TRUE,
      TRUE                                                     ~ FALSE
    ),

    is_charter = str_detect(str_to_lower(school_type), "charter") |
      str_detect(str_to_lower(school_name), "charter"),

    # District-program vs. School-building indicator:
    # Flags rows where ODE reports students directly under a District or ESD program ID
    is_district_program = (school_id == district_id) |
      (school_type %in% c("District", "ESD program")),
    institution_level   = if_else(is_district_program, "District Program", "School"),

    # Grade-band enrollment subtotals
    enrollment_k_05  = if_else(is.na(total_enrollment), NA_integer_,
                               grade_k + grade_01 + grade_02 + grade_03 + grade_04 + grade_05),
    enrollment_06_08 = if_else(is.na(total_enrollment), NA_integer_,
                               grade_06 + grade_07 + grade_08),
    enrollment_09_12 = if_else(is.na(total_enrollment), NA_integer_,
                               grade_09 + grade_10 + grade_11 + grade_12),

    # Annual grade-span-based school level classification (NCES-aligned)
    school_level_annual = case_when(
      is_district_program                        ~ "District Program",
      is.na(lowest_grade_num)                    ~ NA_character_,
      # Elementary: starts K-3 (or 4-5 intermediate), tops out at Grade 6 or below
      lowest_grade_num <= 5L & highest_grade_num <= 6L ~ "Elementary",
      # K-8: starts in elementary grades (K-3) and extends into middle grades (7-8)
      lowest_grade_num <= 3L & highest_grade_num %in% 7L:8L ~ "K-8",
      # Middle / Junior High: starts Grades 4-8, ends Grades 6-9 (and not Elementary <=6 unless 6-6)
      lowest_grade_num >= 4L & highest_grade_num <= 9L ~ "Middle",
      # High School: starts Grades 9-12, ends Grades 9-12
      lowest_grade_num >= 9L & highest_grade_num >= 9L ~ "High",
      # Combined 6-12 (Jr/Sr High): starts Grades 5-8, extends to Grades 10-12
      lowest_grade_num >= 5L & highest_grade_num >= 10L ~ "6-12",
      # Full K-12: starts Grades K-4, extends into High School (Grades 9-12)
      lowest_grade_num <= 4L & highest_grade_num >= 9L ~ "K-12",
      TRUE ~ "Other / Multi-Grade"
    )
  )

# Backfill modal `school_level` across a school's 10-year history for years when
# enrollment was 0/NA (e.g., closed or opened mid-year), with school-name fallback
modal_school_level <- schools_enriched |>
  filter(!is.na(school_level_annual), school_level_annual != "District Program") |>
  count(school_id, school_level_annual, sort = TRUE) |>
  group_by(school_id) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(school_id, school_level_modal = school_level_annual)

schools_panel <- schools_enriched |>
  left_join(modal_school_level, by = "school_id") |>
  mutate(
    school_level = case_when(
      !is.na(school_level_annual) ~ school_level_annual,
      !is.na(school_level_modal)  ~ school_level_modal,
      str_detect(str_to_lower(school_name), "k-8|k8") ~ "K-8",
      str_detect(str_to_lower(school_name), "elementary|primary") ~ "Elementary",
      str_detect(str_to_lower(school_name), "middle|junior high|jr\\.? high|intermediate") ~ "Middle",
      str_detect(str_to_lower(school_name), "jr/sr|junior/senior|6-12|7-12") ~ "6-12",
      str_detect(str_to_lower(school_name), "high school|\\bhigh\\b") ~ "High",
      TRUE ~ "Unassigned / Inactive"
    ),

    # Simplified 4-tier rollup convenient for high-level dashboard tabs
    school_level_simple = case_when(
      school_level == "Elementary" ~ "Elementary",
      school_level == "Middle"     ~ "Middle",
      school_level == "High"       ~ "High",
      school_level %in% c("K-8", "6-12", "K-12", "Other / Multi-Grade") ~ "Combined / Multi-Level",
      school_level == "District Program" ~ "District Program",
      TRUE ~ "Unassigned / Inactive"
    ),

    # Demographic summary helper metrics for dashboards
    n_students_of_color = if_else(
      !is.na(total_enrollment),
      n_aian + n_asian + n_nhpi + n_black + n_hispanic + n_multiracial,
      NA_integer_
    ),
    pct_students_of_color = if_else(
      !is.na(total_enrollment) & total_enrollment > 0L,
      round(n_students_of_color / total_enrollment, 6),
      NA_real_
    ),

    # Year-over-year enrollment change (using ODE's aligned prior-year enrollment)
    is_active_enrollment = !is.na(total_enrollment) & total_enrollment > 0L,
    yoy_enrollment_change = if_else(
      !is.na(total_enrollment) & !is.na(prior_year_total_enrollment),
      total_enrollment - prior_year_total_enrollment,
      NA_integer_
    ),
    yoy_enrollment_pct_change = if_else(
      !is.na(yoy_enrollment_change) & prior_year_total_enrollment > 0L,
      round(yoy_enrollment_change / prior_year_total_enrollment, 6),
      NA_real_
    )
  ) |>
  select(
    # Time identifiers
    school_year, fall_year, spring_year,
    # District indicators
    county, district_id, district_name, district_name_clean, district_type,
    # School & School-Level indicators
    school_id, school_name, school_name_clean = school_name_latest,
    institution_level, is_district_program,
    school_level, school_level_simple,
    lowest_grade, highest_grade, grade_span,
    school_type, is_charter, is_virtual,
    # Enrollment totals & status
    is_active_enrollment, enrollment_status_note, prior_year_status_note,
    total_enrollment, prior_year_total_enrollment,
    yoy_enrollment_change, yoy_enrollment_pct_change,
    enrollment_k_05, enrollment_06_08, enrollment_09_12,
    # Individual grades K-12
    all_of(grade_cols),
    # Race / ethnicity counts & proportions
    n_aian, pct_aian,
    n_asian, pct_asian,
    n_nhpi, pct_nhpi,
    n_black, pct_black,
    n_hispanic, pct_hispanic,
    n_white, pct_white,
    n_multiracial, pct_multiracial,
    n_students_of_color, pct_students_of_color,
    # Legacy gender (2016-17 & 2017-18)
    n_male, pct_male, n_female, pct_female
  ) |>
  arrange(fall_year, district_name_clean, school_name_clean, school_id)

# ------------------------------------------------------------------------------
# 6. Build tidy long-format tables for Grade and Race/Ethnicity visualizations
# ------------------------------------------------------------------------------

grade_lookup <- tibble(
  grade_col   = grade_cols,
  grade_code  = c("K", sprintf("%02d", 1:12)),
  grade_label = c("Kindergarten", paste("Grade", 1:12)),
  grade_order = 0:12,
  grade_band  = case_when(
    grade_order <= 5L ~ "Elementary (K-5)",
    grade_order <= 8L ~ "Middle (6-8)",
    TRUE              ~ "High (9-12)"
  )
)

enrollment_by_grade <- schools_panel |>
  filter(!is.na(total_enrollment)) |>
  select(
    school_year, fall_year, county,
    district_id, district_name_clean, district_type,
    school_id, school_name_clean,
    institution_level, is_district_program,
    school_level, school_level_simple, school_type, is_charter, is_virtual,
    total_enrollment,
    all_of(grade_cols)
  ) |>
  pivot_longer(
    cols      = all_of(grade_cols),
    names_to  = "grade_col",
    values_to = "student_count"
  ) |>
  left_join(grade_lookup, by = "grade_col") |>
  select(-grade_col) |>
  relocate(grade_code, grade_label, grade_order, grade_band, student_count,
           .after = total_enrollment)

race_lookup <- tribble(
  ~race_key,     ~race_ethnicity,
  "aian",        "American Indian / Alaska Native",
  "asian",       "Asian",
  "nhpi",        "Native Hawaiian / Pacific Islander",
  "black",       "Black / African American",
  "hispanic",    "Hispanic / Latino",
  "white",       "White",
  "multiracial", "Multi-Racial"
)

enrollment_by_race <- schools_panel |>
  filter(!is.na(total_enrollment)) |>
  select(
    school_year, fall_year, county,
    district_id, district_name_clean, district_type,
    school_id, school_name_clean,
    institution_level, is_district_program,
    school_level, school_level_simple, school_type, is_charter, is_virtual,
    total_enrollment,
    n_aian, pct_aian, n_asian, pct_asian, n_nhpi, pct_nhpi,
    n_black, pct_black, n_hispanic, pct_hispanic,
    n_white, pct_white, n_multiracial, pct_multiracial
  ) |>
  pivot_longer(
    cols          = matches("^(n|pct)_(aian|asian|nhpi|black|hispanic|white|multiracial)$"),
    names_to      = c(".value", "race_key"),
    names_pattern = "^(n|pct)_(.*)$"
  ) |>
  left_join(race_lookup, by = "race_key") |>
  rename(student_count = n, student_share = pct) |>
  select(-race_key) |>
  relocate(race_ethnicity, student_count, student_share, .after = total_enrollment)

# ------------------------------------------------------------------------------
# 7. Automated Data Quality & Reconciliation Checks
# ------------------------------------------------------------------------------

message("\nRunning automated data quality checks...")

# Check 1: Zero missing district_id or school_id
stopifnot(sum(is.na(schools_panel$district_id)) == 0L)
stopifnot(sum(is.na(schools_panel$school_id)) == 0L)
stopifnot(sum(is.na(schools_panel$county)) == 0L)

# Check 2: 100% unique (school_year, district_id, school_id) keys
dup_keys <- schools_panel |>
  count(school_year, district_id, school_id) |>
  filter(n > 1L)
stopifnot(nrow(dup_keys) == 0L)

# Check 3: Grade K-12 sum and Race sum vs Total Enrollment on active rows
consistency_summary <- schools_panel |>
  filter(!is.na(total_enrollment)) |>
  mutate(
    grade_sum = enrollment_k_05 + enrollment_06_08 + enrollment_09_12,
    race_sum  = n_aian + n_asian + n_nhpi + n_black + n_hispanic + n_white + n_multiracial,
    grade_diff = total_enrollment - grade_sum,
    race_diff  = total_enrollment - race_sum
  ) |>
  summarise(
    active_rows         = n(),
    exact_grade_matches = sum(grade_diff == 0L, na.rm = TRUE),
    max_abs_grade_diff  = max(abs(grade_diff), na.rm = TRUE),
    exact_race_matches  = sum(race_diff == 0L, na.rm = TRUE),
    max_abs_race_diff   = max(abs(race_diff), na.rm = TRUE)
  )
print(consistency_summary)

# Check 4: Annual statewide sum of school rows vs ODE's official Statewide tab totals
official_statewide_totals <- tribble(
  ~school_year, ~ode_statewide_total,
  "2016-17",    578947L,
  "2017-18",    580684L,
  "2018-19",    581730L,
  "2019-20",    582661L,
  "2020-21",    560917L,
  "2021-22",    553012L,
  "2022-23",    552380L,
  "2023-24",    547424L,
  "2024-25",    545088L,
  "2025-26",    539644L
)

annual_reconciliation <- schools_panel |>
  group_by(school_year, fall_year) |>
  summarise(
    total_rows          = n(),
    active_school_rows  = sum(is_active_enrollment),
    school_building_enr = sum(total_enrollment[!is_district_program], na.rm = TRUE),
    district_prog_enr   = sum(total_enrollment[is_district_program], na.rm = TRUE),
    cleaned_total       = sum(total_enrollment, na.rm = TRUE),
    .groups             = "drop"
  ) |>
  left_join(official_statewide_totals, by = "school_year") |>
  mutate(diff_vs_ode_statewide = cleaned_total - ode_statewide_total)

stopifnot(all(annual_reconciliation$diff_vs_ode_statewide == 0L))

cat("\nAnnual Statewide Enrollment Summary (Reconciled vs ODE Statewide Tab):\n")
print(annual_reconciliation, n = 20, width = Inf)

cat("\nSchool-Level Classification Breakdown (10-year panel):\n")
schools_panel |>
  count(institution_level, school_level, wt = coalesce(total_enrollment, 0L),
        name = "ten_year_student_years") |>
  left_join(
    schools_panel |> count(institution_level, school_level, name = "panel_rows"),
    by = c("institution_level", "school_level")
  ) |>
  arrange(institution_level, desc(ten_year_student_years)) |>
  print(n = 30)

# ------------------------------------------------------------------------------
# 8. Write cleaned outputs
# ------------------------------------------------------------------------------

write_csv(schools_panel,       file.path(out_dir, "ode_school_enrollment_panel.csv"), na = "")
saveRDS(schools_panel,         file.path(out_dir, "ode_school_enrollment_panel.rds"))
write_csv(enrollment_by_grade, file.path(out_dir, "ode_school_enrollment_by_grade.csv"), na = "")
write_csv(enrollment_by_race,  file.path(out_dir, "ode_school_enrollment_by_race.csv"), na = "")

message("\nSaved cleaned datasets to data/processed/:")
message("  - ode_school_enrollment_panel.csv (.rds)")
message("  - ode_school_enrollment_by_grade.csv")
message("  - ode_school_enrollment_by_race.csv")
