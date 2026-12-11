# Oregon School Enrollment Dashboard & 10-Year ODE Data Pipeline

**Live Interactive Dashboard:** [https://ip5cpi-brian-lee.shinyapps.io/oregon-school-enrollment/](https://ip5cpi-brian-lee.shinyapps.io/oregon-school-enrollment/)

Reproducible R / `tidyverse` pipeline and `bslib` Shiny dashboard that downloads, standardizes, validates, and visualizes 10 school years (**2016–17 through 2025–26**) of official Oregon Department of Education (ODE) **Fall Membership** K–12 enrollment data at the school and district levels.

## Project Structure

```text
oregon-education-enrollment-dashboard/
├── app.R                              # 4-view bslib R Shiny public dashboard
├── R/
│   └── dashboard_helpers.R            # Pure tidyverse & plotly chart/table helpers (auto-loaded by Shiny)
├── scripts/
│   ├── 01_download_ode_enrollment.R   # Downloads the 10 raw ODE .xlsx workbooks
│   ├── 02_clean_ode_enrollment.R      # Tidyverse cleaning, classification & QA assertions
│   └── 03_deploy_shinyapps.R          # Lean rsconnect deployment script for shinyapps.io
├── data/
│   ├── raw/                           # Original ODE Fall Membership .xlsx files (2016-17 to 2025-26)
│   └── processed/
│       ├── ode_school_enrollment_panel.csv     # Wide clean panel (14,618 rows x 54 cols)
│       ├── ode_school_enrollment_panel.rds     # Native R binary version with preserved types
│       ├── ode_school_enrollment_by_grade.csv  # Tidy long K-12 grade counts (187,005 rows)
│       └── ode_school_enrollment_by_race.csv   # Tidy long race/ethnicity counts & shares (100,695 rows)
└── README.md
```

## Running the Data Pipeline & Shiny Dashboard

From the project root (`oregon-education-enrollment-dashboard/`):

```powershell
# 1. Re-download or refresh raw ODE files (optional; already in data/raw/)
Rscript scripts/01_download_ode_enrollment.R

# 2. Re-run tidyverse cleaning & QA checks
Rscript scripts/02_clean_ode_enrollment.R

# 3. Launch the interactive 4-view Shiny dashboard
Rscript -e "shiny::runApp('app.R', port = 4789, launch.browser = TRUE)"
```
(Or open `app.R` in RStudio / Antigravity IDE and click **Run App**.)

## ODE Multi-Year Schema Quirks Handled in `scripts/02_clean_ode_enrollment.R`

1. **Shifting worksheet & header names:** Normalizes sheet names (`School (16-17)`, `School 2021-22`, `School 20252026`), year-prefixed metric headers (`2023-2024 Total Enrollment` vs. `2024-25 Total Enrollment`, `Multiracial` vs. `Multi-Racial`), and institution ID headers (`Attending School Institution ID`, `Attending School Institutional ID`, `Attending School ID`, `School Institution ID`).
2. **Missing District IDs on the `2025-26` School tab & County linkage:** Joins the annual `District` tab across all 10 workbooks to attach `county` to every row and recover `district_id` in `2025-26` (including ODE state-sponsored schools under `"Oregon Department of Education"` → `district_id = "2336"`, Marion County).
3. **Embedded text status notes & `2018-19` dash-for-zero formatting:**
   - Preserves operational text notes (`"Closed"`, `"Opened mid-year"`, `"Merged..."`, `"Change of Admin..."`) in `enrollment_status_note` and `prior_year_status_note`.
   - Converts `"-"` / `"--"` in grade and demographic subgroup columns to `0L` **only** when `total_enrollment` is reported (fixing ODE's `2018-19` Excel zero-formatting), while keeping subgroup counts `NA` when a school has no reported enrollment.
4. **Split prior/current-year rows in `2024-25`:** Reconciles 6 `(district_id, school_id)` pairs in `2024-25` where ODE split prior-year (`2023-24`) and current-year (`2024-25`) enrollment across two separate rows, yielding a 100% unique `(school_year, district_id, school_id)` composite key across all 10 years.
5. **Exact reconciliation:** Built-in `stopifnot()` checks verify **0 student discrepancy** across all 10 years between:
   - Sum of `grade_k`..`grade_12` vs. `total_enrollment` (14,385 / 14,385 active rows match to the student)
   - Sum of the 7 federal race/ethnicity counts vs. `total_enrollment` (14,385 / 14,385 active rows match to the student)
   - Sum of cleaned school-tab rows vs. ODE's official `Statewide` tab totals for all 10 school years (`2016-17` through `2025-26`).

## Key District & School-Level Indicators (`ode_school_enrollment_panel.csv`)

| Column | Description |
| :--- | :--- |
| `school_year`, `fall_year`, `spring_year` | School year label (`"2016-17"`..`"2025-26"`) and integer Fall/Spring years (`2016`..`2025`). |
| `county` | County where the attending district/ESD office is located. |
| `district_id` | Official ODE Attending District Institution ID (character, 0 missing). |
| `district_name`, `district_name_clean` | As-reported district name and standardized latest name per `district_id` for 10-year filtering. |
| `district_type` | `"School District"`, `"Education Service District (ESD)"`, or `"State Agency (ODE)"`. |
| `school_id` | Official ODE Attending School Institution ID (character, 0 missing). Note: private/LTCT out-of-district placement programs serve students from multiple districts, so the unique panel key is `(school_year, district_id, school_id)`. |
| `school_name`, `school_name_clean` | As-reported school name and standardized latest name across the 10-year window. |
| `institution_level`, `is_district_program` | `"School"` vs. `"District Program"` (`TRUE` when students are enrolled directly under a district or ESD program ID rather than an individual school building). Filter `is_district_program == FALSE` to show individual schools only, or include both to match official statewide totals. |
| `school_level` | Granular grade-level indicator: `"Elementary"` (max grade ≤ 6), `"Middle"` (grades 4–9), `"High"` (grades 9–12), `"K-8"`, `"6-12"`, `"K-12"`, `"District Program"`, or `"Unassigned / Inactive"`. Derived from active enrolled grades with modal 10-year panel and school-name fallbacks. |
| `school_level_simple` | High-level 4-group rollup for dashboard tabs: `"Elementary"`, `"Middle"`, `"High"`, `"Combined / Multi-Level"` (plus `"District Program"` / `"Unassigned / Inactive"`). |
| `lowest_grade`, `highest_grade`, `grade_span` | Lowest and highest grade with > 0 students in that year (e.g., `"K-5"`, `"6-8"`, `"9-12"`). |
| `school_type`, `is_charter`, `is_virtual` | Official ODE `School Type` (introduced in `2025-26` and backfilled by `school_id` to prior years, with charter/district fallbacks) plus boolean `is_charter` and `is_virtual` indicators. |
| `total_enrollment`, `prior_year_total_enrollment`, `yoy_enrollment_change`, `yoy_enrollment_pct_change` | Fall headcount enrollment, ODE's aligned prior-year enrollment, and year-over-year headcount / proportion change. |
| `enrollment_k_05`, `enrollment_06_08`, `enrollment_09_12`, `grade_k`..`grade_12` | Grade-band subtotals and individual K–12 grade counts. |
| `n_*`, `pct_*`, `n_students_of_color`, `pct_students_of_color` | Counts and proportions (`0`–`1`) for AI/AN, Asian, NH/PI, Black, Hispanic/Latino, White, Multi-Racial, and combined Students of Color. |
| `n_male`, `pct_male`, `n_female`, `pct_female` | Legacy binary gender counts/shares (reported by ODE at the school level in `2016-17` and `2017-18` only; `NA` from `2018-19` onward). |
