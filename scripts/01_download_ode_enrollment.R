# ==============================================================================
# 01_download_ode_enrollment.R
# Downloads the past 10 school years (2016-17 through 2025-26) of Oregon
# Department of Education (ODE) Fall Membership Reports into data/raw/.
# Source: https://www.oregon.gov/ode/transparency/Pages/default.aspx
# ==============================================================================

raw_dir <- file.path("data", "raw")
if (!dir.exists(raw_dir)) {
  dir.create(raw_dir, recursive = TRUE)
}

# 10 most recent school years (Fall 2016 through Fall 2025)
start_years <- 2016:2025

base_url <- "https://www.oregon.gov/ode/reports-and-data/students/Documents"

for (yr in start_years) {
  end_yr <- yr + 1L
  file_name <- sprintf("fallmembershipreport_%d%d.xlsx", yr, end_yr)
  dest_path <- file.path(raw_dir, file_name)
  file_url  <- sprintf("%s/%s", base_url, file_name)

  if (file.exists(dest_path) && file.info(dest_path)$size > 10000) {
    message(sprintf("[SKIP] %s already exists (%s bytes)", file_name,
                    format(file.info(dest_path)$size, big.mark = ",")))
    next
  }

  message(sprintf("[DOWNLOADING] %d-%d -> %s", yr, end_yr, dest_path))
  utils::download.file(
    url      = file_url,
    destfile = dest_path,
    mode     = "wb",
    quiet    = TRUE
  )

  sz <- file.info(dest_path)$size
  if (is.na(sz) || sz < 10000) {
    stop(sprintf("Downloaded file %s looks invalid or too small (%s bytes).",
                 file_name, sz))
  }
  message(sprintf("[OK] %s (%s bytes)", file_name, format(sz, big.mark = ",")))
}

message("All 10 ODE Fall Membership workbooks are ready in data/raw/.")
