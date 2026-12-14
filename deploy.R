# =============================================================================
# deploy.R — publish to shinyapps.io (fallback option; Posit Connect Cloud is
# recommended, see README "Sharing the app at a URL").
#
# One-time setup on shinyapps.io:
#   1. Create an account at https://www.shinyapps.io
#   2. Account > Tokens > Show > copy the rsconnect::setAccountInfo(...) line
#      and run it once in R.
# Then run from the app folder:  source("deploy.R")
#
# Only the files listed below are uploaded. The raw responses workbook (it has
# respondent names) and the PSGC workbook are never uploaded.
# =============================================================================

if (!requireNamespace("rsconnect", quietly = TRUE)) install.packages("rsconnect")

app_name <- "lhf2-rat-summary"     # becomes https://<account>.shinyapps.io/lhf2-rat-summary/

source("R/rat_core.R", encoding = "UTF-8")
source("R/data_source.R", encoding = "UTF-8")
st <- read_settings()

# Make sure the small PSGC lookup exists (the workbook itself is not uploaded)
if (!file.exists(file.path("data", "psgc_lookup.rds"))) invisible(load_psgc(paths$psgc))

files <- c("app.R",
           list.files("R", full.names = TRUE),
           list.files("www", full.names = TRUE),
           "data/psgc_lookup.rds",
           "data/ratv_item_crosswalk.csv",
           "data/respondent_group_overrides.csv",
           "data/form_lgu_options.csv",
           "data/name_fixes.csv")
if (file.exists(paths$codes)) files <- c(files, paths$codes)
if (file.exists("RAT_Processing_fixed.Rmd")) files <- c(files, "RAT_Processing_fixed.Rmd")

if (gsheet_configured(st)) {
  # Live connection: the key and settings travel with the app (not public:
  # only files under www/ are served to browsers).
  files <- c(files, list.files("secrets", full.names = TRUE))
  message("Data source: live Google Sheet.")
} else if (file.exists(paths$extract)) {
  files <- c(files, paths$extract, if (file.exists("secrets/settings.txt")) "secrets/settings.txt")
  message("Data source: de-identified extract (", format(file.mtime(paths$extract), "%d %b %Y"),
          "). Re-run prepare_extract.R and this script to update.")
} else {
  stop("No deployable data source. Set up the Google Sheet (see README) ",
       "or run prepare_extract.R first. The raw workbook is never uploaded.")
}

if (!file.exists(paths$codes) && is.na(st$team_code))
  warning("No access codes and no team code: anyone with the URL will see every LGU. ",
          "Run make_access_codes.R and set RAT_TEAM_CODE in secrets/settings.txt.", call. = FALSE)

stopifnot(!any(grepl("Responses\\.xlsx$|PSGC.*\\.xlsx$", files)))
rsconnect::deployApp(appDir = ".", appFiles = files, appName = app_name,
                     appTitle = "LHF2 RAT summaries", forceUpdate = TRUE)
