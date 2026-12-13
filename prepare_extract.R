# =============================================================================
# prepare_extract.R — OPTION B for updating the hosted app (no Google link).
#
# Use this only if the app is NOT connected to the Google Sheet.
#   1. Download the latest Google Form responses as .xlsx and save it as
#      data/Online Rapid Assessment Tool Responses.xlsx
#   2. Run this script (from the app folder):  source("prepare_extract.R")
#   3. Re-deploy:                               source("deploy.R")
#
# It writes data/responses_deidentified.rds: the same responses with names,
# designations and all free-text answers removed. Only this file is deployed;
# the raw workbook stays on your computer.
# =============================================================================

source("R/rat_core.R", encoding = "UTF-8")
source("R/data_source.R", encoding = "UTF-8")

raw <- readxl::read_excel(paths$xlsx, sheet = rat_config$responses_sheet, .name_repair = "minimal")
ext <- deidentify(raw)
attr(ext, "source_label") <- sprintf("Responses extract of %s", format(Sys.Date(), "%d %b %Y"))
saveRDS(ext, paths$extract)

# Also cache the small PSGC lookup so the 3 MB workbook need not be deployed
invisible(load_psgc(paths$psgc))

message(sprintf("Wrote %s: %d responses, %d columns (removed %d identifying/free-text columns).",
                paths$extract, nrow(ext), ncol(ext), ncol(raw) - ncol(ext)))
