# =============================================================================
# data_source.R — where the app gets its responses from, and who may see what.
#
# Responses, in order of preference:
#   1. The live Google Sheet behind the RAT Google Form (read with a service
#      account; re-read at most every `refresh_minutes`, or on demand).
#   2. data/responses_deidentified.rds  (made by prepare_extract.R)
#   3. data/Online Rapid Assessment Tool Responses.xlsx  (local use only)
# Every source is passed through deidentify() before anything else sees it.
#
# Settings come from environment variables, or from secrets/settings.txt
# (KEY=value lines). Never commit or share the secrets/ folder.
#   RAT_SHEET_ID     Google Sheet ID (the long code in the sheet's URL)
#   RAT_SA_KEY       path to the service-account JSON key
#                    (default secrets/service_account.json)
#   RAT_SA_KEY_JSON  OR the key's full JSON text (handy on Connect Cloud,
#                    where secrets are entered as environment variables)
#   RAT_TEAM_CODE    access code for the LHF2 team (full view)
#   RAT_NAME_FIXES_SHEET_ID  optional: a Google Sheet where the team corrects
#                    LGU names the app could not match (columns typed_name,
#                    province, lgu), shared with the service account. Changes
#                    apply the next time the app reads the data. Otherwise
#                    data/name_fixes.csv.
#   RAT_CODES_SHEET_ID  optional: a private Google Sheet holding the LGU access
#                    codes (columns psgc10, lgu_name, code), shared with the
#                    same service account. Lets the team add/reissue codes
#                    without redeploying. Otherwise data/access_codes.csv.
# =============================================================================

read_settings <- function(path = file.path("secrets", "settings.txt")) {
  out <- list()
  if (file.exists(path)) {
    for (ln in readLines(path, warn = FALSE)) {
      ln <- trimws(ln)
      if (ln == "" || startsWith(ln, "#") || !grepl("=", ln)) next
      k <- trimws(sub("=.*$", "", ln)); v <- trimws(sub("^[^=]*=", "", ln))
      out[[k]] <- gsub('^"|"$', "", v)
    }
  }
  get <- function(k, default = NA_character_) {
    e <- Sys.getenv(k, ""); if (nzchar(e)) return(e)
    if (!is.null(out[[k]]) && nzchar(out[[k]])) return(out[[k]])
    default
  }
  sa_key <- get("RAT_SA_KEY", file.path("secrets", "service_account.json"))
  key_json <- get("RAT_SA_KEY_JSON")
  if (!is.na(key_json) && grepl("private_key", key_json)) {
    sa_key <- file.path(tempdir(), "rat_sa_key.json")
    if (!file.exists(sa_key)) writeLines(key_json, sa_key)  # tempdir is always writable
  }
  list(sheet_id = get("RAT_SHEET_ID"),
       codes_sheet_id = get("RAT_CODES_SHEET_ID"),
       fixes_sheet_id = get("RAT_NAME_FIXES_SHEET_ID"),
       sheet_tab = get("RAT_SHEET_TAB", rat_config$responses_sheet),
       sa_key   = sa_key,
       team_code = get("RAT_TEAM_CODE"),
       refresh_minutes = as.numeric(get("RAT_REFRESH_MINUTES", "60")))
}

paths <- list(
  xlsx    = file.path("data", "Online Rapid Assessment Tool Responses.xlsx"),
  extract = file.path("data", "responses_deidentified.rds"),
  gcache  = file.path("data", "gsheet_cache.rds"),          # last good pull from Google
  psgc    = file.path("data", "PSGC1Q2026PublicationDatafile.xlsx"),
  crosswalk = file.path("data", "ratv_item_crosswalk.csv"),
  codes   = file.path("data", "access_codes.csv")
)

gsheet_configured <- function(st = read_settings()) !is.na(st$sheet_id) && file.exists(st$sa_key)

read_gsheet <- function(st = read_settings(), sheet = st$sheet_tab) {
  if (!requireNamespace("googlesheets4", quietly = TRUE))
    stop("Package googlesheets4 is needed to read the Google Sheet.")
  googlesheets4::gs4_auth(path = st$sa_key)
  raw <- googlesheets4::read_sheet(st$sheet_id, sheet = sheet, col_types = "c",
                                   .name_repair = "minimal")
  raw <- deidentify(as.data.frame(raw, stringsAsFactors = FALSE, optional = TRUE))
  attr(raw, "source_label") <- sprintf("Google Sheet (read %s)", format(Sys.time(), "%d %b %Y %H:%M"))
  raw
}

#' Get the responses table from the best available source.
#' force = TRUE skips the cache and re-reads the Google Sheet now.
read_responses <- function(force = FALSE, st = read_settings()) {
  if (gsheet_configured(st)) {
    cache_ok <- file.exists(paths$gcache) &&
      difftime(Sys.time(), file.mtime(paths$gcache), units = "mins") < st$refresh_minutes
    if (cache_ok && !force) return(readRDS(paths$gcache))
    raw <- tryCatch(read_gsheet(st), error = function(e) {
      warning("Could not read the Google Sheet: ", conditionMessage(e), call. = FALSE); NULL })
    if (!is.null(raw)) { try(saveRDS(raw, paths$gcache), silent = TRUE); return(raw) }  # cache is optional
    if (file.exists(paths$gcache)) {          # Google unreachable: keep serving the last pull
      raw <- readRDS(paths$gcache)
      attr(raw, "source_label") <- paste(attr(raw, "source_label"), "— could not refresh")
      return(raw)
    }
  }
  if (file.exists(paths$extract)) return(readRDS(paths$extract))
  if (file.exists(paths$xlsx)) {
    raw <- deidentify(readxl::read_excel(paths$xlsx, sheet = rat_config$responses_sheet,
                                         .name_repair = "minimal"))
    attr(raw, "source_label") <- basename(paths$xlsx)
    return(raw)
  }
  stop("No responses found. Set up the Google Sheet connection, run prepare_extract.R, ",
       "or put the responses workbook in data/.")
}

# ---- Name fixes ------------------------------------------------------------------
# Team corrections for LGU names the app could not match. One row per typed
# name: typed_name (exactly as in the responses), province (optional; leave
# blank to apply in any province), lgu (the LGU as listed in
# data/form_lgu_options.csv, e.g. "Iloilo City", or its 10-digit PSGC code).

read_name_fixes <- function(st = read_settings()) {
  fx <- NULL
  if (!is.na(st$fixes_sheet_id) && file.exists(st$sa_key) &&
      requireNamespace("googlesheets4", quietly = TRUE)) {
    fx <- tryCatch({
      googlesheets4::gs4_auth(path = st$sa_key)
      as.data.frame(googlesheets4::read_sheet(st$fixes_sheet_id, col_types = "c"))
    }, error = function(e) { warning("Could not read the name-fixes sheet: ", conditionMessage(e)); NULL })
  }
  f <- file.path("data", "name_fixes.csv")
  if (is.null(fx) && file.exists(f)) fx <- read.csv(f, colClasses = "character", encoding = "UTF-8")
  if (is.null(fx) || !nrow(fx)) return(NULL)
  names(fx) <- tolower(trimws(names(fx)))
  if (!all(c("typed_name", "lgu") %in% names(fx))) {
    warning("The name-fixes sheet needs columns typed_name, province, lgu."); return(NULL)
  }
  fx[!is.na(fx$typed_name) & nzchar(trimws(fx$typed_name)) & !is.na(fx$lgu), , drop = FALSE]
}

# ---- Access codes --------------------------------------------------------------
# data/access_codes.csv: psgc10, lgu_name, code  (made by make_access_codes.R)
# If neither the file nor a team code exists, the app runs open (local use).

load_access <- function(st = read_settings()) {
  codes <- NULL
  if (!is.na(st$codes_sheet_id) && file.exists(st$sa_key) &&
      requireNamespace("googlesheets4", quietly = TRUE)) {
    codes <- tryCatch({
      googlesheets4::gs4_auth(path = st$sa_key)
      x <- as.data.frame(googlesheets4::read_sheet(st$codes_sheet_id, col_types = "c"))
      x$psgc10 <- zero_pad10(x$psgc10); x
    }, error = function(e) { warning("Could not read the access-codes sheet: ", conditionMessage(e)); NULL })
  }
  if (is.null(codes) && file.exists(paths$codes))
    codes <- read.csv(paths$codes, colClasses = "character", stringsAsFactors = FALSE)
  list(codes = codes, team_code = st$team_code,
       open = is.null(codes) && is.na(st$team_code))
}

#' Returns list(role = "team"|"lgu", psgc10 = ...) or NULL if the code is wrong.
check_code <- function(code, access) {
  code <- toupper(trimws(code))
  if (!nzchar(code)) return(NULL)
  if (!is.na(access$team_code) && identical(code, toupper(access$team_code)))
    return(list(role = "team", psgc10 = NULL))
  if (!is.null(access$codes)) {
    hit <- access$codes[toupper(access$codes$code) == code, ]
    if (nrow(hit) >= 1) return(list(role = "lgu", psgc10 = hit$psgc10[1]))
  }
  NULL
}
