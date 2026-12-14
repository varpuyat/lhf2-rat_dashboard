# =============================================================================
# rat_core.R — data loading, LGU resolution and scoring for the RAT summary app
#
# LGU resolution follows RAT_Processing_fixed.Rmd so every respondent lands in
# the same LGU as in the pipeline. Scoring follows the LGU-facing report
# convention used for the Naga City report (12 Nov 2026):
#   * simple averages of 0-3 ratings; "Don't know" / "N/A" / blank never count
#     as zero, they are left out;
#   * a respondent with no rating at all (all DK/NA) is left out of averages;
#   * every item counts equally in a section average;
#   * respondents are reported only in two groups (Health / other offices).
# The pipeline's involvement-weighted scores are NOT used here on purpose:
# LGU readers need numbers they can recompute from the answer counts.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readxl)
  library(stringdist)
})

# ---- Configuration -----------------------------------------------------------

# Read one setting from an environment variable, else secrets/settings.txt
.rat_setting <- function(key, default) {
  e <- Sys.getenv(key, ""); if (nzchar(e)) return(e)
  f <- file.path("secrets", "settings.txt")
  if (file.exists(f)) {
    ln <- grep(paste0("^\\s*", key, "\\s*="), readLines(f, warn = FALSE), value = TRUE)
    if (length(ln)) { v <- trimws(sub("^[^=]*=", "", ln[1])); if (nzchar(v)) return(v) }
  }
  default
}

rat_config <- list(
  responses_sheet = "Form Responses 1",
  psgc_sheet      = "PSGC",

  # Path to the pipeline Rmd. If found, its override tables are used so the
  # app and the pipeline never drift apart. Falls back to R/lgu_overrides.R.
  overrides_rmd_path = "RAT_Processing_fixed.Rmd",

  # Same switches as the pipeline
  # TRUE (default, same as the pipeline): only LGU names in the override
  # tables are accepted. FALSE: names not in the tables are also matched
  # automatically against the PSGC list (useful for demo or new sites whose
  # spellings have not been added yet). Set RAT_REQUIRE_MANUAL_MATCH=FALSE.
  require_manual_match          = !identical(toupper(.rat_setting("RAT_REQUIRE_MANUAL_MATCH", "TRUE")), "FALSE"),
  hospital_to_province_fallback = TRUE,
  province_office_fallback      = TRUE,
  hospital_offices      = c("Hospital Finance", "Chief of Hospital"),
  hospital_name_pattern = "(?i)\\bhospital\\b|\\bdistrict hosp|\\bprovincial hosp|\\bmunicipal hosp|\\b[ms]dh\\b|\\bdh\\b",

  # DIFFERS FROM THE PIPELINE (deliberate): the pipeline routes every
  # hospital-office respondent to the reported province. For HUCs and ICCs the
  # hospital is part of the city-wide system (the Naga City report counts the
  # hospital-finance respondent under Naga City), so a respondent whose LGU
  # name was manually matched to an HUC/ICC stays with that city.
  keep_hospital_in_city_system = TRUE,

  # Respondent groups shown to LGUs (fixed "Respondent Office" values)
  health_offices = c("Health", "Chief of Hospital", "Hospital Finance", "SHF Focal"),
  group_overrides_path = file.path("data", "respondent_group_overrides.csv"),

  # Minimum respondents in EACH group before the group comparison is shown
  # (protects identities and avoids one person driving a "gap").
  min_group_n = 3,
  # Minimum usable respondents before a summary is produced at all
  min_lgu_n   = 2,
  # Share of DK answers on an item that earns a mention
  dk_flag_share = 0.20,
  # Group gap (points) worth mentioning
  gap_flag = 0.75,

  # Shown in the "Want more detail?" box on every summary. Edit the contact.
  report_request_text = paste0(
    "<b>Want more detail?</b> Ask the LHF2 team for the full report: results for ",
    "every question, how offices differ, and which records to check. ",
    "Contact: <i>v.puyat@gmail.com</i>")
)

items_A <- paste0("A", 1:5)
items_B <- paste0("B", 1:11)
items_C <- paste0("C", 1:3)
all_items <- c(items_A, items_B, items_C)

section_names <- c(
  A = "Revenue mobilization and management",
  B = "Absorptive capacity (planning, budgeting, spending)",
  C = "Special Health Fund"
)

item_short <- c(
  A1  = "Locally-sourced revenues stable or improving",
  A2  = "Health budget planning uses a combined view of funds",
  A3  = "Revenue measures & collection consistently implemented",
  A4  = "Funds available for new or expanded health services",
  A5  = "LGU actively seeks external funding",
  B1  = "Roles & staff capacity support planning and budgeting",
  B2  = "Health, budget and finance offices coordinate regularly",
  B3  = "Leadership & governance bodies oversee health financing",
  B4  = "Health spending can be tracked across fund sources",
  B5  = "Health priorities reflected in plans and approved budget",
  B6  = "Health budget prepared and approved on time",
  B7  = "Health budget spent as planned within the year",
  B8  = "Procurement planned and completed on time",
  B9  = "Financial records reconciled across offices",
  B10 = "COA findings addressed and do not recur",
  B11 = "Financial & performance data used in decisions",
  C1  = "SHF established and operational",
  C2  = "Local Health Board actively oversees the SHF",
  C3  = "SHF used for planned programs on schedule"
)

# Answer text for each rating (from the questionnaire), used in the guide and
# the item table so readers see what a "1" on B8 actually meant.
item_anchors <- list(
  A1 = c("—", "Revenues are unstable with no clear direction.", "Revenues are improving due to some actions.", "Revenues show sustained and deliberate growth."),
  A2 = c("Planning uses only one funding source.", "Other funds are known but not used in planning.", "Most funding sources are considered together.", "All major funding sources are combined into one planning view as a routine practice."),
  A3 = c("Revenue measures are weak and collection systems are poor.", "Revenue measures are applied reactively and cover only some sources.", "Revenue measures and collection systems are applied consistently across the main sources.", "Revenue generation is strategic, with systems regularly reviewed and improved."),
  A4 = c("No funds available beyond fixed costs.", "Very limited funds for new programs; depends on external support.", "LGU can support new or expanded services.", "LGU can fund major expansions and new initiatives."),
  A5 = c("No effort to access external funding.", "Efforts are occasional and reactive.", "LGU regularly applies for external funding.", "Systematic and sustained approach to securing external funds."),
  B1 = c("Roles are unclear or contested; staff lack technical knowledge.", "Roles partially defined but inconsistently applied between offices.", "Staff can perform assigned roles with minimal gaps.", "Roles and capacity are institutionalized and sustained."),
  B2 = c("Offices operate independently, with no coordination.", "Coordination is triggered only by specific issues and depends on individuals.", "Offices coordinate regularly with scheduled meetings and follow-up.", "Coordination is institutionalized; issues are addressed early and jointly."),
  B3 = c("—", "Leadership engages only on problems or external requirements.", "Leadership regularly reviews health plans, budgets and performance.", "Strong oversight, with decisions tracked and followed up."),
  B4 = c("Health spending cannot be identified beyond basic budget lines.", "Some coding exists but is applied inconsistently.", "Spending can be tracked across programs and sources with generally consistent coding.", "Fully trackable across programs and sources; reports readily generated."),
  B5 = c("Health plans are not linked to development plans or budgets.", "Plans are referenced but not translated into allocations.", "Most health priorities are reflected in plans and the approved budget.", "Priorities are consistently linked, with documented alignment."),
  B6 = c("Budget is consistently delayed; implementation starts late.", "Often delayed but approved within the first quarter.", "Usually approved on time; implementation starts as scheduled.", "Consistently on time across years."),
  B7 = c("Utilization below 70%.", "Utilization 70–80%.", "Utilization 81–90%.", "Utilization consistently above 90%."),
  B8 = c("Poorly timed, with frequent stockouts.", "Significant delays, with occasional stockouts.", "Generally within planned timelines, rare stockouts.", "Consistently timely, no major stockouts."),
  B9 = c("Not reliably reconciled; persistent discrepancies.", "Occasional or event-driven; frequent delays resolving discrepancies.", "Regular (usually monthly); discrepancies promptly resolved.", "Systematic, with clear protocols and accessible data."),
  B10 = c("Findings persist with little or no corrective action.", "Some findings addressed; recurrence is common.", "Most findings addressed and generally do not recur.", "Resolved at the root cause; sustained reduction in recurrence."),
  B11 = c("Data produced but not used.", "Used occasionally, mainly in response to issues.", "Reviewed annually and informs planning and budgeting.", "Used regularly in mid-year and annual reviews to guide decisions."),
  C1 = c("SHF is not established.", "SHF exists but is not functional.", "SHF is functional but inconsistently implemented.", "SHF is fully operational and institutionalized."),
  C2 = c("LHB has no meaningful involvement beyond signing documents.", "LHB is only occasionally informed; no regular review.", "LHB regularly reviews SHF plans and utilization.", "SHF oversight is a consistent LHB function with regular decisions."),
  C3 = c("SHF largely unused or spent late.", "Partially used; spending uneven and often off-plan.", "Mostly used as planned, with appropriate timing.", "Fully and consistently used as planned throughout the year.")
)

# ---- Small helpers (same behaviour as the pipeline) --------------------------

parse_score <- function(x) {
  x <- trimws(as.character(x))
  num <- suppressWarnings(as.integer(sub("^\\s*([0-9]+).*$", "\\1", x)))
  num[!grepl("^\\s*[0-9]", x)] <- NA_integer_
  num[x == "" | is.na(x)] <- NA_integer_
  num
}

classify_response <- function(x) {
  x <- trimws(as.character(x))
  dplyr::case_when(
    is.na(x) | x == ""                                   ~ "blank",
    grepl("^\\s*[0-9]", x)                               ~ "scored",
    grepl("^N/?A|Not Applicable", x, ignore.case = TRUE) ~ "NA",
    grepl("^DK|Don.t Know", x, ignore.case = TRUE)       ~ "DK",
    TRUE                                                 ~ "other"
  )
}

normalize_name <- function(x) {
  x <- iconv(as.character(x), to = "ASCII//TRANSLIT")
  x <- toupper(x)
  x <- gsub("[^A-Z0-9 ]", " ", x)
  drop <- c("PROVINCIAL GOVERNMENT OF","CITY GOVERNMENT OF","MUNICIPAL GOVERNMENT OF",
            "PROVINCE OF","MUNICIPALITY OF","CITY OF","GOVERNMENT OF",
            "PROVINCE","MUNICIPALITY","CITY","LGU","DE BASILAN")
  for (d in drop) x <- gsub(paste0("\\b", d, "\\b"), " ", x)
  trimws(gsub("\\s+", " ", x))
}

lgu_type_to_level <- c(
  "PROVINCE" = "Prov", "MUNICIPALITY" = "Mun", "CITY" = "City",
  "COMPONENT CITY" = "City", "INDEPENDENT COMPONENT CITY" = "City", "ICC" = "City",
  "HIGHLY URBANIZED CITY" = "City", "HUC" = "City"
)
type_to_level <- function(t) {
  key <- toupper(trimws(as.character(t)))
  lvl <- unname(lgu_type_to_level[key])
  miss <- is.na(lvl)
  if (any(miss)) {
    lvl[miss] <- dplyr::case_when(
      grepl("PROVINCE", key[miss])                  ~ "Prov",
      grepl("CITY|\\bHUC\\b|\\bICC\\b", key[miss])  ~ "City",
      grepl("MUNICIPAL", key[miss])                 ~ "Mun",
      TRUE                                          ~ NA_character_)
  }
  lvl
}

zero_pad10 <- function(x) {
  x <- trimws(as.character(x))
  short <- !is.na(x) & x != "" & nchar(x) < 10
  x[short] <- paste0(strrep("0", 10 - nchar(x[short])), x[short])
  x[x == ""] <- NA_character_
  x
}

coerce_timestamp <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (is.numeric(x)) return(as.POSIXct(x * 86400, origin = "1899-12-30", tz = "UTC"))
  # Text timestamps (e.g. from the Google Sheet, "11/12/2026 14:02:06") are
  # Manila wall-clock times. They are labelled UTC, exactly as readxl labels
  # the same cells, so both sources produce identical keys.
  x <- trimws(as.character(x))
  out <- as.POSIXct(x, format = "%m/%d/%Y %H:%M:%S", tz = "UTC")
  miss <- is.na(out) & !is.na(x)
  if (any(miss)) out[miss] <- as.POSIXct(x[miss], format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  miss <- is.na(out) & !is.na(x)
  if (any(miss)) out[miss] <- as.POSIXct(x[miss], format = "%m/%d/%Y", tz = "UTC")
  out
}

`%||%` <- function(a, b) if (is.null(a)) b else a

#' Drop columns that identify a person or hold free text, as soon as data is
#' read. Nothing downstream needs them, and they must never reach a hosted app.
deidentify <- function(raw) {
  drop <- grepl("^(Respondent Name|Respondent Designation|Email|Please explain|Anything else|Feedback on this instrument|Notes on involvement|Column [0-9]+)",
                trimws(names(raw)), ignore.case = TRUE)
  raw[, !drop, drop = FALSE]
}

# ---- Overrides: read from the pipeline Rmd when available --------------------

load_overrides <- function(rmd_path = rat_config$overrides_rmd_path,
                           fallback = file.path("R", "lgu_overrides.R")) {
  env <- new.env()
  from_rmd <- FALSE
  if (!is.null(rmd_path) && file.exists(rmd_path)) {
    src <- readLines(rmd_path, warn = FALSE, encoding = "UTF-8")
    s1 <- grep("^manual_overrides <- c\\(", src)
    s2 <- grep("^manual_overrides_typed <- tibble::tribble\\(", src)
    if (length(s1) == 1 && length(s2) == 1) {
      e2 <- s2 - 1 + which(grepl("^\\)\\s*$", src[s2:length(src)]))[1]
      ok <- tryCatch({
        eval(parse(text = src[s1:(s2 - 1)]), envir = env)
        eval(parse(text = src[s2:e2]), envir = env)
        TRUE
      }, error = function(e) FALSE)
      from_rmd <- ok
    }
  }
  if (!from_rmd) sys.source(fallback, envir = env)
  list(manual = env$manual_overrides, typed = env$manual_overrides_typed,
       source = if (from_rmd) rmd_path else fallback)
}

# ---- PSGC --------------------------------------------------------------------

load_psgc <- function(psgc_path, sheet = rat_config$psgc_sheet,
                      cache = file.path("data", "psgc_lookup.rds")) {
  # The small cached lookup is all the app needs; on a hosted server only the
  # .rds is deployed, not the 3 MB workbook.
  if (file.exists(cache) && (!file.exists(psgc_path) || file.mtime(cache) >= file.mtime(psgc_path)))
    return(readRDS(cache))
  if (!file.exists(psgc_path)) stop("PSGC datafile not found: ", psgc_path)
  psgc <- suppressMessages(read_excel(psgc_path, sheet = sheet, col_types = "text"))
  names(psgc)[1:4] <- c("psgc10", "psgc_name", "corr_code", "geo_level")
  cc_idx <- which(tolower(trimws(names(psgc))) == "city class")
  if (length(cc_idx) == 1) names(psgc)[cc_idx] <- "city_class" else psgc$city_class <- NA_character_
  psgc <- psgc %>%
    filter(geo_level %in% c("Prov", "City", "Mun")) %>%
    transmute(psgc10 = zero_pad10(psgc10),
              psgc_name = trimws(psgc_name),       # trailing-space fix (see memory)
              geo_level,
              city_class = toupper(trimws(city_class)),
              norm = normalize_name(psgc_name))
  saveRDS(psgc, cache)
  psgc
}

# ---- Main loader ---------------------------------------------------------------

#' Return one row per respondent with LGU assigned.
#' `responses` is either a path to the .xlsx export or a data frame already read
#' (e.g. from the Google Sheet by read_responses() in R/data_source.R).
load_rat_data <- function(responses, psgc_path, crosswalk_path = NULL,
                          cfg = rat_config, fixes = NULL) {

  ov   <- load_overrides(cfg$overrides_rmd_path)
  psgc <- load_psgc(psgc_path, cfg$psgc_sheet)
  psgc_level <- setNames(psgc$geo_level, psgc$psgc10)
  psgc_class <- setNames(psgc$city_class, psgc$psgc10)
  psgc_names <- setNames(psgc$psgc_name, psgc$psgc10)

  raw <- if (is.data.frame(responses)) responses else
    deidentify(read_excel(responses, sheet = cfg$responses_sheet, .name_repair = "minimal"))
  empty <- vapply(raw, function(v) all(is.na(v) | trimws(as.character(v)) == ""), logical(1))
  raw <- raw[, !empty, drop = FALSE]
  col_of <- function(nm) {
    hit <- which(trimws(names(raw)) == nm)
    # v2 of the form added wording to some headers, e.g.
    # "LGU Name (Province/Municipality/City/HUC)"
    if (!length(hit)) hit <- which(startsWith(trimws(names(raw)), paste0(nm, " ")) |
                                   startsWith(trimws(names(raw)), paste0(nm, "(")))
    if (!length(hit)) stop("Missing expected column in the responses sheet: ", nm)
    names(raw)[hit[1]]
  }
  # LGU name: the dropdown version of the form creates one "LGU Name" column per
  # province section (plus the typed "not listed" answer and the old free-text
  # column). Each respondent answers only one of them, so they are merged.
  lgu_name_answers <- function() {
    cand <- which(startsWith(trimws(names(raw)), "LGU Name"))
    if (!length(cand)) stop("Missing expected column in the responses sheet: LGU Name")
    vals <- as.character(raw[[cand[1]]])
    for (h in cand[-1]) {
      v <- as.character(raw[[h]])
      fill <- (is.na(vals) | trimws(vals) == "") & !is.na(v) & trimws(v) != ""
      vals[fill] <- v[fill]
    }
    vals
  }
  # Office: use the column holding the fixed list of offices. In v2 of the form
  # "Respondent Office" became free text and the fixed list moved to
  # "Respondent Office 2".
  office_levels_fixed <- c("Health", "Chief of Hospital", "Hospital Finance", "Budget",
                           "Treasury", "Accounting", "Planning", "SHF Focal", "LHB Member", "Other")
  office_col <- function() {
    cand <- which(startsWith(trimws(names(raw)), "Respondent Office"))
    if (!length(cand)) stop("Missing expected column in the responses sheet: Respondent Office")
    share <- vapply(cand, function(h) {
      v <- trimws(as.character(raw[[h]])); v <- v[!is.na(v) & v != ""]
      if (!length(v)) 0 else mean(v %in% office_levels_fixed)
    }, numeric(1))
    names(raw)[cand[which.max(share)]]
  }
  raw <- raw[!is.na(raw[[col_of("Timestamp")]]), , drop = FALSE]

  # Each item's answers. A form edit (question deleted and re-added) can leave
  # TWO columns for the same item, each holding part of the answers; these are
  # merged row by row (first non-empty answer wins).
  item_vals <- lapply(setNames(all_items, all_items), function(it) {
    hit <- which(grepl(paste0("^\\s*", it, "\\b|^\\s*", it, "\\."), names(raw)))
    # Newer form versions split some items into sub-questions (e.g. B8a = the
    # 0-3 rating, B8b = a checkbox list of procurement problems; change log C7).
    # Use the sub-question whose answers are 0-3 ratings / "Don't know".
    if (!length(hit)) {
      sub <- which(grepl(paste0("^\\s*", it, "[a-z]\\b|^\\s*", it, "[a-z]\\."), names(raw)))
      if (length(sub)) {
        rating_share <- vapply(sub, function(h) {
          v <- trimws(as.character(raw[[h]])); v <- v[!is.na(v) & v != ""]
          if (!length(v)) return(0)
          mean(grepl("^[0-3]\\b|^[0-3]\\s*[-.:)]|^DK|Don.t Know|^N/?A", v, ignore.case = TRUE))
        }, numeric(1))
        if (max(rating_share) >= 0.8) {
          hit <- sub[which.max(rating_share)]
          message("Item ", it, ": using sub-question '", substr(trimws(names(raw)[hit]), 1, 60), "'.")
        }
      }
    }
    if (!length(hit)) stop("No column found for item ", it, ". Headers starting with ",
                           substr(it, 1, 1), ": ",
                           paste(grep(paste0("^\\s*", substr(it, 1, 1)), names(raw), value = TRUE), collapse = " | "))
    vals <- as.character(raw[[hit[1]]])
    for (h in hit[-1]) {
      v <- as.character(raw[[h]])
      fill <- (is.na(vals) | trimws(vals) == "") & !is.na(v) & trimws(v) != ""
      vals[fill] <- v[fill]
    }
    if (length(hit) > 1) message("Item ", it, ": merged ", length(hit), " columns.")
    vals
  })
  explain_cols <- grep("^Please explain your answer", names(raw), value = TRUE)
  other_text_cols <- grep("^Anything else|^Feedback on this instrument|^Notes on involvement",
                          names(raw), value = TRUE)
  inv_pat <- c(Planning = "Planning", Authorization = "Authorization",
               Execution = "Execution", Accountability = "Accountability")
  inv_col <- vapply(inv_pat, function(p) {
    hit <- which(grepl("[Ii]nvolvement", names(raw)) & grepl(p, names(raw)))
    if (length(hit) != 1) NA_character_ else names(raw)[hit]
  }, character(1))

  resp <- tibble(
    row_in_sheet = seq_len(nrow(raw)) + 1L,
    timestamp = coerce_timestamp(raw[[col_of("Timestamp")]]),
    raw_name  = lgu_name_answers(),
    lgu_type  = as.character(raw[[col_of("LGU Type")]]),
    province  = as.character(raw[[col_of("Province")]]),
    office    = trimws(as.character(raw[[office_col()]]))
  )
  for (it in all_items) {
    resp[[it]] <- parse_score(item_vals[[it]])
    resp[[paste0(it, "_st")]] <- classify_response(item_vals[[it]])
  }
  for (ph in names(inv_col)) {
    resp[[paste0("inv_", ph)]] <- if (is.na(inv_col[[ph]])) NA_integer_ else parse_score(raw[[inv_col[[ph]]]])
  }
  # Free-text columns are removed by deidentify(); nothing here uses them.
  resp$n_comments <- 0L

  # --- Province prefix lookup (reported province -> PSGC 5-digit prefix) ----
  prov_tbl <- psgc %>% filter(geo_level == "Prov") %>%
    transmute(pn = normalize_name(psgc_name), prefix = substr(psgc10, 1, 5)) %>%
    filter(pn != "") %>% distinct(pn, .keep_all = TRUE)
  prov_prefix_lookup <- setNames(prov_tbl$prefix, prov_tbl$pn)
  # "Davao de Oro (Compostela Valley)" -> "Davao de Oro"
  reported_prov_prefix <- function(p) unname(prov_prefix_lookup[normalize_name(gsub("\\(.*?\\)", " ", p))])

  # --- Resolve each distinct (name, type, province) key ----------------------
  norm_key <- function(x) trimws(gsub("\\s+", " ", as.character(x)))
  ov_keys  <- norm_key(names(ov$manual))
  ov_typed_lvl <- vapply(ov$typed$lgu_type, type_to_level, character(1))

  # Dropdown options of the form (tools/make_form_lgu_options.R). An answer that
  # is exactly one of these labels, within the respondent's province section,
  # is matched straight to its PSGC code.
  opt_path <- file.path("data", "form_lgu_options.csv")
  opts <- if (file.exists(opt_path)) read.csv(opt_path, colClasses = "character", encoding = "UTF-8") else NULL
  opt_key <- function(x) toupper(trimws(gsub("\\s+", " ", as.character(x))))
  match_option <- function(raw_name, province) {
    if (is.null(opts) || is.na(raw_name)) return(NA_character_)
    pre <- reported_prov_prefix(province)
    sec <- if (is.na(pre)) "OTHER" else pre
    hit <- opts$psgc10[opts$section_key == sec & opt_key(opts$label) == opt_key(raw_name)]
    if (length(hit) == 1) hit else NA_character_
  }

  # --- Team name fixes (name-fixes sheet / data/name_fixes.csv) -------------
  # Columns: typed_name, province (optional), lgu (a dropdown label from
  # data/form_lgu_options.csv, or a 10-digit PSGC code).
  fix_code <- function(lgu, pre) {
    lgu <- trimws(as.character(lgu))
    if (grepl("^[0-9]{9,10}$", lgu)) return(zero_pad10(lgu))
    if (is.null(opts)) return(NA_character_)
    m <- opts$psgc10[opt_key(opts$label) == opt_key(lgu) & (is.na(pre) | opts$section_key == pre)]
    if (!length(m)) m <- opts$psgc10[opt_key(opts$label) == opt_key(lgu)]
    if (length(unique(m)) == 1) m[1] else NA_character_
  }
  if (!is.null(fixes) && nrow(fixes)) {
    fixes <- as.data.frame(fixes, stringsAsFactors = FALSE)
    if (is.null(fixes$province)) fixes$province <- NA_character_
    fixes$pre  <- vapply(fixes$province, function(p) if (is.na(p) || !nzchar(trimws(p))) NA_character_ else reported_prov_prefix(p), character(1))
    fixes$code <- mapply(fix_code, fixes$lgu, fixes$pre)
  }
  match_fix <- function(raw_name, province) {
    if (is.null(fixes) || !nrow(fixes) || is.na(raw_name)) return(NA_character_)
    pre <- reported_prov_prefix(province)
    hit <- fixes$code[opt_key(fixes$typed_name) == opt_key(raw_name) & !is.na(fixes$code) &
                      (is.na(fixes$pre) | (!is.na(pre) & fixes$pre == pre))]
    if (length(hit)) hit[1] else NA_character_
  }

  # --- Province-aware suggestion for names not in any list -----------------
  # Looks first among the LGUs of the respondent's own province (so a common
  # name like "San Jose" cannot land in another province); a respondent who
  # says they are a Province is compared with province names.
  prov_rows <- psgc[psgc$geo_level == "Prov", ]
  suggest <- function(raw_name, lgu_type, province) {
    target <- normalize_name(raw_name)
    if (is.na(raw_name) || !nzchar(target)) return(c(NA, "none", "0"))
    jw <- function(cands) 1 - stringdist::stringdist(target, normalize_name(cands), method = "jw", p = 0.1)
    if (identical(type_to_level(lgu_type), "Prov")) {
      sc <- jw(prov_rows$psgc_name); i <- which.max(sc)
      return(c(prov_rows$psgc10[i], "auto_province", as.character(round(sc[i], 3))))
    }
    pre <- reported_prov_prefix(province)
    if (!is.null(opts)) {
      pool <- opts[opts$section_key == (if (is.na(pre)) "OTHER" else pre) & opts$kind != "Province", ]
      if (nrow(pool)) {
        sc <- pmax(jw(pool$label), jw(unname(setNames(psgc$psgc_name, psgc$psgc10)[pool$psgc10])), na.rm = TRUE)
        i <- which.max(sc)
        if (sc[i] >= 0.93 || is.na(pre)) return(c(pool$psgc10[i], "auto_in_province", as.character(round(sc[i], 3))))
      }
    }
    # Last resort: anywhere in the country at that level (suggestion only)
    lvl <- type_to_level(lgu_type)
    cand <- if (is.na(lvl)) psgc else psgc[psgc$geo_level == lvl, ]
    sc <- jw(cand$psgc_name); i <- which.max(sc)
    c(cand$psgc10[i], "auto_anywhere", as.character(round(sc[i], 3)))
  }

  resolve_one <- function(raw_name, lgu_type, province) {
    rn <- norm_key(raw_name)
    fc <- match_fix(raw_name, province)
    if (!is.na(fc)) return(c(fc, "fix", "1"))
    oc <- match_option(raw_name, province)
    if (!is.na(oc)) return(c(oc, "manual", "1"))
    if (!is.na(raw_name)) {
      want <- type_to_level(lgu_type)
      hit <- ov$typed[norm_key(ov$typed$raw_name) == rn & !is.na(want) & ov_typed_lvl == want, ]
      if (nrow(hit) == 1) return(c(hit$psgc10[1], "manual", "1"))
      mi <- match(rn, ov_keys)
      if (!is.na(mi)) return(c(unname(ov$manual[[mi]]), "manual", "1"))
    }
    suggest(raw_name, lgu_type, province)
  }

  keys <- resp %>% distinct(raw_name, lgu_type, province)
  res  <- t(mapply(resolve_one, keys$raw_name, keys$lgu_type, keys$province))
  keys$psgc10 <- res[, 1]; keys$match_method <- res[, 2]
  keys$match_score <- as.numeric(res[, 3])
  keys <- keys %>%
    mutate(hospital_name = grepl(cfg$hospital_name_pattern, raw_name, perl = TRUE),
           suggest_psgc10 = psgc10, suggest_score = match_score,
           resolution = case_when(
             match_method %in% c("manual", "fix")                 ~ "scored",
             hospital_name & cfg$hospital_to_province_fallback    ~ "hospital->province",
             cfg$require_manual_match                             ~ "QUARANTINED",
             match_method %in% c("auto_in_province", "auto_province") &
               match_score >= 0.93                                ~ "scored",
             TRUE                                                 ~ "QUARANTINED"),
           match_method = ifelse(match_method == "fix", "manual", match_method),
           auto_accepted = resolution == "scored" & match_method %in% c("auto_in_province", "auto_province"))

  resp <- resp %>%
    left_join(keys, by = c("raw_name", "lgu_type", "province")) %>%
    mutate(psgc10 = ifelse(resolution == "QUARANTINED", NA_character_, psgc10),
           .rep_prefix = vapply(province, reported_prov_prefix, character(1)),
           .is_hosp = hospital_name | office %in% cfg$hospital_offices,
           .in_city_system = match_method %in% c("manual", "auto_in_province") & !is.na(psgc10) &
             unname(psgc_class[psgc10]) %in% c("HUC", "ICC"),
           .hosp_assign = cfg$hospital_to_province_fallback & .is_hosp & !is.na(.rep_prefix) &
             !(cfg$keep_hospital_in_city_system & .in_city_system),
           psgc10 = ifelse(.hosp_assign, paste0(.rep_prefix, "00000"), psgc10),
           resolution = case_when(
             .hosp_assign                                           ~ "scored",
             resolution == "hospital->province" & !.hosp_assign     ~ "QUARANTINED",
             TRUE                                                   ~ resolution),
           .prov_assign = cfg$province_office_fallback & type_to_level(lgu_type) %in% "Prov" &
             !is.na(.rep_prefix) & resolution == "QUARANTINED" & !.hosp_assign,
           psgc10 = ifelse(.prov_assign, paste0(.rep_prefix, "00000"), psgc10),
           resolution = ifelse(.prov_assign, "scored", resolution),
           psgc10 = ifelse(resolution == "QUARANTINED", NA_character_, psgc10),
           placed_by_province = .prov_assign, reported_prefix = .rep_prefix) %>%
    select(-starts_with("."))

  # --- LGU attributes ----------------------------------------------------------
  prov_name_by_prefix <- psgc %>% filter(geo_level == "Prov") %>%
    transmute(prefix = substr(psgc10, 1, 5), prov_name = psgc_name) %>%
    distinct(prefix, .keep_all = TRUE)
  prov_name_by_prefix <- setNames(prov_name_by_prefix$prov_name, prov_name_by_prefix$prefix)

  resp <- resp %>%
    mutate(
      lgu_name   = unname(psgc_names[psgc10]),
      geo_level  = unname(psgc_level[psgc10]),
      city_class = unname(psgc_class[psgc10]),
      parent_province = unname(prov_name_by_prefix[substr(psgc10, 1, 5)]),
      lgu_kind = case_when(
        geo_level == "Prov"                       ~ "Province",
        geo_level == "City" & city_class == "HUC" ~ "Highly urbanized city",
        geo_level == "City" & city_class == "ICC" ~ "Independent component city",
        geo_level == "City" & is.na(parent_province) ~ "City (no parent province)",
        geo_level == "City"                       ~ "Component city",
        geo_level == "Mun"                        ~ "Municipality",
        TRUE                                      ~ NA_character_),
      # RA 11223 s.20: provinces, HUCs and ICCs hold the SHF. Component
      # cities and municipalities pool into the province's SHF.
      fund_role = case_when(
        geo_level == "Prov" | city_class %in% c("HUC", "ICC") ~ "holds",
        lgu_kind == "City (no parent province)"               ~ "pending",
        TRUE                                                  ~ "pools"),
      office = ifelse(is.na(office) | office == "", "(office not stated)", office),
      group  = ifelse(office %in% cfg$health_offices, "Health", "Other offices"),
      n_rated = rowSums(!is.na(across(all_of(all_items)))),
      usable  = n_rated > 0
    )

  # Team judgment calls: respondents whose office was entered as "Other" (or
  # left blank) but whose role clearly belongs to one group. Kept in a small
  # CSV keyed on timestamp + typed LGU name so every call is visible/auditable.
  if (!is.null(cfg$group_overrides_path) && file.exists(cfg$group_overrides_path)) {
    go <- read.csv(cfg$group_overrides_path, stringsAsFactors = FALSE)
    if (nrow(go)) {
      key_resp <- paste(format(resp$timestamp, "%Y-%m-%d %H:%M:%S", tz = "UTC"), norm_key(resp$raw_name))
      key_go   <- paste(trimws(go$timestamp), norm_key(go$raw_name))
      m <- match(key_resp, key_go)
      resp$group_override <- !is.na(m)
      resp$group[!is.na(m)] <- go$group[m[!is.na(m)]]
    }
  }
  if (is.null(resp$group_override)) resp$group_override <- FALSE

  crosswalk <- if (!is.null(crosswalk_path) && file.exists(crosswalk_path))
    read.csv(crosswalk_path, stringsAsFactors = FALSE) else NULL

  lgu_index <- resp %>%
    filter(!is.na(psgc10)) %>%
    group_by(psgc10, lgu_name, lgu_kind, parent_province, fund_role) %>%
    summarise(n_records = n(), n_usable = sum(usable),
              first = min(timestamp), last = max(timestamp), .groups = "drop") %>%
    mutate(label = ifelse(lgu_kind == "Province" | is.na(parent_province),
                          sprintf("%s (%s)", lgu_name, lgu_kind),
                          sprintf("%s, %s (%s)", lgu_name, parent_province, lgu_kind))) %>%
    arrange(lgu_name)

  # --- "Needs checking" list for the team --------------------------------
  nm <- function(code) ifelse(is.na(code), NA_character_, unname(psgc_names[code]))
  in_section <- function(code, pre) {
    if (is.null(opts)) return(rep(TRUE, length(code)))
    sec <- ifelse(is.na(pre), "OTHER", pre)
    paste(sec, code) %in% paste(opts$section_key, opts$psgc10)
  }
  review <- resp %>%
    group_by(raw_name, lgu_type, province) %>%
    summarise(responses = n(), psgc10 = first(psgc10), method = first(match_method),
              suggest_psgc10 = first(suggest_psgc10), score = first(suggest_score),
              by_prov = any(placed_by_province, na.rm = TRUE),
              auto_acc = any(auto_accepted, na.rm = TRUE),
              pre = first(reported_prefix), .groups = "drop") %>%
    # Only what needs a person: exact matches, hospital staff routed to their
    # province, and provincial offices placed under their province are fine.
    mutate(auto = auto_acc & !by_prov & !is.na(psgc10) & psgc10 == suggest_psgc10,
           issue = case_when(
             is.na(psgc10)                                          ~ "1 Not matched (left out)",
             !by_prov & !is.na(pre) & !in_section(psgc10, pre)      ~ "2 LGU is not in the province they picked",
             auto & score < 0.999                                   ~ "3 Close match, not exact: please confirm",
             TRUE                                                   ~ NA_character_),
           assigned = nm(psgc10),
           # In the same wording as the form lists, so it can be pasted into the
           # name-fixes sheet as-is
           sug_label = if (is.null(opts)) nm(suggest_psgc10) else
             coalesce(opts$label[match(suggest_psgc10, opts$psgc10)], nm(suggest_psgc10)),
           suggestion = ifelse(is.na(psgc10) & !is.na(suggest_psgc10) & score >= 0.75,
                               sprintf("%s (%.0f%% similar)", sug_label, 100 * score), NA_character_)) %>%
    filter(!is.na(issue)) %>%
    arrange(issue, desc(responses)) %>%
    mutate(issue = sub("^[0-9] ", "", issue)) %>%
    select(issue, typed_name = raw_name, lgu_type, province, responses, assigned, suggestion)

  list(resp = resp, lgu_index = lgu_index, crosswalk = crosswalk, review = review,
       n_unresolved = sum(is.na(resp$psgc10)),
       overrides_source = ov$source,
       loaded_at = Sys.time(),
       responses_file = if (is.data.frame(responses)) attr(responses, "source_label") %||% "data frame" else basename(responses))
}

# ---- Item statistics -----------------------------------------------------------

item_stats <- function(d) {
  lapply(all_items, function(it) {
    s  <- d[[it]]; st <- d[[paste0(it, "_st")]]
    sc <- s[!is.na(s)]
    tibble(item = it,
           n = length(sc),
           mean = if (length(sc)) mean(sc) else NA_real_,
           n0 = sum(sc == 0), n1 = sum(sc == 1), n2 = sum(sc == 2), n3 = sum(sc == 3),
           n_dk = sum(st == "DK"), n_na = sum(st == "NA"), n_blank = sum(st %in% c("blank", "other")),
           min = if (length(sc)) min(sc) else NA_integer_,
           max = if (length(sc)) max(sc) else NA_integer_)
  }) %>% bind_rows() %>%
    mutate(section = substr(item, 1, 1),
           low  = n0 + n1,
           spread = max - min,
           dk_share = n_dk / pmax(n + n_dk, 1))
}

#' Everything needed for one LGU's summary.
summarise_lgu <- function(dat, psgc, date_from = NULL, date_to = NULL, cfg = rat_config) {
  d_all <- dat$resp %>% filter(psgc10 == !!psgc)
  if (!is.null(date_from)) d_all <- d_all %>% filter(as.Date(timestamp) >= as.Date(date_from))
  if (!is.null(date_to))   d_all <- d_all %>% filter(as.Date(timestamp) <= as.Date(date_to))
  info <- dat$lgu_index %>% filter(psgc10 == !!psgc)
  d <- d_all %>% filter(usable)

  it <- item_stats(d)

  # Section C: for LGUs that pool into the province's SHF, answers describe
  # the PROVINCE's fund as seen from the LGU (vantage view).
  c_mode <- switch(info$fund_role[1], holds = "own", pools = "vantage", pending = "pending", "own")

  sec <- it %>% filter(!is.na(mean)) %>% group_by(section) %>%
    summarise(mean = mean(mean), n_items = n(), .groups = "drop")

  # Groups
  grp_n <- d %>% count(group)
  n_h <- sum(grp_n$n[grp_n$group == "Health"]); n_o <- sum(grp_n$n[grp_n$group == "Other offices"])
  show_groups <- n_h >= cfg$min_group_n && n_o >= cfg$min_group_n
  grp <- NULL
  if (show_groups) {
    gh <- item_stats(d %>% filter(group == "Health")) %>% select(item, h_mean = mean, h_n = n)
    go <- item_stats(d %>% filter(group == "Other offices")) %>% select(item, o_mean = mean, o_n = n)
    grp <- gh %>% inner_join(go, by = "item") %>% mutate(gap = h_mean - o_mean)
  }

  # Everyone else in the workbook (for an optional, unweighted reference)
  others <- dat$resp %>% filter(usable, !is.na(psgc10), psgc10 != !!psgc)
  ref <- item_stats(others) %>% select(item, ref_mean = mean, ref_n = n)

  # Involvement in budget stages (moderately/substantially = 3 or 4)
  inv <- tibble(stage = c("Planning", "Authorization", "Execution", "Accountability")) %>%
    rowwise() %>%
    mutate(answered = sum(!is.na(d[[paste0("inv_", stage)]])),
           involved = sum(d[[paste0("inv_", stage)]] >= 3, na.rm = TRUE)) %>% ungroup()

  # Respondent-level overall averages (for "is one person driving this?")
  resp_means <- rowMeans(as.matrix(d[, all_items]), na.rm = TRUE)
  overall <- mean(it$mean, na.rm = TRUE)
  loo <- if (nrow(d) >= 4) vapply(seq_len(nrow(d)), function(i)
    mean(item_stats(d[-i, ])$mean, na.rm = TRUE), numeric(1)) else numeric(0)

  list(
    psgc10 = psgc, info = info, d = d,
    n_records = nrow(d_all), n_usable = nrow(d), n_excluded = nrow(d_all) - nrow(d),
    n_health = n_h, n_other = n_o, show_groups = show_groups,
    items = it, sections = sec, groups = grp, reference = ref,
    involvement = inv, c_mode = c_mode,
    n_dk = sum(it$n_dk), n_answers = sum(it$n + it$n_dk + it$n_na + it$n_blank),
    n_comments = sum(d$n_comments),
    first = if (nrow(d_all)) min(d_all$timestamp) else NA,
    last  = if (nrow(d_all)) max(d_all$timestamp) else NA,
    overall = overall, loo_range = if (length(loo)) range(loo) else c(NA, NA),
    resp_means = resp_means,
    enough = nrow(d) >= cfg$min_lgu_n
  )
}
