# =============================================================================
# make_access_codes.R — one access code per LGU, so each LGU sees only its own
# summary at the shared URL. Run from the app folder: source("make_access_codes.R")
#
# Existing codes are KEPT; only LGUs without a code get a new one. To reissue a
# code (e.g., it was shared too widely), delete that row and run again.
# Send each LGU its own code. Keep data/access_codes.csv inside the team.
# =============================================================================

source("R/rat_core.R", encoding = "UTF-8")
source("R/data_source.R", encoding = "UTF-8")

dat <- load_rat_data(read_responses(), paths$psgc, paths$crosswalk)
idx <- dat$lgu_index %>% select(psgc10, lgu_name, label)

# Existing codes: from the access-codes Google Sheet if one is set up
# (RAT_CODES_SHEET_ID), otherwise from data/access_codes.csv. Codes edited or
# reissued in the sheet are therefore kept.
old <- load_access()$codes
if (is.null(old)) old <- data.frame(psgc10 = character(), lgu_name = character(), code = character())
old <- old[, c("psgc10", "lgu_name", "code")]
n_before <- nrow(old)

# 6 characters, no look-alikes (0/O, 1/I/L)
alphabet <- strsplit("ABCDEFGHJKMNPQRSTUVWXYZ23456789", "")[[1]]
new_code <- function(n, taken) {
  out <- character(0)
  while (length(out) < n) {
    cand <- paste(sample(alphabet, 6, replace = TRUE), collapse = "")
    if (!cand %in% c(taken, out)) out <- c(out, cand)
  }
  out
}

todo <- idx %>% filter(!psgc10 %in% old$psgc10)
if (nrow(todo)) {
  set.seed(NULL)
  todo$code <- new_code(nrow(todo), old$code)
  old <- bind_rows(old, todo %>% transmute(psgc10, lgu_name = label, code))
}
write.csv(old %>% arrange(lgu_name), paths$codes, row.names = FALSE)
message(sprintf("%s: %d LGUs (%d new codes).", paths$codes, nrow(old), nrow(todo)))
if (nrow(todo)) {
  message("New LGUs (add these rows to the access-codes Google Sheet):")
  print(as.data.frame(todo %>% transmute(psgc10, lgu_name = label, code)), row.names = FALSE)
}
