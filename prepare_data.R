# prepare_data.R
# ------------------------------------------------------------------
# Turns a raw Qualtrics CSV export into the de-identified, analysis-ready
# file the Shiny app reads (map_data.csv). Run this after every manual
# export, then redeploy the app. No API required.
#
#   1. Qualtrics: Data & Analysis -> Export & Import -> Export Data -> CSV
#      (keep the default format that includes the ImportId header row).
#      Save it as responses.csv in this folder.
#   2. In R:  source("prepare_data.R")    (or: Rscript prepare_data.R)
#   3. Redeploy the app.
#
# The raw export (responses.csv) holds IP addresses, geolocation, and
# emails. It must NEVER be committed to git or deployed. Only map_data.csv
# (country + the four filter columns, consented rows only) leaves here.

library(qualtRics)
library(dplyr)

RAW_EXPORT <- "responses.csv"   # downloaded from Qualtrics
OUT_FILE   <- "map_data.csv"    # what app.R reads; no personal data

# Must match the constants in app.R --------------------------------
CONSENT_COL      <- "Q2"
CONSENT_REQUIRED <- c("Sharing of data outside the EEA",
                      "Use for educational purposes")

# Q15 side-by-side matrix, 8 interest types:
#   Q15#1_i = "Do you think this constitutes a COI?"  (Yes/No)  -> coi_i
#   Q15#2_i = "Should it be disclosed in a publication?" (Yes/No) -> disc_i
COI_RAW  <- paste0("Q15#1_", 1:8)
DISC_RAW <- paste0("Q15#2_", 1:8)
RENAME   <- c(setNames(paste0("coi_",  1:8), COI_RAW),
              setNames(paste0("disc_", 1:8), DISC_RAW))

KEEP <- c("Q1", "Q3", "Q6", "Q8", "Q9", COI_RAW, DISC_RAW)  # country + filters + COI items

# ------------------------------------------------------------------
stopifnot("responses.csv not found in this folder" = file.exists(RAW_EXPORT))
raw <- read_survey(RAW_EXPORT)

# Drop preview / test responses
is_prev <- rep(FALSE, nrow(raw))
if ("DistributionChannel" %in% names(raw))
  is_prev <- is_prev | tolower(as.character(raw$DistributionChannel)) %in% c("preview", "test")
if ("Status" %in% names(raw))
  is_prev <- is_prev | as.character(raw$Status) %in% c("Survey Preview", "Survey Test")

# Require BOTH consent boxes (cell must contain each required phrase)
has_con <- if (CONSENT_COL %in% names(raw)) {
  v <- as.character(raw[[CONSENT_COL]]); v[is.na(v)] <- ""
  Reduce(`&`, lapply(CONSENT_REQUIRED, function(p) grepl(p, v, fixed = TRUE)))
} else {
  warning("Consent column '", CONSENT_COL, "' not found — NOT filtering on consent.")
  rep(TRUE, nrow(raw))
}

# Keep only real responses (valid Qualtrics ResponseId looks like "R_...")
valid <- if ("ResponseId" %in% names(raw)) grepl("^R_", as.character(raw$ResponseId)) else TRUE

clean <- raw[valid & !is_prev & has_con, , drop = FALSE]

# Keep ONLY map/filter columns — drops IP, email, geo, timestamps, free text
missing <- setdiff(KEEP, names(clean))
if (length(missing))
  warning("Expected columns not found: ", paste(missing, collapse = ", "))
out <- clean[, intersect(KEEP, names(clean)), drop = FALSE]

# Rename the Q15 columns to coi_1..8 / disc_1..8 (only those present).
to_rename <- names(out) %in% names(RENAME)
names(out)[to_rename] <- RENAME[names(out)[to_rename]]

readr::write_csv(out, OUT_FILE, na = "")
message(nrow(out), " consented responses written to ", OUT_FILE,
        "  (", ncol(out), " columns, no personal data)")