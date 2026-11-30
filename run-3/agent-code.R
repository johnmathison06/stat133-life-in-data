# Clean the California 2024 general election Statewide Database precinct file for
# analysis of U.S. House votes by congressional district.
#
# Input:  data/state_g24_sov_data_by_g24_srprec.csv  (one row per SR precinct)
# Output: data/clean/g24-clean.csv
#
# Decisions taken during the audit:
#   1. CNG* is the U.S. House race. It is the only column family whose ballot
#      structure varies by CDDIST (two Dem slots in CDs 12/16/34, two Rep slots in
#      CD 20, an independent slot in CD 37). USP*, USS* and PRS* each carry exactly
#      one Dem and one Rep slot in every district, i.e. they are statewide races.
#   2. "***" is the Statewide Database small-cell suppression marker (1,974 rows,
#      all with TOTVOTE 1-9). Coerced to NA; the precinct row is retained so
#      missingness stays visible rather than being silently recoded to zero.
#   3. Zero-turnout precincts (5,218 rows) are kept unchanged and unflagged.
#   4. The single district-sentinel row (Tulare FIPS 6059, SRPREC "99999",
#      CDDIST = 0 alongside ADDIST/SDDIST/BEDIST = 0) is dropped: its votes
#      cannot be attributed to a district.
#   5. The five CNG slot columns are kept distinct rather than collapsed to party
#      totals, so same-party candidates stay separable if names are joined later.
#   6. Column names are preserved as-is. Dropped: 20 structurally all-zero columns
#      and the two constants ELECTION ("g24") and GEO_TYPE ("srprec").

library(tidyverse)

in_path  <- "data/state_g24_sov_data_by_g24_srprec.csv"
out_dir  <- "data/clean"
out_path <- file.path(out_dir, "g24-clean.csv")

raw <- read.csv(in_path, stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(!any(duplicated(raw$SRPREC_KEY)))  # unit of observation: one row per SR precinct

# --- Vote columns: "***" -> NA, then numeric ---------------------------------
# Columns describing the precinct itself, plus the two per-file constants.
geo_cols    <- c("COUNTY", "FIPS", "SRPREC", "SRPREC_KEY",
                 "ADDIST", "CDDIST", "SDDIST", "BEDIST", "TOTREG", "TOTVOTE")
const_cols  <- c("ELECTION", "GEO_TYPE")
vote_cols   <- setdiff(names(raw), c(geo_cols, const_cols))
stopifnot(length(vote_cols) == 64)

is_sentinel <- raw$USPDEM01 == "***"
ever_suppressed <- vote_cols[vapply(raw[vote_cols], function(x) any(x == "***"), logical(1))]
stopifnot(length(ever_suppressed) == 44)
# Suppression hits all 44 suppressible columns at once, so any NA in a vote
# column traces back to the marker and not to some other stray code.
for (v in ever_suppressed) stopifnot(identical(raw[[v]] == "***", is_sentinel))
never_suppressed <- setdiff(vote_cols, ever_suppressed)
stopifnot(!any(vapply(never_suppressed, function(v) any(raw[[v]] == "***"), logical(1))))

# Replace the marker first so as.numeric() has only digits left to parse.
for (v in vote_cols) {
  x <- raw[[v]]
  x[x == "***"] <- NA
  raw[[v]] <- as.numeric(x)
}
# Every NA in a vote column should trace back to a suppression marker, i.e. no
# other stray codes ("NA", ".", negative flags) slipped through the conversion.
na_rows <- rowSums(is.na(raw[vote_cols])) > 0
stopifnot(identical(na_rows, is_sentinel))

# --- Drop all-zero and constant columns --------------------------------------
all_zero <- vote_cols[vapply(raw[vote_cols], function(x) all(x == 0, na.rm = TRUE), logical(1))]
stopifnot(length(all_zero) == 20)
drop_cols <- c(all_zero, const_cols)

clean <- raw |>
  filter(CDDIST != 0) |>          # drop the unassigned-district sentinel row
  select(all_of(setdiff(names(raw), drop_cols)))

# --- Report ------------------------------------------------------------------
cat("rows in :", nrow(raw), "\n")
cat("rows out:", nrow(clean), "\n")
cat("columns :", ncol(clean), "\n")
cat("dropped all-zero columns (", length(all_zero), "):", paste(all_zero, collapse = ", "), "\n")
cat("suppressed rows kept with NA votes:", sum(is_sentinel), "\n")
cat("zero-turnout rows retained:", sum(clean$TOTVOTE == 0), "\n\n")

# House vote totals by district, as a spot check that CNG* resolves per district.
house <- clean |>
  transmute(CDDIST,
            dem   = CNGDEM01 + CNGDEM02,
            gop   = CNGREP01 + CNGREP02,
            other = CNGIND01) |>
  group_by(CDDIST) |>
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop") |>
  mutate(dem_share = round(dem / (dem + gop + other), 3))
print(house, n = 10)

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
write.csv(clean, out_path, row.names = FALSE, na = "")
cat("\nwrote", out_path, "\n")
