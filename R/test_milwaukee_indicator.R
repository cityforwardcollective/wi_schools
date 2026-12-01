# Test for the milwaukee_indicator fix in wi_schools/R/main.R (Dec 2026)
#
# Compares the NEW school_data.RData (from your test build) with the OLD one
# committed in the wisconsink12 repo (HEAD), so run this AFTER the build but
# BEFORE you commit the new data file in wisconsink12.
#
# Run from the wi_schools project root. Stops with an error on any failed check;
# prints review tables along the way.

library(dplyr)

wk12_dir <- "../wisconsink12"
new_file <- file.path(wk12_dir, "data/school_data.RData")
old_file <- tempfile(fileext = ".RData")

# Pull the committed (pre-fix) data file out of git
status <- system2("git", c("-C", wk12_dir, "show", "HEAD:data/school_data.RData"),
                  stdout = old_file)
stopifnot("Couldn't extract old data file from git" = status == 0)

old <- new.env(); load(old_file, envir = old)
new <- new.env(); load(new_file, envir = new)

check <- function(ok, msg) {
  if (isTRUE(ok)) message("PASS: ", msg) else stop("FAIL: ", msg, call. = FALSE)
}

max_yr <- max(new$schools$school_year)
message("Most recent school year in new build: ", max_yr)
check(max_yr == max(old$schools$school_year), "old and new builds have the same latest year")

cols <- c("school_year", "dpi_true_id", "school_name", "accurate_agency_type",
          "milwaukee_indicator", "city", "locale_description")

# 1. Rocketship Stellar is back --------------------------------------------------
stellar <- new$schools |> filter(dpi_true_id == "8002_8136", school_year == max_yr)
print(stellar |> select(all_of(cols)))
check(nrow(stellar) == 1, "Rocketship Stellar (8002_8136) has one row in the latest year")
check(isTRUE(stellar$milwaukee_indicator == 1), "Rocketship Stellar milwaukee_indicator == 1")
check(isTRUE(stellar$city == "Milwaukee"), "Rocketship Stellar city == 'Milwaukee'")

# Collective Montessori: report, but don't fail (confirm its address is in the city)
cm <- new$schools |> filter(dpi_true_id == "8033_8183", school_year == max_yr)
message("Collective Montessori (8033_8183):")
print(cm |> select(all_of(cols)))

# 2. No missing indicators -------------------------------------------------------
na_ind <- new$schools |> filter(school_year == max_yr, is.na(milwaukee_indicator))
if (nrow(na_ind) > 0) print(na_ind |> select(all_of(cols)))
check(nrow(na_ind) == 0, "no NA milwaukee_indicator in the latest year")

# 3. Past years are untouched ----------------------------------------------------
past_old <- old$schools |> filter(school_year != max_yr) |> arrange(school_year, dpi_true_id)
past_new <- new$schools |> filter(school_year != max_yr) |> arrange(school_year, dpi_true_id)
check(isTRUE(all.equal(past_old, past_new, check.attributes = FALSE)),
      "schools table identical to old build for all years before the latest")

# 4. What changed in the latest year? -------------------------------------------
key <- c("school_year", "dpi_true_id")
changed <- full_join(
  old$schools |> filter(school_year == max_yr) |>
    select(all_of(key), school_name, accurate_agency_type,
           old_mi = milwaukee_indicator, old_city = city),
  new$schools |> filter(school_year == max_yr) |>
    select(all_of(key), new_mi = milwaukee_indicator, new_city = city),
  by = key
) |>
  filter(!(old_mi %in% new_mi) | !(old_city %in% new_city))

message("Latest-year rows whose milwaukee_indicator or city changed: ", nrow(changed))
print(count(changed, accurate_agency_type, old_mi, new_mi))

# Every change should be a charter, and should come from a previously missing value
check(all(changed$accurate_agency_type %in%
            c("2r/2x Charter", "Non-Instrumentality Charter", "Partnership")),
      "only independent charters changed")
check(all(is.na(changed$old_mi)), "every changed row had an NA indicator before the fix")

# Nothing that was Milwaukee before should have dropped out
lost <- changed |> filter(old_mi %in% 1, !(new_mi %in% 1))
if (nrow(lost) > 0) print(lost)
check(nrow(lost) == 0, "no school lost milwaukee_indicator == 1")

# Schools newly coded as Milwaukee: should be just Stellar and (probably) Collective Montessori
gained <- changed |> filter(new_mi %in% 1)
message("Newly coded as Milwaukee:")
print(gained |> select(dpi_true_id, school_name, new_city))
check(nrow(gained) <= 2, "at most 2 schools newly coded as Milwaukee")

# 5. Milwaukee school count and report cards -------------------------------------
n_old <- sum(old$schools$school_year == max_yr & old$schools$milwaukee_indicator %in% 1)
n_new <- sum(new$schools$school_year == max_yr & new$schools$milwaukee_indicator %in% 1)
message("Milwaukee schools in ", max_yr, ": old ", n_old, " -> new ", n_new)
check(n_new - n_old == nrow(gained), "Milwaukee school count rose by exactly the newly coded schools")

stellar_rc <- new$report_cards |> filter(dpi_true_id == "8002_8136", school_year == max_yr)
print(stellar_rc |> select(any_of(c("school_year", "dpi_true_id", "report_card_type",
                                    "school_enrollment", "overall_score", "overall_rating"))))
check(nrow(stellar_rc) >= 1, "Rocketship Stellar has a report card in the new build")

# 6. No duplicates ----------------------------------------------------------------
dupes <- new$schools |> count(school_year, dpi_true_id) |> filter(n > 1)
check(nrow(dupes) == 0, "no duplicate school_year x dpi_true_id rows")

message("\nAll checks passed.")