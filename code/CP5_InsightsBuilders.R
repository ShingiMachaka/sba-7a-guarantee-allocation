# =====================================================================
# KSB-622 CP5 | Insights Builders | Method Development & Evaluation
# One script, raw files -> every table, number and figure in the write-up.
#
# Contents
#   0. Setup: packages, paths, fixed design choices, input-file check
#   1. Load the SBA 7(a) files, build the outcome, join Census ACS county poverty (1b)
#   2. Data decisions: outcome-review drop, unknown-poverty tests (2b), extreme-value rules, EXEMPT check
#   3. Features known at approval, then the out-of-time split (3b)
#   4. Metrics (PR-AUC, Brier, calibration slope, precision/recall/F1)
#   5. Models M1-M9: baseline, logistic regression, random forests, XGBoost (with calibration)
#   6. Selection on validation data only, then one test-set evaluation and diagnostics
#   7. Segments (state x NAICS sector x poverty tier) and the allocation LP (lpSolve), compared with a heuristic
#   8. One-at-a-time sensitivity analysis, jobs-versus-equity-floor curve, out-of-time allocation check
#   9. Robustness checks (repeated records, EXEMPT loans, job-count cap), data rules, decision log
#
# Run:  Rscript CP5_InsightsBuilders.R <input folder> <output folder>
# Input folder must hold the two SBA files (as of June 30, 2026)
#   FOIA_7a_FY2010_FY2019_asof_260630.csv, FOIA_7a_FY2020_Present_asof_260630.csv
# and the Census ACS 5-year county files, one per approval year: acs5_2010_county.txt ... acs5_2020_county.txt (.json also accepted)
# (If a year is missing the script uses the nearest available year and says so in the log and in decisions.json.)
# Packages: data.table, ranger, xgboost, lpSolve, pROC, ggplot2, jsonlite
# =====================================================================
suppressPackageStartupMessages({
  library(data.table); library(ranger); library(xgboost)
  library(lpSolve);    library(pROC);   library(ggplot2); library(jsonlite)
})
`%||%` <- function(a, b) if (is.null(a)) b else a   # base R < 4.4 lacks this
set.seed(622)                                   # every random step below is reproducible

args    <- commandArgs(trailingOnly = TRUE)
IN_DIR  <- if (length(args) >= 1) args[1] else "."
OUT_DIR <- if (length(args) >= 2) args[2] else "out_cp5"
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
NTHREAD <- 2                                    # fixed so the random forest gives the same result on every machine

# ---- fixed design choices ----
TRAIN_FY <- 2010:2015      # fit models
CAL_FY   <- 2016           # early stopping (XGBoost) and calibration fit
VALID_FY <- 2017           # model selection scored here (never used for fitting)
TEST_FY  <- 2018:2020      # final test, scored once; also the allocation cohort
WINDOW_M <- 60             # outcome: charged off within 60 months of approval
HP_CUT   <- 0.20           # high-poverty county = poverty rate >= 20%
MIN_SEG  <- 30             # segments with < 30 training/validation loans (FY2010-17) are merged
CAP_LO   <- 0.5; CAP_HI <- 1.5   # capacity band on historical dollars

save_tab <- function(x, name) fwrite(x, file.path(OUT_DIR, paste0(name, ".csv")))
pct <- function(x, d = 2) ifelse(x > 0 & x < 10^-d/100, paste0("<", 10^-d, "%"), sprintf(paste0("%.", d, "f%%"), 100*x))
log_msg <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), ..., "\n", sep = "")

# =====================================================================
# 1. LOAD AND PREPARE
# =====================================================================
f1 <- file.path(IN_DIR, "FOIA_7a_FY2010_FY2019_asof_260630.csv")
f2 <- file.path(IN_DIR, "FOIA_7a_FY2020_Present_asof_260630.csv")
missing_files <- c(f1, f2)[!file.exists(c(f1, f2))]
if (length(missing_files)) stop("Input file(s) not found: ", paste(basename(missing_files), collapse = ", "),
                                "\nPut the two SBA files and the Census ACS files in the input folder (first argument): ", IN_DIR)
keep <- c("AsOfDate","Program","GrossApproval","SBAGuaranteedApproval","ApprovalDate","ApprovalFY",
          "ProcessingMethod","InitialInterestRate","FixedorVariableInterestInd","TermInMonths","NaicsCode",
          "ProjectCounty","ProjectState","BusinessType","BusinessAge","LoanStatus","ChargeOffDate",
          "GrossChargeOffAmount","RevolverStatus","JobsSupported","CollateralInd")
# All source columns are read once, only to flag EXACT repeated records (every field identical);
# borrower names and addresses are dropped immediately and never used or saved.
raw_full <- rbindlist(lapply(c(f1, f2), fread, colClasses = "character"))
n_raw <- nrow(raw_full)
dup_flag <- duplicated(raw_full, by = names(raw_full))     # TRUE for the 2nd, 3rd... copy of a record
raw <- raw_full[, ..keep]; raw[, dup_exact := dup_flag]
rm(raw_full, dup_flag); gc()
log_msg("raw rows: ", n_raw)

num <- function(x) suppressWarnings(as.numeric(x))
d <- raw[, .(
  asof         = as.Date(AsOfDate),
  fy           = as.integer(ApprovalFY),
  appr_date    = as.Date(ApprovalDate),
  gross        = num(GrossApproval),
  guar         = num(SBAGuaranteedApproval),
  processing   = trimws(ProcessingMethod),
  rate         = num(InitialInterestRate),
  fixvar       = trimws(FixedorVariableInterestInd),
  term         = num(TermInMonths),
  naics        = trimws(NaicsCode),
  county       = ProjectCounty,
  state        = trimws(ProjectState),
  btype        = trimws(BusinessType),
  bage         = trimws(BusinessAge),
  status       = toupper(gsub(" ", "", LoanStatus)),     # 'P I F' -> 'PIF'
  co_date      = as.Date(ChargeOffDate),
  co_amt       = num(GrossChargeOffAmount),
  revolver     = trimws(RevolverStatus),
  jobs         = num(JobsSupported),
  collateral   = trimws(CollateralInd),
  dup_exact    = dup_exact
)]
rm(raw); gc()

# ---- sample funnel ------------------------------------------------
funnel <- data.table(step = "Original SBA records", n = n_raw)
d <- d[fy >= 2010 & fy <= 2020]
funnel <- rbind(funnel, data.table(step = "FY2010-FY2020 approvals", n = nrow(d)))
d <- d[!status %in% c("CANCLD", "NOTFUNDED", "COMMIT", "CLOSED") & !is.na(status)]
funnel <- rbind(funnel, data.table(step = "After removing cancelled / undisbursed records", n = nrow(d)))
us50 <- c(state.abb, "DC")
d <- d[state %in% us50]
funnel <- rbind(funnel, data.table(step = "After removing records outside 50 states + DC (working sample)", n = nrow(d)))
log_msg("working sample: ", nrow(d))
n_work <- nrow(d)
n_dup_exact <- sum(d$dup_exact)                  # exact repeated records kept in the working sample
log_msg("exact repeated records in working sample: ", n_dup_exact)

# ---- outcome: charged off within 60 months of approval ----------------
# A charge-off after 60 months is coded 0 for THIS outcome. Charge-offs with a missing date, or a
# date after the reporting cutoff, cannot be placed in the window -> outcome NA (then dropped, see 2).
d[, co_flag := status == "CHGOFF"]
add_months <- function(x, m) { lt <- as.POSIXlt(x); lt$mon <- lt$mon + m; as.Date(lt) }
d[, window_end := add_months(appr_date, WINDOW_M)]
d[, outcome := fifelse(co_flag & !is.na(co_date) & co_date <= asof & co_date <= window_end, 1L,
               fifelse(co_flag & (is.na(co_date) | co_date > asof), NA_integer_, 0L))]
d[, outcome_review := is.na(outcome)]
n_review <- sum(d$outcome_review)

# =====================================================================
# 1b. CENSUS ACS JOIN (the ACS 5-year file of the loan's approval year, joined through a
#     county-name -> FIPS lookup built from the Census responses; never a name-only join on loans)
# =====================================================================
acs_files <- list.files(IN_DIR, pattern = "^acs5_[0-9]{4}_county\\.(txt|json)$", full.names = TRUE)
if (!length(acs_files)) stop("No acs5_YYYY_county.txt (or .json) files found in ", IN_DIR)
abb_name <- data.table(abb = c(state.abb, "DC"), state_name = c(state.name, "District of Columbia"))

# county name normaliser: strips accents (Dona Ana), 'Saint/St.', and the county word; keeps 'CITY' so Virginia
# independent cities stay separate from same-named counties
norm_county <- function(s) {
  s <- enc2utf8(as.character(s))
  s <- gsub("\u00f1", "n", s, fixed = TRUE); s <- gsub("\u00d1", "N", s, fixed = TRUE)   # n with tilde (Dona Ana, NM)
  s <- toupper(s)
  s <- gsub("DO?A ANA", "DONA ANA", s, fixed = TRUE)      # the 2010 Census file writes the n with tilde as a literal question mark
  s <- gsub("\\bSTE\\.?(?=\\s)", "SAINTE", s, perl = TRUE)
  s <- gsub("\\bST\\.?(?=\\s)", "SAINT", s, perl = TRUE)
  s <- gsub("\\b(COUNTY|PARISH|CITY AND BOROUGH|BOROUGH|CENSUS AREA|MUNICIPALITY)\\b", "", s)
  gsub("[^A-Z]", "", s)
}
read_acs <- function(f) {
  a <- as.data.table(fromJSON(f)); setnames(a, as.character(unlist(a[1]))); a <- a[-1]
  a[, `:=`(acs_year = as.integer(sub("^acs5_([0-9]{4})_county\\.(txt|json)$", "\\1", basename(f))),
           pop_pov_universe = num(B17001_001E), pop_below = num(B17001_002E),
           med_income = num(B19013_001E), pop = num(B01003_001E))]
  a[, pov_rate := pop_below / pop_pov_universe]
  a[, fips := paste0(state, county)]
  a[, state_name := trimws(sub(".*,", "", NAME))]
  a <- merge(a, abb_name, by = "state_name", all.x = TRUE)
  a <- a[!is.na(abb)]                                        # 50 states + DC only (drops Puerto Rico)
  a[, key := paste(abb, norm_county(sub(",.*", "", NAME)))]
  a[, .(acs_year, key, fips, pov_rate, med_income, pop)]
}
acs_all <- rbindlist(lapply(acs_files, read_acs))
n_ambiguous_keys <- sum(duplicated(acs_all[, .(acs_year, key)]))      # ambiguous name keys inside a year
acs_all <- acs_all[!duplicated(acs_all[, .(acs_year, key)])]
acs_yrs <- sort(unique(acs_all$acs_year))
# approval year -> ACS year (exact when the file exists, otherwise the nearest available year)
year_map <- data.table(fy = 2010:2020)[, acs_year := acs_yrs[vapply(fy, function(y) which.min(abs(acs_yrs - y)), 1L)]]
acs_exact <- all(year_map$fy == year_map$acs_year)
log_msg("ACS files: ", paste(acs_yrs, collapse = ", "), if (acs_exact) "  (every approval year has its own ACS year)" else
        "  WARNING: some approval years use the nearest available ACS year, see decisions.json")
d <- merge(d, year_map, by = "fy", all.x = TRUE, sort = FALSE)
d[, key := paste(state, norm_county(county))]
j1 <- acs_all[, .(key, acs_year, fips, pov_rate, med_income, pop)]
d <- merge(d, j1, by = c("key", "acs_year"), all.x = TRUE, sort = FALSE)
n_unmatched_pass1 <- sum(is.na(d$fips))
# second pass, only for loans not matched above: Virginia independent cities that SBA writes without the word CITY
j2 <- copy(j1); setnames(j2, c("key", "fips", "pov_rate", "med_income", "pop"), c("key2", "fips2", "pov2", "inc2", "pop2"))
d[, key2 := paste0(key, "CITY")]
d <- merge(d, j2, by = c("key2", "acs_year"), all.x = TRUE, sort = FALSE)
d[is.na(fips) & !is.na(fips2), `:=`(fips = fips2, pov_rate = pov2, med_income = inc2, pop = pop2)]
d[, c("key2", "fips2", "pov2", "inc2", "pop2") := NULL]
stopifnot(nrow(d) == n_work)                                           # no row multiplication
match_rate <- mean(!is.na(d$fips))
n_unmatched <- sum(is.na(d$fips))
log_msg("ACS FIPS match rate: ", round(100 * match_rate, 2), "%  (unmatched ", n_unmatched, ")")
save_tab(d[is.na(fips), .N, by = .(state, county)][order(-N)][1:25], "acs_unmatched_counties")
d[, pov_group := fifelse(is.na(pov_rate), "Unknown", fifelse(pov_rate >= HP_CUT, "High poverty", "Lower poverty"))]

d[, row_id := .I]

# =====================================================================
# 2. DATA DECISIONS
# =====================================================================
decisions <- list()
decisions$acs_years_found <- acs_yrs
decisions$acs_every_year_exact <- acs_exact
decisions$acs_unmatched_loans <- n_unmatched
decisions$acs_unmatched_before_second_pass <- n_unmatched_pass1
decisions$acs_ambiguous_keys_dropped <- n_ambiguous_keys
decisions$exact_repeats_in_working_sample <- n_dup_exact
decisions$dona_ana_matched <- d[state == "NM" & grepl("DONA ANA", toupper(county)) & !is.na(fips), .N]

# 2.0 Poverty-group table on the full working sample.  'Population share' pools every ACS county-year.
pop_share_of <- function(yrs) {                              # share of Census population living in counties with poverty >= HP_CUT
  a <- acs_all[acs_year %in% yrs & !is.na(pov_rate)]; sum(a$pop[a$pov_rate >= HP_CUT]) / sum(a$pop)
}
pov_summary <- d[, .(loans = .N, guarantees_bn = sum(guar) / 1e9, chargeoffs = sum(outcome, na.rm = TRUE), valid = sum(!is.na(outcome))), by = pov_group]
pov_summary[, `:=`(loan_share = loans / sum(loans), guarantee_share = guarantees_bn / sum(guarantees_bn), chargeoff_rate = chargeoffs / valid)]
pov_summary[, population_share := fifelse(pov_group == "High poverty", pop_share_of(acs_yrs),
                              fifelse(pov_group == "Lower poverty", 1 - pop_share_of(acs_yrs), NA_real_))]
save_tab(pov_summary[order(match(pov_group, c("Lower poverty", "High poverty", "Unknown")))], "poverty_group_summary")
known <- pov_summary[pov_group != "Unknown"]
decisions$guarantee_share_high_poverty_known_pooled <- known[pov_group == "High poverty", guarantees_bn] / sum(known$guarantees_bn)
decisions$population_share_high_poverty_pooled <- pop_share_of(acs_yrs)
decisions$population_share_high_poverty_fy2018_20 <- pop_share_of(unique(year_map[fy %in% 2018:2020, acs_year]))

# 2a. 'Outcome needs review' records are dropped (a rounding-error's worth of records)
decisions$outcome_review_dropped <- n_review
d <- d[!is.na(outcome)]
funnel <- rbind(funnel, data.table(step = "After dropping outcome-needs-review records (modeling sample)", n = nrow(d)))
decisions$base_rate_all <- mean(d$outcome)

# 2b. Unknown-poverty group: is it different from the known groups?  (formal tests)
unk <- d[pov_group == "Unknown"]; knw <- d[pov_group != "Unknown"]
tests <- rbindlist(list(
  data.table(variable = "Charged off within 5 years (rate)",
             unknown = mean(unk$outcome), known = mean(knw$outcome),
             test = "two-proportion z-test",
             p_value = prop.test(c(sum(unk$outcome), sum(knw$outcome)), c(nrow(unk), nrow(knw)))$p.value),
  data.table(variable = "Gross approval $ (median)", unknown = median(unk$gross), known = median(knw$gross),
             test = "Wilcoxon rank-sum", p_value = wilcox.test(unk$gross, knw$gross)$p.value),
  data.table(variable = "Interest rate % (median)", unknown = median(unk$rate, na.rm = TRUE), known = median(knw$rate, na.rm = TRUE),
             test = "Wilcoxon rank-sum", p_value = wilcox.test(unk$rate, knw$rate)$p.value),
  data.table(variable = "Estimated jobs (median)", unknown = median(unk$jobs, na.rm = TRUE), known = median(knw$jobs, na.rm = TRUE),
             test = "Wilcoxon rank-sum", p_value = wilcox.test(unk$jobs, knw$jobs)$p.value),
  data.table(variable = "Guarantee ratio (median)", unknown = median(unk$guar / unk$gross), known = median(knw$guar / knw$gross),
             test = "Wilcoxon rank-sum", p_value = wilcox.test(unk$guar / unk$gross, knw$guar / knw$gross)$p.value),
  data.table(variable = "Approval FY (mean)", unknown = mean(unk$fy), known = mean(knw$fy),
             test = "Wilcoxon rank-sum", p_value = wilcox.test(unk$fy, knw$fy)$p.value),
  # Why is the unknown group's charge-off rate so low?  Many of these loans carry status EXEMPT,
  # which we code as "no charge-off", so check the EXEMPT share and the rate with EXEMPT loans set aside
  data.table(variable = "Status EXEMPT (share of loans)", unknown = mean(unk$status == "EXEMPT"), known = mean(knw$status == "EXEMPT"),
             test = "two-proportion z-test",
             p_value = prop.test(c(sum(unk$status == "EXEMPT"), sum(knw$status == "EXEMPT")), c(nrow(unk), nrow(knw)))$p.value),
  data.table(variable = "Charged off within 5 years, EXEMPT loans set aside (rate)",
             unknown = mean(unk[status != "EXEMPT", outcome]), known = mean(knw[status != "EXEMPT", outcome]),
             test = "two-proportion z-test",
             p_value = prop.test(c(sum(unk[status != "EXEMPT", outcome]), sum(knw[status != "EXEMPT", outcome])),
                                 c(nrow(unk[status != "EXEMPT"]), nrow(knw[status != "EXEMPT"])))$p.value)
))
tests[, `:=`(n_unknown = nrow(unk), n_known = nrow(knw))]
save_tab(tests, "unknown_poverty_tests")
# when did the charge-offs of the unknown group happen?  (status CHGOFF with a usable date; outcome == 1 means inside 60 months)
co_tim <- d[status == "CHGOFF" & !is.na(co_date), .(chargeoff_status_loans = .N, first_chargeoff_year = as.integer(format(min(co_date), "%Y")),
            median_months_to_chargeoff = median(as.numeric(co_date - appr_date) / 30.4375), share_within_60_months = mean(outcome == 1)),
            by = .(group = fifelse(pov_group == "Unknown", "Unknown poverty", "Known poverty"))]
save_tab(co_tim, "unknown_poverty_chargeoff_timing")
# charge-off rate of unknown vs known WITHIN approval year (so cohort mix cannot explain the gap)
unk_by_fy <- d[, .(n = .N, rate = mean(outcome)), by = .(fy, group = pov_group == "Unknown")]
save_tab(dcast(unk_by_fy, fy ~ group, value.var = c("n", "rate")), "unknown_poverty_by_fy")
# which states are the unknown loans in?
save_tab(unk[, .N, by = state][order(-N)][1:10], "unknown_poverty_top_states")

# 2c. EXEMPT status: what is it and does it behave like active loans?
exempt <- d[, .(loans = .N, exempt = sum(status == "EXEMPT"),
                chargeoff_rate_exempt = mean(outcome[status == "EXEMPT"]),
                chargeoff_rate_all = mean(outcome),
                chargeoff_rate_without_exempt = mean(outcome[status != "EXEMPT"])), by = fy][order(fy)]
save_tab(exempt, "exempt_check_by_fy")
decisions$exempt_n <- sum(d$status == "EXEMPT")
decisions$base_rate_without_exempt <- mean(d[status != "EXEMPT", outcome])

# 2d. Extreme-value rules (written down; applied to every row)
#   Jobs: cap at the 99.9th percentile of the TRAINING years (affects only the jobs parameter in the LP)
#   Term > 300 months: kept (valid 25-year real-estate loans exist; term is not a model feature)
#   Term = 0: set to missing; interest rate = 0: set to missing then imputed with the training median
#   Guarantee ratio = 1.0: kept (valid); ratio above 1 (not possible by program rules) would be capped at 1
#   Exact repeated records: kept in the main run (the release has no loan ID); the robustness block re-runs without them
#   Loss severity ratio (charge-off / gross approval) > 1: capped at 1
jobs_cap <- quantile(d[fy %in% TRAIN_FY, jobs], 0.999, na.rm = TRUE)
decisions$jobs_cap <- as.numeric(jobs_cap)
decisions$jobs_capped_n <- sum(d$jobs > jobs_cap, na.rm = TRUE)
decisions$term_over_300 <- sum(d$term > 300, na.rm = TRUE)
decisions$term_zero <- sum(d$term == 0, na.rm = TRUE)
decisions$rate_zero <- sum(d$rate == 0, na.rm = TRUE)
decisions$guar_ratio_equal_1 <- sum(abs(d$guar / d$gross - 1) < 1e-9)
decisions$guar_ratio_over_1 <- sum(d$guar > d$gross * (1 + 1e-9))
decisions$max_jobs <- max(d$jobs, na.rm = TRUE)
d[, jobs_c := pmin(jobs, jobs_cap)]
d[jobs_c %in% NA_real_, jobs_c := 0]
d[term == 0, term := NA_real_]
d[rate == 0, rate := NA_real_]

# =====================================================================
# 3. FEATURES (fields known at approval only; poverty and income stay OUT)
# =====================================================================
sector_lab <- c(`11`="Agriculture", `21`="Mining/Oil & Gas", `22`="Utilities", `23`="Construction", `31-33`="Manufacturing",
  `42`="Wholesale trade", `44-45`="Retail trade", `48-49`="Transportation/Warehousing", `51`="Information",
  `52`="Finance/Insurance", `53`="Real estate", `54`="Professional/Technical services", `55`="Management of companies",
  `56`="Admin/Waste services", `61`="Education", `62`="Health care", `71`="Arts/Recreation", `72`="Accommodation/Food",
  `81`="Other services", `92`="Public administration", Unknown="Unknown")
naics2 <- substr(d$naics, 1, 2)
sector <- fifelse(naics2 %in% c("31","32","33"), "31-33", fifelse(naics2 %in% c("44","45"), "44-45",
          fifelse(naics2 %in% c("48","49"), "48-49", naics2)))
sector[!sector %in% names(sector_lab)] <- "Unknown"
d[, sector := factor(sector_lab[sector])]

d[, log_gross := log(gross)]
d[, guar_ratio := pmin(guar / gross, 1)]            # rule: ratio > 1 capped at 1; ratio = 1.0 kept
rate_med <- median(d[fy %in% TRAIN_FY, rate], na.rm = TRUE)
d[is.na(rate), rate := rate_med]
d[, fixvar := factor(fifelse(fixvar %in% c("F", "V"), fixvar, "Other"))]
d[, btype := factor(fifelse(btype == "" | is.na(btype), "Missing", btype))]
d[, revolver := factor(fifelse(revolver %in% c("Y", "N"), revolver, "Other"))]
d[, collateral := factor(fifelse(collateral %in% c("Y", "N"), collateral, "Other"))]
# processing methods with fewer than 1,000 TRAINING loans -> "Other"
pm_n <- d[fy %in% TRAIN_FY, .N, by = processing]
big_pm <- pm_n[N >= 1000, processing]
d[, processing := factor(fifelse(processing %in% big_pm, processing, "Other"))]
# business age -> five bands plus 'Unknown' for Missing / Unanswered (9.2% of loans)
d[, age_band := fcase(
  bage %in% c("Startup, Loan Funds will Open Business"),                       "Startup (pre-opening)",
  bage %in% c("New, Less than 1 Year old", "New Business or 2 years or less"),   "New (<= 2 yrs)",
  bage %in% c("Less than 3 years old but at least 2", "Less than 4 years old but at least 3",
              "Less than 5 years old but at least 4"),                          "Young (2-5 yrs)",
  bage %in% c("Existing or more than 2 years old", "Existing, 5 or more years"), "Established (>2 yrs)",
  bage %in% c("Change of Ownership"),                                           "Change of ownership",
  default = "Unknown")]
d[, age_band := factor(age_band)]
FEATS <- c("log_gross", "guar_ratio", "rate", "fixvar", "processing", "sector", "btype", "age_band", "revolver", "collateral")

# charge-off rate by approval year, sector, processing method and business-age band (the data behind the charge-off rate charts)
rate_by <- function(col, label) d[, .(loans = .N, chargeoffs = sum(outcome), rate = mean(outcome)), by = .(group = as.character(get(col)))][, dimension := label][order(-loans)]
rate_grp <- rbind(rate_by("fy", "Approval year"), rate_by("sector", "NAICS sector"), rate_by("processing", "Processing method"),
                  rate_by("age_band", "Business-age band"))
save_tab(rate_grp, "chargeoff_rate_by_group")
gr <- rate_grp[loans >= 1000][, dimension := factor(dimension, c("Approval year", "Business-age band", "Processing method", "NAICS sector"))]
gr[, lab := ifelse(nchar(group) > 30, paste0(substr(group, 1, 28), ".."), group)]
gr[, ord := ifelse(dimension == "Approval year", suppressWarnings(as.numeric(group)), rate)]            # years in time order, other groups by rate
gr[, xk := paste(dimension, lab, sep = "___")]
gr[, xk := factor(xk, levels = unique(xk[order(dimension, ord)]))]
gg <- ggplot(gr, aes(xk, 100 * rate)) + geom_col(fill = "#1f4e79", width = 0.7) + geom_hline(yintercept = 100 * mean(d$outcome), linetype = 2, colour = "grey40") +
  scale_x_discrete(labels = function(x) sub(".*___", "", x)) +
  coord_flip() + facet_wrap(~dimension, scales = "free", ncol = 2) + labs(x = NULL, y = "Charged off within 5 years (%)",
  title = "Five-year charge-off rate by group (groups with 1,000+ loans; dashed = overall rate)") + theme_minimal(base_size = 8)
ggsave(file.path(OUT_DIR, "fig_chargeoff_rates.png"), gg, width = 7.4, height = 5.6, dpi = 160)

# =====================================================================
# 3b. OUT-OF-TIME SPLIT
# =====================================================================
tr <- d[fy %in% TRAIN_FY]; ca <- d[fy %in% CAL_FY]; va <- d[fy %in% VALID_FY]; te <- d[fy %in% TEST_FY]
split_tab <- data.table(
  set = c("Train", "Calibration / early stopping", "Validation (selection)", "Test"),
  fiscal_years = c("2010-2015", "2016", "2017", "2018-2020"),
  loans = c(nrow(tr), nrow(ca), nrow(va), nrow(te)),
  chargeoffs = c(sum(tr$outcome), sum(ca$outcome), sum(va$outcome), sum(te$outcome)))
split_tab[, rate := chargeoffs / loans]
save_tab(split_tab, "split_table")
base_rate <- mean(tr$outcome)

# design matrices (one-hot) built from TRAINING factor levels
mm_form <- as.formula(paste("~ 0 +", paste(FEATS, collapse = " + ")))
mk_X <- function(x) {
  x <- copy(x)
  for (v in c("fixvar", "processing", "sector", "btype", "age_band", "revolver", "collateral"))
    x[[v]] <- factor(x[[v]], levels = levels(d[[v]]))
  sparse <- model.matrix(mm_form, data = x)
  sparse
}
Xtr <- mk_X(tr); Xca <- mk_X(ca); Xva <- mk_X(va); Xte <- mk_X(te)
# drop all-zero training columns (levels that never appear in training)
nz <- colSums(Xtr != 0) > 0
Xtr <- Xtr[, nz]; Xca <- Xca[, nz]; Xva <- Xva[, nz]; Xte <- Xte[, nz]
# standardise for logistic regression using TRAINING mean/sd only
mu <- colMeans(Xtr); sdv <- apply(Xtr, 2, sd); sdv[sdv == 0] <- 1
std <- function(X) sweep(sweep(X, 2, mu), 2, sdv, "/")

# =====================================================================
# 4. METRICS
# =====================================================================
pr_auc <- function(y, p) {                       # average precision (area under precision-recall curve)
  if (length(unique(p)) == 1) return(mean(y))    # constant scores (the baseline) -> PR-AUC equals the base rate
  o <- order(p, decreasing = TRUE); y <- y[o]
  tp <- cumsum(y); prec <- tp / seq_along(y)
  sum(prec[y == 1]) / sum(y)
}
brier   <- function(y, p) mean((p - y)^2)
cal_fit <- function(y, p) {                      # calibration slope and intercept (logit scale)
  lp <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  m <- glm(y ~ lp, family = binomial)
  c(intercept = unname(coef(m)[1]), slope = unname(coef(m)[2]))
}
best_thr <- function(y, p) {                     # F1-maximising threshold on validation data
  g <- sort(unique(quantile(p, seq(0.5, 0.999, length.out = 300))))
  f <- sapply(g, function(t) { pr <- p >= t; tp <- sum(pr & y == 1); if (tp == 0) return(0); 2 * tp / (sum(pr) + sum(y)) })
  g[which.max(f)]
}
prf <- function(y, p, thr) {
  pr <- p >= thr; tp <- sum(pr & y == 1)
  prec <- if (sum(pr)) tp / sum(pr) else NA; rec <- tp / sum(y)
  c(precision = prec, recall = rec, f1 = if (is.na(prec) || tp == 0) 0 else 2 * prec * rec / (prec + rec))
}
platt_fit <- function(y, p) {                    # monotone recalibration: logistic on the logit score
  lp <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  m <- glm(y ~ lp, family = binomial)
  function(pnew) predict(m, newdata = data.frame(lp = qlogis(pmin(pmax(pnew, 1e-6), 1 - 1e-6))), type = "response")
}

# =====================================================================
# 5. MODELS (every model gets scores on calibration, validation and test sets)
# =====================================================================
scores <- list()                                 # scores[[name]] = list(ca=, va=, te=)
meta   <- list()                                 # meta[[name]]   = list(technique, features, notes)
add_model <- function(name, technique, features, notes, p_ca, p_va, p_te, calibrated = FALSE) {
  scores[[name]] <<- list(ca = p_ca, va = p_va, te = p_te)
  meta[[name]]   <<- list(technique = technique, features = features, notes = notes, calibrated = calibrated)
}
FEAT_ALL <- "10 approval-time features (loan amount, guarantee ratio, rate, fixed/variable, processing method, NAICS sector, business type, business age band, revolver, collateral)"

# ---- M1 base-rate baseline -------------------------------------------
add_model("M1 Base rate (training charge-off rate)", "Baseline", "None", "Floor to beat; ranks no loan above another",
          rep(base_rate, nrow(ca)), rep(base_rate, nrow(va)), rep(base_rate, nrow(te)), calibrated = TRUE)

# ---- M2 logistic regression ------------------------------------------
log_msg("fitting logistic regression")
glm1 <- glm(tr$outcome ~ ., data = as.data.frame(std(Xtr)), family = binomial)
pr_glm <- function(X) suppressWarnings(predict(glm1, newdata = as.data.frame(std(X)), type = "response"))
add_model("M2 Logistic regression", "Logistic regression", FEAT_ALL,
          "Most explainable; coefficients readable by a program officer; linear in the log-odds",
          pr_glm(Xca), pr_glm(Xva), pr_glm(Xte), calibrated = TRUE)

# ---- M3 logistic + term (LEAKAGE CHECK, not eligible) ----------------
log_msg("leakage check with term")
mk_term <- function(x) data.frame(term = x$term, term_not12 = as.integer(!is.na(x$term) & x$term %% 12 != 0))
tt_med <- median(tr$term, na.rm = TRUE)
mkT <- function(x, X) { tm <- mk_term(x); tm$term[is.na(tm$term)] <- tt_med; cbind(as.data.frame(std(X)), tm) }
glmT <- glm(tr$outcome ~ ., data = mkT(tr, Xtr), family = binomial)
prT <- function(x, X) suppressWarnings(predict(glmT, newdata = mkT(x, X), type = "response"))
add_model("M3 Logistic + loan term (leakage check)", "Logistic regression", paste(FEAT_ALL, "+ term in months, term not multiple of 12"),
          "NOT ELIGIBLE: a term that is not a multiple of 12 appears mostly after a loan has been modified, so term leaks the outcome",
          prT(ca, Xca), prT(va, Xva), prT(te, Xte), calibrated = TRUE)

# ---- random forest (ranger) ------------------------------------------
fit_rf <- function(w_pos, label, trn = tr) {      # trn = training rows (the robustness checks refit on fewer rows)
  log_msg("fitting random forest ", label)
  dat <- data.frame(y = factor(trn$outcome), trn[, ..FEATS])
  # case.weights = sampling weight of each loan when a tree draws its bootstrap sample, so charge-offs
  # are drawn w_pos times more often (ranger's class.weights is ignored for probability forests).
  rf <- ranger(y ~ ., data = dat, num.trees = 300, mtry = 4, min.node.size = 200, sample.fraction = 0.5,
               probability = TRUE, case.weights = ifelse(trn$outcome == 1, w_pos, 1), num.threads = NTHREAD,
               importance = "impurity", seed = 622)
  list(model = rf, pred = function(x) predict(rf, data = data.frame(x[, ..FEATS]), num.threads = NTHREAD)$predictions[, "1"])
}
w_pos <- (1 - base_rate) / base_rate
rf_plain <- fit_rf(1, "(unweighted)")
add_model("M4 Random forest, unweighted", "Random forest", FEAT_ALL,
          "300 trees, min node 200. Probabilities already close to true rates; no recalibration needed",
          rf_plain$pred(ca), rf_plain$pred(va), rf_plain$pred(te), calibrated = TRUE)
rf_w <- fit_rf(w_pos, "(class-weighted)")
rfw_ca <- rf_w$pred(ca); rfw_va <- rf_w$pred(va); rfw_te <- rf_w$pred(te)
add_model("M5 Random forest, class-weighted (raw)", "Random forest", FEAT_ALL,
          "Charge-offs drawn more often when each tree samples its data; probabilities are inflated and NOT usable as losses",
          rfw_ca, rfw_va, rfw_te, calibrated = FALSE)
cal_rfw <- platt_fit(ca$outcome, rfw_ca)
add_model("M6 Random forest, class-weighted + Platt", "Random forest", FEAT_ALL,
          "Same ranking as M5; probabilities recalibrated on FY2016 so they can feed the optimizer",
          cal_rfw(rfw_ca), cal_rfw(rfw_va), cal_rfw(rfw_te), calibrated = TRUE)

# ---- XGBoost ---------------------------------------------------------
xg_params <- function(spw) list(objective = "binary:logistic", eval_metric = "aucpr", eta = 0.08, max_depth = 5,
                                min_child_weight = 20, subsample = 0.8, colsample_bytree = 0.8, scale_pos_weight = spw,
                                nthread = NTHREAD, seed = 622)
dtr <- xgb.DMatrix(Xtr, label = tr$outcome); dca <- xgb.DMatrix(Xca, label = ca$outcome)
dva <- xgb.DMatrix(Xva); dte <- xgb.DMatrix(Xte)
log_msg("fitting XGBoost (weighted, early stopping)")
xgb_es <- xgb.train(xg_params(w_pos), dtr, nrounds = 1000, evals = list(cal = dca), early_stopping_rounds = 40, verbose = 0)
# best round (0-based attribute + 1); predict() uses the best round by default after early stopping
best_n <- as.integer(xgb.attr(xgb_es, "best_iteration")) + 1L
decisions$xgb_rounds_kept <- best_n
decisions$xgb_rounds_trained <- xgb.get.num.boosted.rounds(xgb_es)
pxg <- function(m, D) predict(m, D)
xes_ca <- pxg(xgb_es, dca); xes_va <- pxg(xgb_es, dva); xes_te <- pxg(xgb_es, dte)
add_model("M7 XGBoost, weighted + early stopping (raw)", "XGBoost", FEAT_ALL,
          paste0("Stops at round ", best_n, " when FY2016 PR-AUC stops improving; weighted so probabilities are inflated"),
          xes_ca, xes_va, xes_te, calibrated = FALSE)
cal_x <- platt_fit(ca$outcome, xes_ca)
add_model("M8 XGBoost, weighted + early stopping + Platt", "XGBoost", FEAT_ALL,
          "Same ranking as M7; recalibrated on FY2016 for use as loss parameters",
          cal_x(xes_ca), cal_x(xes_va), cal_x(xes_te), calibrated = TRUE)
log_msg("fitting XGBoost (no early stopping, 1000 rounds = overfit check)")
xgb_no <- xgb.train(xg_params(1), dtr, nrounds = 1000, verbose = 0)
xno_ca <- pxg(xgb_no, dca); xno_va <- pxg(xgb_no, dva); xno_te <- pxg(xgb_no, dte)
add_model("M9 XGBoost, unweighted, NO early stopping (1000 rounds)", "XGBoost", FEAT_ALL,
          "Shows what early stopping protects against: the model keeps fitting training noise",
          xno_ca, xno_va, xno_te, calibrated = TRUE)

# =====================================================================
# 6. SELECTION ON VALIDATION (FY2017) ONLY -> THEN ONE TEST EVALUATION
# =====================================================================
val_rows <- rbindlist(lapply(names(scores), function(nm) {
  p <- scores[[nm]]$va; y <- va$outcome; cf <- cal_fit(y, p)
  data.table(model = nm, technique = meta[[nm]]$technique,
             val_prauc = pr_auc(y, p), val_brier = brier(y, p),
             val_mean_pred = mean(p), val_obs_rate = mean(y),
             val_cal_slope = unname(cf["slope"]), val_cal_int = unname(cf["intercept"]),
             prob_usable = meta[[nm]]$calibrated)
}))
# 'well calibrated' = probabilities usable AND mean predicted within 20% of observed rate
# AND calibration slope between 0.8 and 1.25.  M3 is excluded because it leaks.
val_rows[, well_cal := prob_usable & abs(val_mean_pred / val_obs_rate - 1) <= 0.20 &
                       val_cal_slope >= 0.8 & val_cal_slope <= 1.25]
# Eligible for selection: logistic regression (the interpretable benchmark), both random forests and the class-weighted,
# recalibrated XGBoost.  Not eligible: M1 (baseline), M3 (leaks the outcome), M5 and M7 (raw weighted scores, not usable
# probabilities) and M9 (no early stopping).
CANDIDATES <- c("M2 Logistic regression", "M4 Random forest, unweighted", "M6 Random forest, class-weighted + Platt",
                "M8 XGBoost, weighted + early stopping + Platt")
val_rows[, candidate := model %in% CANDIDATES]
val_rows[, eligible := well_cal & candidate]
save_tab(val_rows, "validation_table")
# Selection rule: highest validation PR-AUC among well-calibrated candidates (test data are not used);
# if a random forest is within 0.01 of the best, choose the best random forest (it needs less tuning).
pick_model <- function(el) {
  top <- el[which.max(val_prauc)]
  close <- el[val_prauc >= top$val_prauc - 0.01]
  rf_close <- close[technique == "Random forest"]
  list(top = top, close = close, chosen = if (nrow(rf_close)) rf_close[which.max(val_prauc), model] else top$model)
}
sel <- pick_model(val_rows[eligible == TRUE])
chosen <- sel$chosen
decisions$selection <- list(best_by_prauc = sel$top$model, best_prauc = sel$top$val_prauc,
                            models_within_0.01 = sel$close$model, chosen = chosen)
log_msg("CHOSEN MODEL: ", chosen)

# ---- test evaluation: thresholds come from validation, never from test ---
eval_rows <- rbindlist(lapply(names(scores), function(nm) {
  pv <- scores[[nm]]$va; pt <- scores[[nm]]$te
  thr <- if (meta[[nm]]$technique == "Baseline") NA_real_ else best_thr(va$outcome, pv)
  m <- if (is.na(thr)) c(precision = NA, recall = NA, f1 = NA) else prf(te$outcome, pt, thr)
  cf <- cal_fit(te$outcome, pt)
  data.table(model = nm, technique = meta[[nm]]$technique,
             val_prauc = pr_auc(va$outcome, pv), test_prauc = pr_auc(te$outcome, pt),
             test_roc_auc = if (meta[[nm]]$technique == "Baseline") 0.5 else as.numeric(auc(roc(te$outcome, pt, quiet = TRUE))),
             test_brier = brier(te$outcome, pt), test_mean_pred = mean(pt), test_obs_rate = mean(te$outcome),
             test_cal_slope = unname(cf["slope"]), threshold_from_val = thr,
             precision = m["precision"], recall = m["recall"], f1 = m["f1"])
}))
eval_rows <- merge(eval_rows, val_rows[, .(model, well_cal, eligible, candidate)], by = "model", sort = FALSE)
eval_rows[, selected := model == chosen]
eval_rows[, role := fcase(selected, "Selected",
                          eligible, "Candidate",
                          technique == "Baseline", "Baseline",
                          grepl("leakage", model), "Leakage check (excluded)",
                          candidate & !well_cal, "Candidate, not well calibrated",
                          default = "Diagnostic")]
eval_rows[, features := vapply(model, function(m) meta[[m]]$features, "")]
eval_rows[, notes := vapply(model, function(m) meta[[m]]$notes, "")]
save_tab(eval_rows, "ml_evaluation_table")

# ---- is the PR-AUC gap between models bigger than noise?  paired bootstrap over test loans (300 resamples) ----
boot_pairs <- list(c("M8 XGBoost, weighted + early stopping + Platt", "M4 Random forest, unweighted"),
                   c("M8 XGBoost, weighted + early stopping + Platt", "M6 Random forest, class-weighted + Platt"),
                   c("M8 XGBoost, weighted + early stopping + Platt", "M2 Logistic regression"),
                   c("M4 Random forest, unweighted", "M6 Random forest, class-weighted + Platt"))
set.seed(7); n_boot <- 300; yy <- te$outcome
bd <- matrix(NA_real_, n_boot, length(boot_pairs))
for (b in seq_len(n_boot)) {
  ii <- sample(length(yy), replace = TRUE)
  for (j in seq_along(boot_pairs)) bd[b, j] <- pr_auc(yy[ii], scores[[boot_pairs[[j]][1]]]$te[ii]) - pr_auc(yy[ii], scores[[boot_pairs[[j]][2]]]$te[ii])
}
boot_tab <- rbindlist(lapply(seq_along(boot_pairs), function(j) data.table(
  model_a = boot_pairs[[j]][1], model_b = boot_pairs[[j]][2], test_prauc_diff = pr_auc(yy, scores[[boot_pairs[[j]][1]]]$te) - pr_auc(yy, scores[[boot_pairs[[j]][2]]]$te),
  lo95 = unname(quantile(bd[, j], 0.025)), hi95 = unname(quantile(bd[, j], 0.975)))))
save_tab(boot_tab, "prauc_bootstrap_differences")

# ---- test results by approval year (COVID visibility) --------------------
byfy <- rbindlist(lapply(TEST_FY, function(f) {
  i <- te$fy == f; p <- scores[[chosen]]$te[i]; y <- te$outcome[i]
  data.table(approval_fy = f, loans = sum(i), chargeoffs = sum(y), obs_rate = mean(y),
             mean_pred = mean(p), prauc = pr_auc(y, p), brier = brier(y, p),
             roc_auc = as.numeric(auc(roc(y, p, quiet = TRUE))))
}))
save_tab(byfy, "chosen_model_by_fy")

# ---- calibration within poverty tiers and the largest sectors ------------
grp_cal <- function(g) {
  rbindlist(lapply(unique(g), function(k) {
    i <- g == k; p <- scores[[chosen]]$te[i]; y <- te$outcome[i]
    data.table(group = as.character(k), loans = sum(i), obs_rate = mean(y), mean_pred = mean(p),
               ratio_pred_to_obs = mean(p) / mean(y), brier = brier(y, p))
  }))
}
cal_pov <- grp_cal(te$pov_group)
big_sec <- te[, .N, by = sector][order(-N)][1:6, sector]
cal_sec <- grp_cal(te$sector)[group %in% as.character(big_sec)][order(-loans)]
save_tab(cal_pov, "calibration_by_poverty_tier"); save_tab(cal_sec, "calibration_by_top_sectors")

# ---- dollar-weighted calibration: the LP weights risk by guarantee dollars, so check that too ----
dollar_cal <- rbindlist(lapply(names(scores), function(nm) {
  p <- scores[[nm]]$te
  data.table(model = nm, loan_weighted_pred = mean(p), loan_weighted_obs = mean(te$outcome),
             dollar_weighted_pred = sum(te$guar * p) / sum(te$guar), dollar_weighted_obs = sum(te$guar * te$outcome) / sum(te$guar))
}))
dollar_cal[, ratio_dollar := dollar_weighted_pred / dollar_weighted_obs]
save_tab(dollar_cal, "dollar_weighted_calibration")

# ---- calibration plot (deciles) for the chosen model ---------------------
dec <- data.table(p = scores[[chosen]]$te, y = te$outcome)[, bin := cut(p, quantile(p, 0:10/10), include.lowest = TRUE)]
cal_dec <- dec[, .(pred = mean(p), obs = mean(y), n = .N), by = bin]
save_tab(cal_dec, "calibration_deciles")
g <- ggplot(cal_dec, aes(pred, obs)) + geom_abline(linetype = 2, colour = "grey50") + geom_point(size = 2.5, colour = "#1f4e79") +
  geom_line(colour = "#1f4e79") + labs(title = paste("Calibration on test data:", sub(",.*", "", chosen)), x = "Mean predicted charge-off probability",
  y = "Observed charge-off rate") + theme_minimal(base_size = 11)
ggsave(file.path(OUT_DIR, "fig_calibration.png"), g, width = 5.5, height = 4.2, dpi = 160)

# ---- variable importance for the chosen model ---------------------------
# one-hot columns are rolled back up to the original feature so a program officer reads 'sector', not 'sectorRetail trade'
feat_of <- function(col) { hit <- FEATS[startsWith(col, FEATS)]; if (length(hit)) hit[which.max(nchar(hit))] else col }
if (grepl("Random forest", chosen)) {
  rf_chosen <- if (grepl("unweighted", chosen)) rf_plain else rf_w
  imp <- sort(rf_chosen$model$variable.importance, decreasing = TRUE)
  imp_dt <- data.table(feature = names(imp), importance = as.numeric(imp))
} else {
  imp_dt <- as.data.table(xgb.importance(model = xgb_es))[, .(feature = Feature, importance = Gain)]
}
imp_dt[, variable := vapply(feature, feat_of, "")]
imp_dt <- imp_dt[order(-importance)]
imp_dt[, share := importance / sum(importance)]
save_tab(imp_dt, "variable_importance")
imp_var <- imp_dt[, .(importance = sum(importance)), by = variable][order(-importance)][, share := importance / sum(importance)]
save_tab(imp_var, "variable_importance_by_variable")

# ---- partial dependence of the chosen model on loan amount and interest rate ----
# For each grid value, set that variable to the value for every loan in a 20,000-loan TRAINING sample, predict with the
# chosen (recalibrated) model and average.  Everything else is left as observed.
pred_chosen <- function(x) {                                   # x: data.table of loans -> calibrated probability
  if (grepl("XGBoost", chosen)) cal_x(predict(xgb_es, xgb.DMatrix(mk_X(x)[, nz]))) else
    if (grepl("class-weighted", chosen)) cal_rfw(rf_w$pred(x)) else rf_plain$pred(x)
}
set.seed(622); pd_s <- tr[sample(.N, 20000)]
pd_amt  <- as.numeric(quantile(tr$gross, seq(0.05, 0.95, length.out = 25)))
pd_rate <- seq(quantile(tr$rate, 0.05, na.rm = TRUE), quantile(tr$rate, 0.95, na.rm = TRUE), length.out = 25)
pd_run <- function(grid, set_fun) vapply(grid, function(g) { z <- copy(pd_s); set_fun(z, g); mean(pred_chosen(z)) }, 0)
pdp <- rbind(
  data.table(variable = "Gross loan amount ($)", x = pd_amt,  avg_risk = pd_run(pd_amt,  function(z, g) z[, log_gross := log(g)])),
  data.table(variable = "Initial interest rate (%)",   x = pd_rate, avg_risk = pd_run(pd_rate, function(z, g) z[, rate := g])))
save_tab(pdp, "partial_dependence")
gp <- ggplot(pdp, aes(x, avg_risk)) + geom_line(colour = "#1f4e79", linewidth = 0.9) + geom_hline(yintercept = mean(tr$outcome), linetype = 2, colour = "grey55") +
  facet_wrap(~variable, scales = "free_x") + scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  labs(title = paste("Partial dependence:", sub(",.*", "", chosen)), subtitle = "Average predicted 5-year charge-off risk; dashed line = training base rate",
       x = NULL, y = "Average predicted risk") + theme_minimal(base_size = 10) + theme(panel.spacing.x = unit(1.6, "lines"))
gp <- gp + scale_x_continuous(labels = scales::comma)
ggsave(file.path(OUT_DIR, "fig_partial_dependence.png"), gp, width = 7.2, height = 3.4, dpi = 160)

# =====================================================================
# 7. SEGMENTS + OPTIMIZATION
# =====================================================================
sev_tr <- tr[outcome == 1 & co_amt > 0]
SEV_BASE <- mean(pmin(sev_tr$co_amt / sev_tr$gross, 1))        # average charge-off / gross loan, ratio capped at 1
decisions$severity_base <- SEV_BASE
decisions$severity_ratio_over_1 <- sum(sev_tr$co_amt / sev_tr$gross > 1)

# risk scores for the FY2018-2020 allocation cohort
te[, risk_chosen := scores[[chosen]]$te]
te[, risk_rf  := scores[["M6 Random forest, class-weighted + Platt"]]$te]
te[, risk_xgb := scores[["M8 XGBoost, weighted + early stopping + Platt"]]$te]
te[, risk_rf_plain := scores[["M4 Random forest, unweighted"]]$te]

# build segments for a given poverty threshold; merge rule uses FY2010-2017 loan counts only
build_segments <- function(cut = HP_CUT, risk_col = "risk_chosen", drop_unknown = TRUE, cohort = te, devset = d, jobs_uncapped = FALSE) {
  tier_fun <- function(r) fifelse(is.na(r), "Unknown", fifelse(r >= cut, "High", "Low"))
  dev <- devset[fy %in% c(TRAIN_FY, CAL_FY, VALID_FY)][, tier := tier_fun(pov_rate)]
  al  <- copy(cohort)[, tier := tier_fun(pov_rate)]
  cnt <- dev[, .N, by = .(state, sector, tier)]
  small <- cnt[N < MIN_SEG, .(state, sector, tier, merge = TRUE)]
  al <- merge(al, small, by = c("state", "sector", "tier"), all.x = TRUE)
  al[, seg_sector := fifelse(!is.na(merge) & merge, "Other sectors", as.character(sector))]
  # segments never seen in FY2010-17 at all (cnt row missing) are also merged
  seen <- cnt[N >= MIN_SEG, .(state, sector, tier, ok = TRUE)]
  al <- merge(al, seen, by = c("state", "sector", "tier"), all.x = TRUE)
  al[is.na(ok), seg_sector := "Other sectors"]
  if (drop_unknown) al <- al[tier != "Unknown"]
  al[, risk := get(risk_col)]
  al[, jobs_use := if (jobs_uncapped) fifelse(is.na(jobs), 0, jobs) else jobs_c]   # jobs_c = capped at the 99.9th training percentile
  seg <- al[, .(loans = .N, h = sum(guar), jobs = sum(jobs_use), exp_loss_rate = sum(guar * risk) / sum(guar),
                charged_off = sum(outcome)), by = .(state, seg_sector, tier)]
  seg[, j := jobs / h]
  seg[, high := tier == "High"]
  seg[]
}

solve_lp <- function(seg, sev = SEV_BASE, budget_mult = 1, loss_mult = 1, e = NULL, lo = CAP_LO, hi = CAP_HI) {
  n <- nrow(seg); B <- sum(seg$h) * budget_mult
  l <- seg$exp_loss_rate * sev
  if (is.null(e)) e <- sum(seg$h[seg$high]) / sum(seg$h)
  obj <- seg$j
  A <- rbind(rep(1, n), l, as.numeric(seg$high))
  dir <- c("<=", "<=", ">=")
  rhs <- c(B, loss_mult * sum(l * seg$h), e * B)
  # box constraints as explicit rows so lpSolve returns their duals too
  A <- rbind(A, diag(n), diag(n)); dir <- c(dir, rep(">=", n), rep("<=", n))
  rhs <- c(rhs, lo * seg$h, hi * seg$h)
  s <- lp("max", obj, A, dir, rhs, compute.sens = 1)
  if (s$status != 0) return(list(status = s$status, seg = seg, x = rep(NA_real_, n), e = e))
  x <- s$solution
  list(status = 0, x = x, jobs = sum(obj * x), loss = sum(l * x), spend = sum(x),
       high_share = sum(x[seg$high]) / sum(x), e = e, B = B, duals = s$duals[1:3],
       at_lo = sum(x <= lo * seg$h + 1e-6), at_hi = sum(x >= hi * seg$h - 1e-6),
       lossceil = loss_mult * sum(l * seg$h))
}

seg0 <- build_segments()
save_tab(seg0, "segments_base")
decisions$n_segments <- nrow(seg0); decisions$n_alloc_loans <- sum(seg0$loans)

# ---- historical allocation scored with the same parameters --------------
score_x <- function(seg, x, sev = SEV_BASE) {
  l <- seg$exp_loss_rate * sev
  c(jobs = sum(seg$j * x), loss = sum(l * x), spend = sum(x), high_share = sum(x[seg$high]) / sum(x))
}
hist_s <- score_x(seg0, seg0$h)

# ---- heuristic: rank segments by jobs per expected-loss dollar ----------
heuristic <- function(seg, sev = SEV_BASE, e = NULL, lo = CAP_LO, hi = CAP_HI) {
  l <- seg$exp_loss_rate * sev; B <- sum(seg$h); if (is.null(e)) e <- sum(seg$h[seg$high]) / sum(seg$h)
  ceil <- sum(l * seg$h)
  x <- lo * seg$h
  ratio <- seg$j / pmax(l, 1e-9)
  add <- function(i) {                          # raise segment i as far as budget and loss ceiling allow
    room_b <- B - sum(x); room_l <- (ceil - sum(l * x)) / max(l[i], 1e-12)
    up <- min(hi * seg$h[i] - x[i], room_b, room_l); if (up > 0) x[i] <<- x[i] + up
  }
  # step 1: meet the equity floor first, best ratio first, using high-poverty segments only
  for (i in order(-ratio)) {
    if (sum(x[seg$high]) >= e * B) break
    if (seg$high[i]) {
      need <- e * B - sum(x[seg$high]); room_b <- B - sum(x); room_l <- (ceil - sum(l * x)) / max(l[i], 1e-12)
      up <- min(hi * seg$h[i] - x[i], need, room_b, room_l); if (up > 0) x[i] <- x[i] + up
    }
  }
  # step 2: fill the rest by ratio
  for (i in order(-ratio)) add(i)
  x
}
x_h <- heuristic(seg0); heur_s <- score_x(seg0, x_h)
lp0 <- solve_lp(seg0)
stopifnot(lp0$status == 0)
lp_s <- score_x(seg0, lp0$x)                    # objective re-computed OUTSIDE the solver
stopifnot(abs(lp_s["jobs"] - lp0$jobs) < 1e-6 * abs(lp0$jobs))

e_base <- lp0$e
cmp <- data.table(
  approach = c("1. Historical allocation (FY2018-20 actual)", "2. Heuristic (rank by jobs per expected-loss $)", "3. Linear program (lpSolve)"),
  est_jobs = c(hist_s["jobs"], heur_s["jobs"], lp_s["jobs"]),
  expected_loss = c(hist_s["loss"], heur_s["loss"], lp_s["loss"]),
  guarantee_spend = c(hist_s["spend"], heur_s["spend"], lp_s["spend"]),
  high_poverty_share = c(hist_s["high_share"], heur_s["high_share"], lp_s["high_share"]))
cmp[, pct_jobs_vs_hist := 100 * (est_jobs / est_jobs[1] - 1)]
cmp[, pct_loss_vs_hist := 100 * (expected_loss / expected_loss[1] - 1)]
cmp[, constraints_binding := c("-", "budget / loss ceiling / capacity bands (see notes)", "see binding table")]
save_tab(cmp, "approach_comparison")

# binding constraints, shadow prices and bound counts
bind <- data.table(
  constraint = c("Budget (sum x <= B)", "Loss ceiling (sum l*x <= history)", "Equity floor (high-poverty share >= e)"),
  rhs = c(lp0$B, lp0$lossceil, e_base * lp0$B),
  lhs = c(lp0$spend, lp0$loss, sum(lp0$x[seg0$high])),
  binding = abs(c(lp0$B - lp0$spend, lp0$lossceil - lp0$loss, sum(lp0$x[seg0$high]) - e_base * lp0$B)) < 1e-4 * c(lp0$B, lp0$lossceil, lp0$B),
  shadow_price = lp0$duals)
save_tab(bind, "binding_constraints")
bounds <- data.table(n_segments = nrow(seg0), at_lower_0.5x = lp0$at_lo, at_upper_1.5x = lp0$at_hi,
                     strictly_between = nrow(seg0) - lp0$at_lo - lp0$at_hi)
save_tab(bounds, "lp_bound_counts")
seg0[, x_lp := lp0$x]; seg0[, x_heur := x_h]
save_tab(seg0, "segments_with_allocations")
# heuristic vs LP agreement
decisions$heur_lp_overlap <- cor(seg0$x_lp / seg0$h, seg0$x_heur / seg0$h)
# which tiers/sectors does the LP shift toward?
shift <- seg0[, .(hist = sum(h), lp = sum(x_lp)), by = tier][, change_pct := 100 * (lp / hist - 1)]
save_tab(shift, "lp_shift_by_tier")
shift_sec <- seg0[, .(hist = sum(h), lp = sum(x_lp)), by = seg_sector][, change_pct := 100 * (lp / hist - 1)][order(-change_pct)]
save_tab(shift_sec, "lp_shift_by_sector")

# =====================================================================
# 8. SENSITIVITY (one parameter at a time, all others at base case)
# =====================================================================
run_case <- function(label, param, value, seg = seg0, ...) {
  s <- solve_lp(seg, ...)
  if (s$status != 0) return(data.table(parameter = param, setting = label, feasible = FALSE))
  hist_j <- sum(seg$j * seg$h)
  hs <- tryCatch(heuristic(seg, ..., e = NULL), error = function(e) NULL)
  data.table(parameter = param, setting = label, feasible = TRUE, lp_jobs = s$jobs, jobs_vs_history_pct = 100 * (s$jobs / hist_j - 1),
             lp_expected_loss = s$loss, high_poverty_share = s$high_share, segs_at_lower = s$at_lo, segs_at_upper = s$at_hi,
             shadow_budget = s$duals[1], shadow_loss = s$duals[2], shadow_equity = s$duals[3])
}
sens <- list()
for (m in c(0.8, 0.9, 1.0, 1.1, 1.2)) sens[[length(sens) + 1]] <- run_case(paste0(100 * m, "% of base budget"), "Budget", m, budget_mult = m)
for (m in c(0.90, 0.95, 1.00, 1.05, 1.10)) sens[[length(sens) + 1]] <- run_case(paste0(100 * m, "% of historical loss"), "Loss ceiling", m, loss_mult = m)
for (s_ in c(0.5, round(SEV_BASE, 3), 1.0)) sens[[length(sens) + 1]] <- run_case(paste0("severity ", s_), "Loss severity", s_, sev = s_)
for (bnds in list(c(0.75, 1.25), c(0.5, 1.5), c(0.25, 2.0))) sens[[length(sens) + 1]] <-
  run_case(paste0(bnds[1], "x to ", bnds[2], "x history"), "Capacity band", NA, lo = bnds[1], hi = bnds[2])
for (cut in c(0.15, 0.20, 0.25)) sens[[length(sens) + 1]] <- run_case(paste0("high poverty = ", 100 * cut, "%+"), "Poverty threshold", cut, seg = build_segments(cut))
seg_rf  <- build_segments(HP_CUT, "risk_rf"); seg_xgb <- build_segments(HP_CUT, "risk_xgb")
sens[[length(sens) + 1]] <- run_case("Random forest risk", "Risk model", NA, seg = seg_rf)
sens[[length(sens) + 1]] <- run_case("XGBoost risk", "Risk model", NA, seg = seg_xgb)
sens[[length(sens) + 1]] <- run_case("Random forest risk (unweighted M4)", "Risk model", NA, seg = build_segments(HP_CUT, "risk_rf_plain"))
# equity floor sweep (headline trade-off curve), including the high-poverty share of the Census population
# recalculated for FY2018-2020, and the pooled 2010-2020 figure
pop_share <- decisions$population_share_high_poverty_fy2018_20
pop_share_pooled <- decisions$population_share_high_poverty_pooled
e_grid <- sort(unique(c(seq(0, 0.15, by = 0.01), round(e_base, 4), round(pop_share, 4), round(pop_share_pooled, 4))))
equity_curve <- function(label_suffix, param, ...) {      # one LP per equity floor; ... changes the capacity band
  out <- rbindlist(lapply(e_grid, function(e) {
    r <- run_case(paste0("floor ", round(100 * e, 2), "%", label_suffix), param, e, e = e, ...)
    r[, floor := e]; r
  }), fill = TRUE)
  out[, jobs_given_up_vs_prev := shift(lp_jobs) - lp_jobs]
  out[, per_pct_point := jobs_given_up_vs_prev / (100 * (floor - shift(floor)))]
  out
}
curve <- equity_curve("", "Equity floor")
save_tab(curve, "tradeoff_curve")
sens <- rbindlist(c(sens, list(curve[, !c("floor", "jobs_given_up_vs_prev", "per_pct_point")])), fill = TRUE)
save_tab(sens, "sensitivity_table")

# ---- extended trade-off curve: floors above ~7.5% are infeasible with a 0.5x-1.5x band, so widen it ----
curve_x <- equity_curve(" (band 0.25x-3x)", "Equity floor, wide band", lo = 0.25, hi = 3)
save_tab(curve_x, "tradeoff_curve_wide_band")
decisions$max_feasible_floor_base_band <- max(curve[feasible == TRUE, floor])
gx <- ggplot(rbind(curve[feasible == TRUE][, band := "Base band: 0.5x-1.5x history"], curve_x[feasible == TRUE][, band := "Wide band: 0.25x-3x history"], fill = TRUE),
             aes(100 * floor, jobs_vs_history_pct, colour = band)) + geom_line(linewidth = 0.9) + geom_point(size = 1.8) +
  scale_colour_manual(values = c("#1f4e79", "#c0392b")) +
  geom_vline(xintercept = 100 * pop_share, linetype = 3, colour = "grey40") +
  annotate("text", x = 100 * pop_share, y = (max(curve[feasible == TRUE, jobs_vs_history_pct]) + min(curve_x[feasible == TRUE, jobs_vs_history_pct])) / 2, label = "high-poverty share of Census\npopulation, FY2018-20", hjust = -0.05, size = 3, colour = "grey30") +
  annotate("text", x = 100 * decisions$max_feasible_floor_base_band + 0.2, y = max(curve[feasible == TRUE, jobs_vs_history_pct]) - 2, label = paste0("no feasible solution\nabove ", round(100 * decisions$max_feasible_floor_base_band, 1), "% in base band"), hjust = -0.05, size = 3, colour = "#1f4e79") +
  labs(title = "Estimated jobs versus equity floor (LP optimum)", x = "Equity floor: minimum share of guarantee dollars to high-poverty counties (%)",
       y = "Estimated jobs vs history (%)", colour = NULL) + theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave(file.path(OUT_DIR, "fig_tradeoff_curve.png"), gx, width = 6.5, height = 4.2, dpi = 160)


# ---- out-of-time check of the allocation ------------------------------------------------------
# The LP picks segments with high jobs-per-dollar in the SAME cohort it is scored on, which is optimistic.
# Fair test: learn the allocation from FY2016-17 (parameters and risk from those years), apply the
# resulting multipliers (x/h) to the matching FY2018-20 segments, and score with FY2018-20 parameters.
early <- rbind(ca[, risk_chosen := scores[[chosen]]$ca], va[, risk_chosen := scores[[chosen]]$va])
seg_early <- build_segments(HP_CUT, "risk_chosen", cohort = early)
lp_early  <- solve_lp(seg_early)
seg_early[, mult := lp_early$x / h]
seg_new <- merge(copy(seg0)[, c("x_lp", "x_heur") := NULL], seg_early[, .(state, seg_sector, tier, mult)],
                 by = c("state", "seg_sector", "tier"), all.x = TRUE, sort = FALSE)
seg_new[is.na(mult), mult := 1]
x_oot <- seg_new$h * seg_new$mult
oot <- rbind(
  data.table(approach = "Historical FY2018-20", t(score_x(seg_new, seg_new$h))),
  data.table(approach = "LP learned on FY2016-17, scored on FY2018-20", t(score_x(seg_new, x_oot))),
  data.table(approach = "LP solved and scored on FY2018-20 (in-sample)", t(score_x(seg_new, lp0$x[match(paste(seg_new$state, seg_new$seg_sector, seg_new$tier),
                                                     paste(seg0$state, seg0$seg_sector, seg0$tier))]))))
oot[, spend_vs_hist := spend / spend[1] - 1]
oot[, jobs_vs_hist_pct := 100 * (jobs / jobs[1] - 1)]
oot[, loss_vs_hist_pct := 100 * (loss / loss[1] - 1)]
decisions$oot_share_of_dollars_with_early_segment <- sum(seg_new$h[seg_new$mult != 1]) / sum(seg_new$h)
save_tab(oot, "out_of_time_allocation_check")

# =====================================================================
# 9. ROBUSTNESS CHECKS (data choices re-run)
#    (a) results with and without the exact repeated records
#    (b) results with and without the cap on extreme job counts
# =====================================================================
hist_j0 <- sum(seg0$j * seg0$h)
gain0 <- 100 * (lp0$jobs / hist_j0 - 1)
# Re-run the chosen model and the LP on a reduced data set.  drop_* flag the rows to REMOVE from the training,
# calibration, test and full modeling samples.  Same settings, same split, same selection rule (the model type is kept).
variant_rows <- function(label, drop_tr, drop_ca, drop_te, drop_d) {
  keep_d <- !drop_d
  out <- data.table(check = label, metric = c("Loans in modeling sample", "Five-year charge-off rate"),
                    base_case = c(nrow(d), mean(d$outcome)), alternative = c(sum(keep_d), mean(d$outcome[keep_d])))
  i_tr <- which(!drop_tr); i_ca <- which(!drop_ca); i_te <- which(!drop_te)
  if (grepl("XGBoost", chosen)) {
    stopifnot(nrow(Xtr) == nrow(tr), nrow(Xca) == nrow(ca), nrow(Xte) == nrow(te))
    w2 <- (1 - mean(tr$outcome[i_tr])) / mean(tr$outcome[i_tr])
    m2 <- xgb.train(xg_params(w2), xgb.DMatrix(Xtr[i_tr, ], label = tr$outcome[i_tr]), nrounds = 1000,
                    evals = list(cal = xgb.DMatrix(Xca[i_ca, ], label = ca$outcome[i_ca])), early_stopping_rounds = 40, verbose = 0)
    cal2 <- platt_fit(ca$outcome[i_ca], predict(m2, xgb.DMatrix(Xca[i_ca, ])))
    p2_te <- cal2(predict(m2, xgb.DMatrix(Xte)))
  } else {                                        # random forest: same settings, class weight and recalibration (if any) as the chosen model
    weighted <- grepl("class-weighted", chosen)
    w2 <- if (weighted) (1 - mean(tr$outcome[i_tr])) / mean(tr$outcome[i_tr]) else 1
    rf2 <- fit_rf(w2, "(refit on reduced data)", trn = tr[i_tr])
    p2_te <- rf2$pred(te)
    if (weighted) p2_te <- platt_fit(ca$outcome[i_ca], rf2$pred(ca[i_ca]))(p2_te)
  }
  te2 <- copy(te)[i_te][, risk_alt := p2_te[i_te]]
  seg_alt <- build_segments(HP_CUT, "risk_alt", cohort = te2, devset = d[keep_d])
  lp_alt <- solve_lp(seg_alt)
  # same model, same scores, only the rows are removed from the allocation cohort (separates "less data" from "refit noise")
  seg_same <- build_segments(HP_CUT, "risk_chosen", cohort = te[i_te], devset = d[keep_d]); lp_same <- solve_lp(seg_same)
  out <- rbind(out, data.table(check = label,
    metric = c("Test charge-off rate", "Chosen model test PR-AUC, refit on the reduced data", "Chosen model test PR-AUC, same model scored on the reduced test set",
               "LP estimated jobs vs history (%)", "LP estimated jobs vs history (%), same model, rows removed from the allocation cohort only",
               "LP loans with a poverty tier (allocation cohort)"),
    base_case = c(mean(te$outcome), pr_auc(te$outcome, scores[[chosen]]$te), pr_auc(te$outcome, scores[[chosen]]$te), gain0, gain0, sum(seg0$loans)),
    alternative = c(mean(te$outcome[i_te]), pr_auc(te$outcome[i_te], p2_te[i_te]), pr_auc(te$outcome[i_te], scores[[chosen]]$te[i_te]),
                    100 * (lp_alt$jobs / sum(seg_alt$j * seg_alt$h) - 1), 100 * (lp_same$jobs / sum(seg_same$j * seg_same$h) - 1), sum(seg_alt$loans))))
  out
}
rob <- rbind(variant_rows("Exact repeated records removed", tr$dup_exact, ca$dup_exact, te$dup_exact, d$dup_exact),
             variant_rows("EXEMPT-status loans removed", tr$status == "EXEMPT", ca$status == "EXEMPT", te$status == "EXEMPT", d$status == "EXEMPT"))
seg_unc <- build_segments(HP_CUT, "risk_chosen", jobs_uncapped = TRUE)
lp_unc <- solve_lp(seg_unc)
rob <- rbind(rob,
  data.table(check = "Extreme job counts", metric = paste0("LP estimated jobs vs history (%), jobs capped at ", jobs_cap, " vs not capped"),
             base_case = gain0, alternative = 100 * (lp_unc$jobs / sum(seg_unc$j * seg_unc$h) - 1)),
  data.table(check = "Extreme job counts", metric = "Segments whose LP allocation changes by more than 1% of history when uncapped",
             base_case = NA_real_, alternative = sum(abs(lp_unc$x / seg_unc$h - lp0$x / seg0$h) > 0.01)))
save_tab(rob, "robustness_checks")
print(rob, digits = 4)

# ---- written data rules (written before modeling): one row per rule with the record count ----
rules <- data.table(
  rule = c("Outcome needs review (charge-off with no usable date)", "Terms above 300 months", "Zero-month terms", "Zero interest rates",
           "Guarantee ratio = 1.0", "Guarantee ratio above 1", "Job counts above the cap", "Charge-off larger than gross loan (severity ratio > 1)",
           "Exact repeated records", "Unknown poverty (county not matched or no estimate)"),
  records = c(decisions$outcome_review_dropped, decisions$term_over_300, decisions$term_zero, decisions$rate_zero,
              decisions$guar_ratio_equal_1, decisions$guar_ratio_over_1, decisions$jobs_capped_n, decisions$severity_ratio_over_1,
              n_dup_exact, sum(d$pov_group == "Unknown")),
  treatment = c("Dropped from modeling and allocation", "Kept; term is not a model feature", "Set to missing; term not a model feature",
                "Set to missing, filled with the training median", "Kept (valid)", "Capped at 1 (none expected)",
                paste0("Capped at ", jobs_cap, " (99.9th percentile of training years); LP job parameters only"), "Ratio capped at 1 in the severity average",
                "Kept in main run; the robustness checks repeat the key results without them", "Kept for modeling; excluded from the equity-tier LP"))
save_tab(rules, "data_rules")

# ---- save decision log ---------------------------------------------------
decisions$match_rate_acs <- match_rate
decisions$e_base <- e_base
decisions$hp_cut <- HP_CUT
write_json(decisions, file.path(OUT_DIR, "decisions.json"), auto_unbox = TRUE, pretty = TRUE, digits = 8)
save_tab(funnel, "sample_funnel")
writeLines(capture.output(sessionInfo()), file.path(OUT_DIR, "session_info.txt"))
log_msg("DONE")
