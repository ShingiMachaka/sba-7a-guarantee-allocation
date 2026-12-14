# =====================================================================
# KSB-622 CP5 | Insights Builders | Supporting check (not part of the main pipeline)
# What does the EXEMPT loan status turn into in a LATER SBA release?
#
# Compares the June 30, 2026 release (the one the CP5 pipeline uses) with the September 30, 2026 release.
# Loans are matched across releases on twelve fields that do not change over a loan's life
# (program, lender location, borrower name and street and ZIP, amounts, dates, NAICS, term, county);
# exact repeats are numbered so each copy matches one copy.  Borrower fields are used only to build the
# match key in memory; nothing identifying is written to the output.
#
# Run:  Rscript exempt_vintage_check.R <folder with the four FOIA csv files> <output folder>
# Needs: data.table
# =====================================================================
suppressWarnings(if (dir.exists("/root/Rlib")) .libPaths(c("/root/Rlib", .libPaths())))
library(data.table)
args   <- commandArgs(trailingOnly = TRUE)
IN_DIR <- if (length(args) >= 1) args[1] else "."
OUT    <- if (length(args) >= 2) args[2] else "out_cp5"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

cols <- c("Program", "LocationID", "BorrName", "BorrStreet", "BorrZip", "GrossApproval", "SBAGuaranteedApproval", "ApprovalDate",
          "FirstDisbursementDate", "NaicsCode", "TermInMonths", "ProjectCounty", "LoanStatus", "ChargeOffDate", "ApprovalFY")
read_release <- function(tag) {
  f <- file.path(IN_DIR, c(paste0("FOIA_7a_FY2010_FY2019_asof_", tag, ".csv"), paste0("FOIA_7a_FY2020_Present_asof_", tag, ".csv")))
  x <- rbindlist(lapply(f, fread, select = cols, colClasses = "character"))
  x[, k := do.call(paste, c(.SD, sep = "|")), .SDcols = cols[1:12]]
  x[, key := paste(k, seq_len(.N), sep = "#"), by = k]          # number exact repeats so copies match one-to-one
  x[, status := toupper(gsub(" ", "", LoanStatus))]
  x[, .(key, status, fy = as.integer(ApprovalFY), appr = as.Date(ApprovalDate), co = as.Date(ChargeOffDate))]
}
old <- read_release("260630"); new <- read_release("260930")
m <- merge(old, new, by = "key", suffixes = c("_old", "_new"))
cat("loans in both releases:", nrow(m), "of", nrow(old), "(June 30) and", nrow(new), "(Sept 30)\n")

add_months <- function(x, mm) { lt <- as.POSIXlt(x); lt$mon <- lt$mon + mm; as.Date(lt) }
ex <- m[status_old == "EXEMPT"]
ex[, now := fcase(status_new == "EXEMPT", "still EXEMPT", status_new == "PIF", "paid in full", status_new == "CHGOFF", "charged off", default = "other")]
ex[, within_60_months := status_new == "CHGOFF" & !is.na(co_new) & co_new <= add_months(appr_old, 60)]
tab <- ex[, .(loans = .N, charged_off_within_60_months_of_approval = sum(within_60_months)),
          by = .(approval_years = fifelse(fy_old <= 2020, "FY2010-2020", "FY2021 and later"), status_in_Sept_release = now)][order(approval_years, -loans)]
print(tab)
fwrite(tab, file.path(OUT, "exempt_vintage_check.csv"))
