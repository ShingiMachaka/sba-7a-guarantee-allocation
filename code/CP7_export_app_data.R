# =====================================================================
# KSB-622 CP7 | Insights Builders | Step 1: data for the scenario tool
#
# What it does
#   1. Runs CP5 (if it has not run in this session) to get the loans, models and segments.
#   2. Refits M4 and M8 WITHOUT EXEMPT loans in training (their outcome is unknown).
#   3. Builds one segment table (state x sector x poverty tier) with four risk versions:
#        M4 / M8  x  trained with all loans / trained without EXEMPT
#   4. Computes the fair out-of-time gain for each version (the "about +13%" check).
#   5. Saves everything the app needs in ONE file: app_data.rds
#
# Run (same folders as CP5):
#   Rscript CP7_export_app_data.R <input folder> <output folder>
# =====================================================================
if (!exists("seg0")) source("CP5_InsightsBuilders.R")
M4 <- "M4 Random forest, unweighted"
M8 <- "M8 XGBoost, weighted + early stopping + Platt"

# ---------------------------------------------------------------------
# 1. Risk scores for every loan, four versions
#    "all"  = trained on all loans, EXEMPT counted as "no charge-off" (CP5 as submitted)
#    "noex" = trained only on loans with a known outcome (EXEMPT left out of training)
#    EXEMPT loans stay in the ALLOCATION either way: their dollars and jobs are real,
#    only their repayment outcome is unknown.
# ---------------------------------------------------------------------
known_tr <- tr$status != "EXEMPT"; known_ca <- ca$status != "EXEMPT"

log_msg("CP7: refitting M8 without EXEMPT loans")
w_noex <- (1 - mean(tr$outcome[known_tr])) / mean(tr$outcome[known_tr])
m8_noex <- xgb.train(xg_params(w_noex), xgb.DMatrix(Xtr[known_tr, ], label = tr$outcome[known_tr]), nrounds = 1000,
                     evals = list(cal = xgb.DMatrix(Xca[known_ca, ], label = ca$outcome[known_ca])),
                     early_stopping_rounds = 40, verbose = 0)
cal8 <- platt_fit(ca$outcome[known_ca], predict(m8_noex, xgb.DMatrix(Xca[known_ca, ])))
p8n <- lapply(list(ca = Xca, va = Xva, te = Xte), function(X) cal8(predict(m8_noex, xgb.DMatrix(X))))

log_msg("CP7: refitting M4 without EXEMPT loans")
rf_noex <- fit_rf(1, "(unweighted, no EXEMPT in training)", trn = tr[known_tr])
p4n <- list(ca = rf_noex$pred(ca), va = rf_noex$pred(va), te = rf_noex$pred(te))

versions <- list(
  m4_all  = list(model = "M4 random forest",   training = "All loans (EXEMPT = no charge-off)", p = scores[[M4]]),
  m8_all  = list(model = "M8 XGBoost",         training = "All loans (EXEMPT = no charge-off)", p = scores[[M8]]),
  m4_noex = list(model = "M4 random forest",   training = "Known outcomes only (EXEMPT left out)", p = p4n),
  m8_noex = list(model = "M8 XGBoost",         training = "Known outcomes only (EXEMPT left out)", p = p8n))
for (v in names(versions)) {
  col <- paste0("risk_", v)
  te[, (col) := versions[[v]]$p$te]; ca[, (col) := versions[[v]]$p$ca]; va[, (col) := versions[[v]]$p$va]
}

# ---------------------------------------------------------------------
# 2. One segment table with all four risk versions
#    Segments do not depend on the risk column, so the rows line up; checked below.
# ---------------------------------------------------------------------
seg_by_v <- lapply(names(versions), function(v) build_segments(HP_CUT, paste0("risk_", v)))
key <- function(s) paste(s$state, s$seg_sector, s$tier)
for (s in seg_by_v) stopifnot(identical(key(s), key(seg_by_v[[1]])))

app_seg <- copy(seg_by_v[[1]])[, .(state, sector = seg_sector, tier, high, loans, h, jobs, j, charged_off)]
for (i in seq_along(versions)) app_seg[, (paste0("loss_rate_", names(versions)[i])) := seg_by_v[[i]]$exp_loss_rate]
app_seg[, jobs_per_1m := 1e6 * j]                                 # lender-estimated jobs per $1M of guarantee
app_seg[, small := loans < 100]                                   # flag: few loans, so treat results as a range
app_seg[, merged := sector == "Other sectors"]                    # small state-sector groups pooled in CP5

# EXEMPT share by segment (how much of each group's outcome is unknown)
al_tmp <- copy(te)[, tier := fifelse(is.na(pov_rate), "Unknown", fifelse(pov_rate >= HP_CUT, "High", "Low"))]
ex_state_tier <- al_tmp[tier != "Unknown", .(exempt_share = mean(status == "EXEMPT")), by = .(state, tier)]
app_seg <- merge(app_seg, ex_state_tier, by = c("state", "tier"), all.x = TRUE, sort = FALSE)
stopifnot(nrow(app_seg) == nrow(seg0))

# ---------------------------------------------------------------------
# 3. Checks per version (shown in the app so users can judge each version)
#    Calibration is measured on test loans with a KNOWN outcome, weighted by dollars,
#    overall and by poverty tier. 1.00 = predicted losses match observed losses.
# ---------------------------------------------------------------------
kt <- te[status != "EXEMPT" & !is.na(pov_rate)][, tier := fifelse(pov_rate >= HP_CUT, "High", "Low")]
oot_gain <- function(v) {                                        # same method as CP5 section 8
  col <- paste0("risk_", v)
  early <- rbind(copy(ca), copy(va), fill = TRUE)
  se <- build_segments(HP_CUT, col, cohort = early); le <- solve_lp(se)
  se[, mult := le$x / h]
  m <- se$mult[match(key(seg0), paste(se$state, se$seg_sector, se$tier))]; m[is.na(m)] <- 1
  100 * (sum(seg0$j * seg0$h * m) / sum(seg0$j * seg0$h) - 1)
}
checks <- rbindlist(lapply(names(versions), function(v) {
  col <- paste0("risk_", v); s <- seg_by_v[[match(v, names(versions))]]; l <- solve_lp(s)
  dw <- function(dt) sum(dt$guar * dt[[col]]) / sum(dt$guar * dt$outcome)
  data.table(version = v, model = versions[[v]]$model, training = versions[[v]]$training,
             test_prauc_known = pr_auc(kt$outcome, kt[[col]]),
             dollar_pred_obs_all = dw(kt), dollar_pred_obs_high = dw(kt[tier == "High"]), dollar_pred_obs_low = dw(kt[tier == "Low"]),
             gain_in_sample_pct = 100 * (l$jobs / sum(s$j * s$h) - 1), gain_out_of_time_pct = oot_gain(v))
}))

# ---------------------------------------------------------------------
# 4. Defaults for the app controls, each with WHERE IT COMES FROM
#    source_type: "Data" (measured from SBA/Census), "Team choice" (our assumption), "Policy" (SBA's call)
# ---------------------------------------------------------------------
hist_high <- sum(app_seg$h[app_seg$high]) / sum(app_seg$h)
pop_high  <- decisions$population_share_high_poverty_fy2018_20
defaults <- data.table(
  control = c("budget_mult", "loss_mult", "floor", "cap_lo", "cap_hi", "severity", "poverty_cut", "jobs_cap"),
  label   = c("Guarantee budget (x FY2018-20 total)", "Expected-loss limit (x FY2018-20 level)", "High-poverty floor (share of dollars)",
              "Capacity band: lowest multiple", "Capacity band: highest multiple", "Loss severity (share of a charged-off loan lost)",
              "High-poverty county cut-off", "Jobs cap per loan"),
  value   = c(1, 1, hist_high, CAP_LO, CAP_HI, SEV_BASE, HP_CUT, decisions$jobs_cap),
  source_type = c("Data", "Data", "Data (policy choice to change)", "Team choice", "Team choice", "Data", "Census convention", "Data"),
  source  = c(sprintf("Total FY2018-20 guarantee dollars in our segments ($%.1fB). Keeping it equal makes the comparison like-for-like.", sum(app_seg$h) / 1e9),
              "Expected loss of the actual FY2018-20 allocation, so the tool never adds risk unless the user allows it.",
              sprintf("High-poverty share of FY2018-20 dollars (%.2f%%). Population share is %.1f%%; choosing a higher floor is SBA's policy call.", 100 * hist_high, 100 * pop_high),
              "Our assumption: no group falls below half its past dollars. Not SBA policy; no demand data available.",
              "Our assumption: no group grows past 1.5x its past dollars. The largest driver of the result.",
              "Average charged-off share of a loan, FY2010-15 charge-offs. Changes loss dollars, not the allocation.",
              "Census Bureau poverty-area convention (20%+), applied to counties.",
              "99.9th percentile of training-year job counts; trims a few extreme lender entries."))

app_data <- list(
  seg = app_seg, versions = checks, defaults = defaults,
  context = list(pop_share_high = pop_high, hist_share_high = hist_high, n_loans = sum(app_seg$loans),
                 exempt_share_test = mean(te$status == "EXEMPT"), years = "FY2018-20 loans; models trained FY2010-15",
                 created = as.character(Sys.time())))
saveRDS(app_data, file.path(OUT_DIR, "app_data.rds"))
save_tab(app_seg, "cp7_app_segments"); save_tab(checks, "cp7_risk_versions"); save_tab(defaults, "cp7_control_defaults")

cat("\n================ CP7 APP DATA ================\n")
cat("Segments:", nrow(app_seg), "| loans:", sum(app_seg$loans), "| dollars ($B):", round(sum(app_seg$h) / 1e9, 2), "\n")
print(checks[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)])
cat("\nSaved:", file.path(OUT_DIR, "app_data.rds"), "\n")
log_msg("CP7 export DONE")
