# =====================================================================
# CP6_extra_checks.R  (Insights Builders, KSB 622)
# Extra audit checks reported in CP6: EXEMPT by year, interest-rate benchmark, poverty-proxy test,
# loan-size calibration (M4 vs M8), poverty-tier calibration on the final allocation, minimum segment
# size, validation-year calibration.
#
# How it works: it loads CP5_InsightsBuilders.R up to the point where the models, segments and the base
# linear program exist, then runs the extra checks on those objects.
# Usage:  Rscript CP6_extra_checks.R <data_dir> <out_dir> [path/to/CP5_InsightsBuilders.R]
#         (data_dir and out_dir are the same two arguments CP5_InsightsBuilders.R takes)
# Outputs: cp6_*.csv files in <out_dir>
# Run time: about 5 minutes. The CP5 part is deterministic (fixed seeds).
# =====================================================================
args <- commandArgs(trailingOnly = TRUE)
cp5_path <- if (length(args) >= 3) args[3] else "CP5_InsightsBuilders.R"
main <- readLines(cp5_path)
stop_at <- grep("seg0\\[, x_lp := lp0\\$x\\]", main)[1]
stopifnot(!is.na(stop_at))
eval(parse(text = main[1:stop_at]), envir = globalenv())   # loads data, fits M1-M9, builds segments, solves base LP

# =====================================================================
# CP6 EXTRAS (appended after the CP5 pipeline: models, selection, segments, LP are all in memory)
# =====================================================================
log_msg("CP6 extras start")
P  <- scores[[chosen]]$te
P8 <- scores[["M8 XGBoost, weighted + early stopping + Platt"]]$te
te[, exempt := status == "EXEMPT"]

# ---- A. EXEMPT loans: share, observed rate, predicted-to-observed ratio and PR-AUC by approval year, with and without ----
ex_row <- function(i, lab) {
  j <- i & !te$exempt
  data.table(period = lab, loans = sum(i), exempt_share = mean(te$exempt[i]),
             obs_all = mean(te$outcome[i]), obs_no_exempt = mean(te$outcome[j]),
             pred_all = mean(P[i]), pred_no_exempt = mean(P[j]),
             ratio_all = mean(P[i]) / mean(te$outcome[i]), ratio_no_exempt = mean(P[j]) / mean(te$outcome[j]),
             prauc_all = pr_auc(te$outcome[i], P[i]), prauc_no_exempt = pr_auc(te$outcome[j], P[j]))
}
exA <- rbindlist(c(lapply(TEST_FY, function(f) ex_row(te$fy == f, as.character(f))), list(ex_row(rep(TRUE, nrow(te)), "FY2018-20"))))
save_tab(exA, "cp6_exempt_by_year")
print(exA)

# ---- B. Interest-rate-only benchmark, and the chosen model with the rate removed ----
rt <- te$rate; rt[is.na(rt)] <- median(tr$rate, na.rm = TRUE)
rate_only <- data.table(item = "Rank loans by interest rate alone", test_prauc = pr_auc(te$outcome, rt),
                        test_roc = as.numeric(auc(roc(te$outcome, rt, quiet = TRUE))))
FEATS_save <- FEATS
FEATS <- setdiff(FEATS_save, "rate")
rf_nr <- fit_rf(1, "(no interest rate)")
p_nr <- rf_nr$pred(te)
FEATS <- FEATS_save
rate_only <- rbind(rate_only,
  data.table(item = "Chosen model without interest rate (refit)", test_prauc = pr_auc(te$outcome, p_nr), test_roc = as.numeric(auc(roc(te$outcome, p_nr, quiet = TRUE)))),
  data.table(item = "Chosen model (M4)", test_prauc = pr_auc(te$outcome, P), test_roc = as.numeric(auc(roc(te$outcome, P, quiet = TRUE)))),
  data.table(item = "Base rate (random ranking)", test_prauc = mean(te$outcome), test_roc = 0.5))
# paired bootstrap: chosen model minus rate-only
set.seed(11); yy <- te$outcome; bd <- numeric(300)
for (b in 1:300) { ii <- sample(length(yy), replace = TRUE); bd[b] <- pr_auc(yy[ii], P[ii]) - pr_auc(yy[ii], rt[ii]) }
rate_only[, boot_diff_vs_rate_only_lo95 := c(NA, NA, unname(quantile(bd, 0.025)), NA)]
rate_only[, boot_diff_vs_rate_only_hi95 := c(NA, NA, unname(quantile(bd, 0.975)), NA)]
save_tab(rate_only, "cp6_interest_rate_benchmark")
print(rate_only)

# ---- C. Proxy test: can sector, processing method or business age tell us whether a loan is in a high-poverty county? ----
dev_k <- d[fy %in% c(TRAIN_FY, CAL_FY, VALID_FY) & !is.na(pov_rate)][, hp := as.integer(pov_rate >= HP_CUT)]
te_k  <- te[!is.na(pov_rate)][, hp := as.integer(pov_rate >= HP_CUT)]
proxy_auc <- function(vars) {
  tr_d <- as.data.frame(dev_k[, c("hp", vars), with = FALSE]); te_d <- as.data.frame(te_k[, vars, with = FALSE])
  for (v in vars) {
    tr_d[[v]] <- factor(tr_d[[v]]); lv <- levels(tr_d[[v]])
    x <- as.character(te_d[[v]]); x[!(x %in% lv)] <- lv[1]; te_d[[v]] <- factor(x, levels = lv)
  }
  m <- suppressWarnings(glm(hp ~ ., data = tr_d, family = binomial))
  p <- suppressWarnings(predict(m, newdata = te_d, type = "response"))
  as.numeric(auc(roc(te_k$hp, p, quiet = TRUE)))
}
proxy <- data.table(
  predictors = c("NAICS sector", "Processing method", "Business-age band", "Sector + processing + business age", "State (geography, for comparison)", "Sector + processing + age + state"),
  auc_for_high_poverty = c(proxy_auc("sector"), proxy_auc("processing"), proxy_auc("age_band"),
                           proxy_auc(c("sector", "processing", "age_band")), proxy_auc("state"), proxy_auc(c("sector", "processing", "age_band", "state"))))
proxy[, high_poverty_share_of_test_loans := mean(te_k$hp)]
save_tab(proxy, "cp6_proxy_test")
print(proxy)
# where is high poverty concentrated (loan share), by sector and processing method
hp_by <- function(col) te_k[, .(loans = .N, high_poverty_share = mean(hp)), by = .(group = as.character(get(col)))][loans >= 1000][order(-high_poverty_share)]
save_tab(rbind(hp_by("sector")[, dim := "sector"], hp_by("processing")[, dim := "processing"], hp_by("age_band")[, dim := "age"]), "cp6_highpoverty_share_by_group")

# ---- D. Loan-size calibration (M4 vs M8) and a size-based recalibration ----
brk <- unique(quantile(tr$gross, 0:10 / 10)); brk[1] <- -Inf; brk[length(brk)] <- Inf
te[, sz := cut(gross, brk, labels = FALSE)]; ca[, sz := cut(gross, brk, labels = FALSE)]
size_tab <- function(p, lab) te[, .(loans = .N, guar_share = sum(guar) / sum(te$guar), obs_loan = mean(outcome), pred_loan = mean(p[.I]),
                                    obs_dollar = sum(guar * outcome) / sum(guar), pred_dollar = sum(guar * p[.I]) / sum(guar)), by = sz][order(sz)][
                                    , `:=`(model = lab, ratio_dollar = pred_dollar / obs_dollar)]
sz_tab <- rbind(size_tab(P, "M4"), size_tab(P8, "M8"))
save_tab(sz_tab, "cp6_size_calibration")
print(sz_tab[, .(model, sz, guar_share = round(guar_share, 3), obs_dollar = round(obs_dollar, 4), pred_dollar = round(pred_dollar, 4), ratio_dollar = round(ratio_dollar, 2))])
# recalibration factor per size decile, fitted on FY2016 only (dollar-weighted), applied to M4
Pca <- scores[[chosen]]$ca
fac <- ca[, .(f = sum(guar * outcome) / sum(guar * Pca[.I])), by = sz]
fac_v <- setNames(fac$f, fac$sz)
P4s <- P * fac_v[as.character(te$sz)]
dollar_ratio <- function(p) sum(te$guar * p) / sum(te$guar * te$outcome)
size_fix <- data.table(version = c("M4 as selected", "M4 with size-band recalibration (fit on FY2016)", "M8 (XGBoost + Platt)"),
                       dollar_weighted_ratio = c(dollar_ratio(P), dollar_ratio(P4s), dollar_ratio(P8)),
                       test_prauc = c(pr_auc(te$outcome, P), pr_auc(te$outcome, P4s), pr_auc(te$outcome, P8)),
                       mean_pred_loan_weighted = c(mean(P), mean(P4s), mean(P8)))
te[, risk_sizecal := P4s]
seg_sz <- build_segments(HP_CUT, "risk_sizecal"); lp_sz <- solve_lp(seg_sz)
seg_x8 <- build_segments(HP_CUT, "risk_xgb");     lp_x8 <- solve_lp(seg_x8)
key <- function(s) paste(s$state, s$seg_sector, s$tier)
mult0 <- setNames(seg0$x_lp / seg0$h, key(seg0))
agree <- function(seg, lp) { m <- setNames(lp$x / seg$h, key(seg)); k <- intersect(names(m), names(mult0))
  c(corr_multiplier = cor(m[k], mult0[k]),
    dollars_moved_pct = 100 * sum(abs(m[k] - mult0[k]) * seg0$h[match(k, key(seg0))]) / sum(seg0$h)) }
size_fix[, `:=`(lp_jobs_vs_hist_pct = c(100 * (lp0$jobs / sum(seg0$j * seg0$h) - 1),
                                         100 * (lp_sz$jobs / sum(seg_sz$j * seg_sz$h) - 1),
                                         100 * (lp_x8$jobs / sum(seg_x8$j * seg_x8$h) - 1)),
                corr_alloc_vs_base = c(1, agree(seg_sz, lp_sz)[1], agree(seg_x8, lp_x8)[1]),
                dollars_moved_vs_base_pct = c(0, agree(seg_sz, lp_sz)[2], agree(seg_x8, lp_x8)[2]))]
save_tab(size_fix, "cp6_size_recalibration_test")
print(size_fix)

# ---- E. Poverty-tier calibration carried to the final allocation (dollar-weighted, FY2018-20) ----
# observed dollar-weighted charge-off rate per segment, then weighted by the dollars each allocation sends there
al <- copy(te)[, tier := fifelse(is.na(pov_rate), "Unknown", fifelse(pov_rate >= HP_CUT, "High", "Low"))]
cnt <- d[fy %in% c(TRAIN_FY, CAL_FY, VALID_FY)][, tier := fifelse(is.na(pov_rate), "Unknown", fifelse(pov_rate >= HP_CUT, "High", "Low"))][, .N, by = .(state, sector, tier)]
small <- cnt[N < MIN_SEG, .(state, sector, tier, merge = TRUE)]
al <- merge(al, small, by = c("state", "sector", "tier"), all.x = TRUE)
al[, seg_sector := fifelse(!is.na(merge) & merge, "Other sectors", as.character(sector))]
seen <- cnt[N >= MIN_SEG, .(state, sector, tier, ok = TRUE)]
al <- merge(al, seen, by = c("state", "sector", "tier"), all.x = TRUE)
al[is.na(ok), seg_sector := "Other sectors"]
al <- al[tier != "Unknown"]
obs_seg <- al[, .(obs_rate_dollar = sum(guar * outcome) / sum(guar)), by = .(state, seg_sector, tier)]
sg <- merge(seg0, obs_seg, by = c("state", "seg_sector", "tier"), sort = FALSE)
stopifnot(nrow(sg) == nrow(seg0), abs(sum(sg$h) - sum(seg0$h)) < 1)
alloc_cal <- rbindlist(lapply(c("Low", "High", "All"), function(tt) {
  s <- if (tt == "All") sg else sg[tier == tt]
  rbindlist(list(
    data.table(tier = tt, allocation = "Historical", pred = sum(s$h * s$exp_loss_rate) / sum(s$h), obs = sum(s$h * s$obs_rate_dollar) / sum(s$h)),
    data.table(tier = tt, allocation = "LP", pred = sum(s$x_lp * s$exp_loss_rate) / sum(s$x_lp), obs = sum(s$x_lp * s$obs_rate_dollar) / sum(s$x_lp))))
}))
alloc_cal[, ratio := pred / obs]
save_tab(alloc_cal, "cp6_allocation_calibration_by_tier")
print(alloc_cal)

# ---- F. Minimum segment size: 30 (base), 100, 300 ----
early <- rbind(ca[, risk_chosen := scores[[chosen]]$ca], va[, risk_chosen := scores[[chosen]]$va], fill = TRUE)
oot_gain <- function() {
  s0 <- build_segments(); se <- build_segments(HP_CUT, "risk_chosen", cohort = early)
  le <- solve_lp(se); se[, mult := le$x / h]
  sn <- merge(copy(s0), se[, .(state, seg_sector, tier, mult)], by = c("state", "seg_sector", "tier"), all.x = TRUE, sort = FALSE)
  sn[is.na(mult), mult := 1]
  100 * (score_x(sn, sn$h * sn$mult)["jobs"] / score_x(sn, sn$h)["jobs"] - 1)
}
MIN_SEG_save <- MIN_SEG; base_mult <- mult0
minseg <- rbindlist(lapply(c(30, 100, 300), function(ms) {
  MIN_SEG <<- ms
  s <- build_segments(); l <- solve_lp(s)
  m <- setNames(l$x / s$h, key(s)); k <- intersect(names(m), names(base_mult))
  data.table(min_segment_loans = ms, segments = nrow(s), share_dollars_in_other_sectors = sum(s$h[s$seg_sector == "Other sectors"]) / sum(s$h),
             lp_jobs_vs_hist_pct = 100 * (l$jobs / sum(s$j * s$h) - 1), out_of_time_gain_pct = unname(oot_gain()),
             at_lower = l$at_lo, at_upper = l$at_hi, strictly_between = nrow(s) - l$at_lo - l$at_hi,
             corr_multiplier_vs_base = cor(m[k], base_mult[k]), shadow_equity = l$duals[3])
}))
MIN_SEG <- MIN_SEG_save
save_tab(minseg, "cp6_min_segment_sensitivity")
print(minseg)

# ---- G. Where are small segments? (FY2018-20 loans per segment) ----
small_seg <- data.table(
  threshold_loans = c(30, 50, 100),
  segments_below = sapply(c(30, 50, 100), function(t) sum(seg0$loans < t)),
  share_of_segments = sapply(c(30, 50, 100), function(t) mean(seg0$loans < t)),
  share_of_dollars = sapply(c(30, 50, 100), function(t) sum(seg0$h[seg0$loans < t]) / sum(seg0$h)))
save_tab(small_seg, "cp6_small_segments")
print(small_seg)
log_msg("CP6 extras done")

# ---- H. Validation-year (FY2017) dollar-weighted calibration, so the M4-vs-M8 comparison does not rest on test data alone ----
log_msg("CP6 extras (validation calibration) start")
dv <- rbindlist(lapply(c("M4 Random forest, unweighted", "M6 Random forest, class-weighted + Platt", "M8 XGBoost, weighted + early stopping + Platt", "M2 Logistic regression"), function(nm) {
  p <- scores[[nm]]$va
  data.table(model = nm, val_dollar_pred = sum(va$guar * p) / sum(va$guar), val_dollar_obs = sum(va$guar * va$outcome) / sum(va$guar),
             val_ratio_dollar = (sum(va$guar * p) / sum(va$guar)) / (sum(va$guar * va$outcome) / sum(va$guar)),
             val_prauc = pr_auc(va$outcome, p))
}))
save_tab(dv, "cp6_validation_dollar_calibration")
print(dv)
brk <- unique(quantile(tr$gross, 0:10 / 10)); brk[1] <- -Inf; brk[length(brk)] <- Inf
va[, sz := cut(gross, brk, labels = FALSE)]
vs <- rbindlist(lapply(c("M4 Random forest, unweighted", "M8 XGBoost, weighted + early stopping + Platt"), function(nm) {
  p <- scores[[nm]]$va
  va[, .(guar_share = sum(guar) / sum(va$guar), obs_dollar = sum(guar * outcome) / sum(guar), pred_dollar = sum(guar * p[.I]) / sum(guar)), by = sz][order(sz)][
    , `:=`(model = nm, ratio = pred_dollar / obs_dollar)]
}))
save_tab(vs, "cp6_validation_size_calibration")

# ---- I. Calibration by poverty tier and loan-size group, M4 vs M8, on the test years ----
log_msg("CP6 extras (tier and size calibration by model) start")
brk <- unique(quantile(tr$gross, 0:10 / 10))      # decile cut points of loan size in the training years
Pm <- list(M4 = scores[["M4 Random forest, unweighted"]]$te, M8 = scores[["M8 XGBoost, weighted + early stopping + Platt"]]$te)
te[, tier3 := fifelse(is.na(pov_rate), "Unknown", fifelse(pov_rate >= HP_CUT, "High", "Low"))]
te[, szg := fifelse(gross >= brk[10], "Top 10% of loans", fifelse(gross >= brk[9], "Next 10%", "Other 80%"))]
grp <- function(col) rbindlist(lapply(names(Pm), function(m) te[, .(model = m, loans = .N, guar_share = sum(guar) / sum(te$guar),
   obs_loan = mean(outcome), pred_loan = mean(Pm[[m]][.I]), obs_dollar = sum(guar * outcome) / sum(guar), pred_dollar = sum(guar * Pm[[m]][.I]) / sum(guar)), by = col]))
tb <- rbind(grp("tier3")[, .(dim = "tier", grp = tier3, model, loans, guar_share, obs_loan, pred_loan, obs_dollar, pred_dollar)],
            grp("szg")[, .(dim = "size", grp = szg, model, loans, guar_share, obs_loan, pred_loan, obs_dollar, pred_dollar)])
tb[, `:=`(ratio_loan = pred_loan / obs_loan, ratio_dollar = pred_dollar / obs_dollar)]
save_tab(tb, "cp6_calibration_tier_size_models")
print(tb[order(dim, grp, model)])
log_msg("CP6 extras done")
