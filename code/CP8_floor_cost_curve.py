# =====================================================================
# KSB-622 CP8 | Insights Builders | Cost of the high-poverty floor (deck Figure 8, slide 13)
#
# What it does: re-solves the scenario tool's linear program (same as solve_alloc() in
# cp7_app/app.R) at the tool's default settings, for a range of high-poverty floors, and
# reports the estimated jobs given up compared with the same program with no floor.
# Risk version: m8_noex (XGBoost trained on loans with a known outcome), the tool's main version.
#
# Input:  cp7_app_segments.csv, written by CP7_export_app_data.R into the output folder
# Run:    python CP8_floor_cost_curve.py <output folder>/cp7_app_segments.csv
# Needs:  pandas, numpy, scipy (the HiGHS solver in scipy gives the same optimum as lpSolve)
# Check:  at 5.63% it prints 703 jobs given up and at 8% 13,686, the numbers the app shows.
# =====================================================================
import sys
import numpy as np
import pandas as pd
from scipy.optimize import linprog

SEVERITY = 0.782112201908103          # average charged-off share of a loan (cp7_control_defaults.csv)
BAND_LO, BAND_HI = 0.5, 1.5           # capacity band: each group between 0.5x and 1.5x its past dollars

seg = pd.read_csv(sys.argv[1] if len(sys.argv) > 1 else "cp7_app_segments.csv")
h = seg["h"].to_numpy()                        # FY2018-20 guarantee dollars per group (history)
j = seg["j"].to_numpy()                        # lender-estimated jobs per guarantee dollar
high = seg["high"].astype(str).str.upper().eq("TRUE").to_numpy().astype(float)
loss = seg["loss_rate_m8_noex"].to_numpy() * SEVERITY   # expected loss per guarantee dollar


def max_jobs(floor):
    """Maximize jobs: same budget, expected loss no higher than history, high-poverty share >= floor."""
    A = np.vstack([np.ones_like(h), loss, -high])
    b = [h.sum(), (loss * h).sum(), -floor * h.sum()]
    res = linprog(-j, A_ub=A, b_ub=b, bounds=list(zip(BAND_LO * h, BAND_HI * h)), method="highs")
    return -res.fun if res.status == 0 else np.nan


hist_jobs = (j * h).sum()
no_floor = max_jobs(0.0)
print(f"Groups: {len(seg)}   Jobs gain with no floor: {100 * (no_floor / hist_jobs - 1):.2f}%")
print(f"Highest feasible floor with this band: {100 * BAND_HI * h[high == 1].sum() / h.sum():.2f}%")

rows = []
for floor in [0.0563, 0.06, 0.065, 0.07, 0.075, 0.08, 0.0845]:   # 0.0563 = default (past FY2018-20 share)
    best = max_jobs(floor)
    rows.append({"floor_pct": round(100 * floor, 2),
                 "jobs_given_up": None if np.isnan(best) else round(no_floor - best),
                 "jobs_gain_vs_history_pct": None if np.isnan(best) else round(100 * (best / hist_jobs - 1), 2)})
out = pd.DataFrame(rows)
print(out.to_string(index=False))
out.to_csv("cp8_floor_cost_curve.csv", index=False)
