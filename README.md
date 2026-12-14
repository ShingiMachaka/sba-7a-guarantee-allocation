# SBA 7(a) Loan Guarantee Allocation: More Jobs at No Added Expected Loss

Can the U.S. Small Business Administration (SBA) support more jobs with the same 7(a) guarantee budget, without raising expected losses or shrinking the share that reaches high-poverty counties?

This project answers that question with a machine-learning risk model feeding a linear program, audits the result for fairness and data quality, and puts it in an interactive scenario tool for a program officer.

**Live scenario tool:** https://sba-7a-scenario-tool.shinyapps.io/cp7_app

Team **Insights Builders**: Gowtham Yaikuntam, Shingi Machaka, Mohammed Almazrouai.
Built for the Analytics & AI Capstone (KSB-622), Kogod School of Business, American University, Fall 2026.

---

## Results in brief

| | |
|---|---|
| Estimated jobs, fair out-of-time test | **+12.0%** vs. the actual FY2018-20 allocation, same budget and expected loss |
| Estimated jobs, same-year (in-sample) | +14.7% |
| Cost of keeping the past high-poverty share (5.63%) | 703 estimated jobs |
| Cost of an 8% high-poverty floor | 13,686 estimated jobs (about 20 times as many) |
| Highest feasible floor with a 0.5x-1.5x capacity band | 8.45% (high-poverty counties hold 9.3% of the population) |

"Jobs" are the estimates lenders report at approval, not audited counts.

![Cost of the high-poverty floor](figures/fig_floor_cost_curve.png)

**The main trade-off.** Every risk model we tested rates loans in high-poverty counties as riskier, relative to other counties, than they turned out to be. An optimizer with no floor therefore moves money away from those counties. Holding their past share costs little, but each step toward population parity costs sharply more. Where to set the floor is a policy decision for SBA; the tool shows its price.

## Approach

1. **Data.** SBA 7(a) loan-level FOIA records (934,089 rows, as of June 30, 2026) joined to Census ACS 5-year county poverty through a county-to-FIPS lookup (99.8% matched). After cleaning: 510,801 loans approved FY2010-20. Borrower names and addresses are dropped.
2. **Outcome.** Charged off within 60 months of approval (3.84% of loans), so every loan has a full five-year window.
3. **Risk model.** Nine configurations of logistic regression, random forest and XGBoost on ten features known at approval. Time-based split: train FY2010-15, calibrate FY2016, select FY2017, test FY2018-20 once. Selection rule fixed before testing. A leakage test showed loan term inflates PR-AUC from 0.076 to 0.345, so term is excluded.
4. **Optimization.** A linear program (R `lpSolve`) sets guarantee dollars for 1,062 state x industry x county-poverty groups to maximize estimated jobs, subject to the same total budget, expected loss no higher than history, a high-poverty floor, and a 0.5x-1.5x capacity band. Compared against the historical allocation and a simple ranking heuristic.
5. **Audit.** Calibration by loan size and poverty tier, a poverty-proxy test, an interest-rate-only benchmark, EXEMPT-status label checks, and sensitivity to every parameter.
6. **Scenario tool.** R Shiny app where a reviewer moves the budget, loss limit, floor and band, sees who gains and loses, and records a named approval.

The final tool uses XGBoost trained only on loans with a known outcome. Loans with SBA status EXEMPT (outcome not reported; 37% of FY2020 loans) are left out of training but kept in the allocation.

## Limitations

- Jobs are unaudited lender estimates; gains come from shifting dollars to groups that report more jobs per dollar, not from lower risk.
- The data cover approved loans only, with no information on declined applicants or owner demographics.
- Poverty is measured at the county level, not for the borrower.
- The capacity band is a team assumption (no demand data) and is the largest driver of the result.
- Risk scores are for comparing groups, never for judging an individual borrower.

## Repository layout

```
code/
  acs5_download.R           download the Census ACS county files (needs a free API key)
  CP5_InsightsBuilders.R    raw files -> sample, models, selection, segments, linear program, sensitivity
  CP6_extra_checks.R        governance and bias audit checks
  CP7_export_app_data.R     final models on known outcomes, four risk versions, data for the app
  CP8_floor_cost_curve.py   cost of the high-poverty floor (figure above)
  exempt_vintage_check.R    what EXEMPT loans became in a later SBA release
  cp3_prep.py               early data-preparation script (kept for reference)
  app/app.R, app_data.rds   the Shiny scenario tool
figures/                    charts produced by the code
results/                    key output tables (CSV)
reports/                    method/evaluation report and governance audit (PDF)
data/README.md              where to download the public input data
```

## How to reproduce

1. Download the input data (see `data/README.md`) into one folder, e.g. `input/`.
2. In R (packages: data.table, ranger, xgboost, lpSolve, pROC, ggplot2, jsonlite):
   ```
   Rscript code/CP5_InsightsBuilders.R input out
   Rscript code/CP6_extra_checks.R input out code/CP5_InsightsBuilders.R
   cd code && Rscript CP7_export_app_data.R ../input ../out
   ```
3. Copy `out/app_data.rds` next to `code/app/app.R` (a copy is included) and run `shiny::runApp("code/app")` (packages: shiny, data.table, lpSolve, ggplot2).
4. `python code/CP8_floor_cost_curve.py out/cp7_app_segments.csv` (pandas, numpy, scipy).

Seeds are fixed, so the results repeat.

## AI use

Claude (Anthropic) helped write and run the analysis code, check figures against the outputs, and draft documents. The team reviewed and is responsible for all content.
