"""
CP3 data prep: SBA loan file (504 or 7(a)) -> clean cohort, 5-year default outcome, summaries,
optional Census ACS county join.  pip install pandas numpy scipy openpyxl

Usage:  python cp3_prep.py            (edit CONFIG first)
Outputs (in ./out): clean CSV (no personal identifiers), funnel.json, summary_numeric.csv,
summary_categorical.csv, findings.txt, county_level.csv, unmatched_counties.csv (if ACS JSON present)
"""
import os, re, json
import numpy as np
import pandas as pd
from scipy import stats

# ------------------------------------------------------------------ CONFIG
SBA_FILES = ["FOIA_7a_FY2010_FY2019_asof_260630.csv", "FOIA_7a_FY2020_Present_asof_260630.csv"]   # .xlsx or .csv
PROGRAM_LABEL = "7a"                  # label used in the outputs
WINDOW_MONTHS = 60                     # default = charged off within 60 months of approval
MIN_FY = 2010
ACS_JSON = "acs5_2019_county.json"     # Census API output; join is skipped if the file is missing
HIGH_POVERTY_CUTOFF = 0.20

# standard name -> column name in the SBA file (None = not in this file)
COLS = {"approval_date": "ApprovalDate", "approval_fy": "ApprovalFY", "asof": "AsOfDate",
        "gross_approval": "GrossApproval", "third_party": "ThirdPartyDollars", "sba_guaranteed": "SBAGuaranteedApproval",
        "term_months": "TermInMonths", "interest_rate": "InitialInterestRate", "fixed_var": "FixedorVariableInterestInd",
        "revolver": "RevolverStatus", "sold_secm": "SoldSecMrktInd", "naics": "NaicsCode",
        "business_type": "BusinessType", "business_age": "BusinessAge", "processing": "ProcessingMethod",
        "collateral": "CollateralInd", "county": "ProjectCounty", "state": "ProjectState", "zip": "BorrZip",
        "status": "LoanStatus", "chargeoff_date": "ChargeOffDate", "chargeoff_amt": "GrossChargeOffAmount",
        "jobs": "JobsSupported"}
PII = ["BorrName", "BorrStreet", "BorrCity", "BorrZip", "CDC_Name", "CDC_Street", "CDC_City", "CDC_Zip",
       "ThirdPartyLender_Name", "ThirdPartyLender_City", "BankName", "BankStreet", "BankCity", "BankZip"]
os.makedirs("out", exist_ok=True)

# ------------------------------------------------------------------ load + clean
def load():
    parts = [pd.read_excel(f) if f.endswith("xlsx") else pd.read_csv(f, low_memory=False, encoding="latin-1") for f in SBA_FILES]
    df = pd.concat(parts, ignore_index=True)
    print("raw rows:", len(df), "| raw columns:", len(df.columns))
    return df

def prep(df):
    f = {"raw_rows": len(df), "raw_columns": df.shape[1]}
    ren = {v: k for k, v in COLS.items() if v and v in df.columns}
    df = df.rename(columns=ren)
    for c in ["approval_date", "chargeoff_date", "asof"]:
        df[c] = pd.to_datetime(df[c], errors="coerce")
    asof = df["asof"].max()
    f["data_as_of"] = str(asof.date())
    df = df[df["approval_fy"] >= MIN_FY]; f["fy_ge_2010"] = len(df)
    st = df["status"].astype(str).str.upper().str.replace(" ", "").str.strip()
    # cancelled / never-funded / committed-only loans never had exposure; EXEMPT = funded and still active
    df = df[~st.isin(["CANCLD", "NOTFUNDED", "COMMIT", "CLOSED"])]; f["after_removing_cancelled_unfunded"] = len(df)
    # keep only approval cohorts whose full window has been observed by the as-of date
    cutoff = asof - pd.DateOffset(months=WINDOW_MONTHS)
    df = df[df["approval_date"] <= cutoff]; f["after_full_window_cohort"] = len(df)
    f["cohort_last_approval_date"] = str(df["approval_date"].max().date())
    df = df.drop_duplicates(); f["after_exact_duplicate_rows_removed"] = len(df)

    months = (df["chargeoff_date"] - df["approval_date"]).dt.days / 30.44
    df["default_window"] = ((months <= WINDOW_MONTHS) & df["chargeoff_date"].notna()).astype(int)
    df["ever_charged_off"] = df["chargeoff_date"].notna().astype(int)
    df["naics2"] = df["naics"].astype("Int64").astype(str).str.extract(r"^(\d{2})")[0]
    df["state"] = df["state"].astype(str).str.upper().str.strip()
    if "sba_guaranteed" in df and df["sba_guaranteed"].notna().any():
        df["guarantee_ratio"] = df["sba_guaranteed"] / df["gross_approval"]
    elif "third_party" in df:
        df["sba_share"] = df["gross_approval"] / (df["gross_approval"] + df["third_party"])   # 504: SBA debenture / total project financing
    df["loss_rate_if_default"] = np.where(df["default_window"] == 1, df["chargeoff_amt"] / df["gross_approval"], np.nan)
    f["final_rows"] = len(df); f["defaults_in_window"] = int(df["default_window"].sum())
    f["default_rate"] = round(df["default_window"].mean(), 4)
    json.dump(f, open("out/funnel.json", "w"), indent=2); print(json.dumps(f, indent=2))
    return df

# ------------------------------------------------------------------ optional ACS join
STATES = {"AL":"ALABAMA","AK":"ALASKA","AZ":"ARIZONA","AR":"ARKANSAS","CA":"CALIFORNIA","CO":"COLORADO","CT":"CONNECTICUT",
"DE":"DELAWARE","DC":"DISTRICT OF COLUMBIA","FL":"FLORIDA","GA":"GEORGIA","HI":"HAWAII","ID":"IDAHO","IL":"ILLINOIS","IN":"INDIANA",
"IA":"IOWA","KS":"KANSAS","KY":"KENTUCKY","LA":"LOUISIANA","ME":"MAINE","MD":"MARYLAND","MA":"MASSACHUSETTS","MI":"MICHIGAN",
"MN":"MINNESOTA","MS":"MISSISSIPPI","MO":"MISSOURI","MT":"MONTANA","NE":"NEBRASKA","NV":"NEVADA","NH":"NEW HAMPSHIRE","NJ":"NEW JERSEY",
"NM":"NEW MEXICO","NY":"NEW YORK","NC":"NORTH CAROLINA","ND":"NORTH DAKOTA","OH":"OHIO","OK":"OKLAHOMA","OR":"OREGON","PA":"PENNSYLVANIA",
"RI":"RHODE ISLAND","SC":"SOUTH CAROLINA","SD":"SOUTH DAKOTA","TN":"TENNESSEE","TX":"TEXAS","UT":"UTAH","VT":"VERMONT","VA":"VIRGINIA",
"WA":"WASHINGTON","WV":"WEST VIRGINIA","WI":"WISCONSIN","WY":"WYOMING"}

def norm_county(s):
    import unicodedata
    s = unicodedata.normalize("NFKD", str(s)).encode("ascii", "ignore").decode().upper()
    s = re.sub(r"\bSTE\.?(?=\s)", "SAINTE", s)
    s = re.sub(r"\bST\.?(?=\s)", "SAINT", s)
    s = re.sub(r"\b(COUNTY|PARISH|CITY AND BOROUGH|BOROUGH|CENSUS AREA|MUNICIPALITY)\b", "", s)
    return re.sub(r"[^A-Z]", "", s)   # letters only, so "DE KALB" = "DEKALB", "LA PORTE" = "LAPORTE"

def join_acs(df):
    if not os.path.exists(ACS_JSON):
        print("ACS JSON not found -> county join skipped"); return df
    raw = json.load(open(ACS_JSON)); acs = pd.DataFrame(raw[1:], columns=raw[0])
    acs["cn"], acs["sn"] = zip(*acs["NAME"].str.split(", ", n=1))
    acs["key"] = acs["cn"].map(norm_county) + "|" + acs["sn"].str.upper()
    acs["fips"] = acs["state"] + acs["county"]
    for c in ["B17001_001E", "B17001_002E", "B19013_001E", "B01003_001E"]:
        acs[c] = pd.to_numeric(acs[c], errors="coerce")
    acs["poverty_rate"] = acs["B17001_002E"] / acs["B17001_001E"]
    acs = acs.rename(columns={"B19013_001E": "median_income", "B01003_001E": "population"})
    acs["high_poverty"] = (acs["poverty_rate"] >= HIGH_POVERTY_CUTOFF).astype(int)
    acs = acs[["key", "fips", "poverty_rate", "median_income", "population", "high_poverty"]].drop_duplicates("key")
    df = df.copy(); df["key"] = df["county"].map(norm_county) + "|" + df["state"].map(STATES).fillna("")
    out = df.merge(acs, on="key", how="left")
    um = out[out["fips"].isna()].groupby(["county", "state"]).size().sort_values(ascending=False)
    print(f"ACS match rate: {out['fips'].notna().mean():.2%}; unmatched counties: {len(um)}")
    um.to_csv("out/unmatched_counties.csv", header=["loans"])
    return out

# ------------------------------------------------------------------ summaries + first findings
def summaries(df):
    num = [c for c in ["gross_approval", "third_party", "guarantee_ratio", "sba_share", "term_months", "interest_rate", "jobs",
                       "loss_rate_if_default", "poverty_rate", "median_income"] if c in df and df[c].notna().any()]
    t = pd.DataFrame({"n": df[num].count(), "missing": df[num].isna().sum(), "mean": df[num].mean(), "median": df[num].median(),
                      "sd": df[num].std(), "min": df[num].min(), "p99": df[num].quantile(.99), "max": df[num].max()})
    q1, q3 = df[num].quantile(.25), df[num].quantile(.75)
    t["outliers_IQR"] = ((df[num] < q1 - 1.5 * (q3 - q1)) | (df[num] > q3 + 1.5 * (q3 - q1))).sum()
    t.round(3).to_csv("out/summary_numeric.csv"); print(t.round(3).to_string())
    cat = [c for c in ["naics2", "business_type", "business_age", "processing", "collateral", "fixed_var", "revolver", "sold_secm", "state", "default_window"] + (["high_poverty"] if "high_poverty" in df else []) if c in df]
    rows = []
    for c in cat:
        vc = df[c].value_counts(dropna=False)
        rows += [{"variable": c, "level": k, "count": v, "pct": round(v / len(df) * 100, 2)} for k, v in vc.items()]
    pd.DataFrame(rows).to_csv("out/summary_categorical.csv", index=False)

    L = []
    base = df["default_window"].mean()
    L.append(f"Rows {len(df):,}; defaults within {WINDOW_MONTHS} months: {int(df['default_window'].sum()):,} ({base:.2%}). Imbalance ~1:{int(round((1-base)/base))}.")
    for c in ["term_months", "business_age", "collateral", "processing", "business_type", "fixed_var", "revolver", "sold_secm"]:
        if c in df:
            g = df.groupby(c)["default_window"].agg(["mean", "count"]); g = g[g["count"] >= 100]
            ct = pd.crosstab(df[c], df["default_window"]); ct = ct.loc[g.index]
            p = stats.chi2_contingency(ct)[1]
            L.append(f"\nDefault rate by {c} (groups >=100 loans), chi-square p={p:.2g}:\n{g.round(4).sort_values('mean', ascending=False).to_string()}")
    g = df.groupby("naics2")["default_window"].agg(["mean", "count"]); g = g[g["count"] >= 300].sort_values("mean", ascending=False)
    ct = pd.crosstab(df["naics2"], df["default_window"]).loc[g.index]
    L.append(f"\nDefault rate by 2-digit NAICS (>=300 loans), chi-square p={stats.chi2_contingency(ct)[1]:.2g}:\n{g.round(4).head(8).to_string()}\n...\n{g.round(4).tail(4).to_string()}")
    L.append("\nDefault rate by approval fiscal year:\n" + df.groupby("approval_fy")["default_window"].mean().round(4).to_string())
    d = df[df["default_window"] == 1]
    L.append(f"\nLoss severity among defaults: median charge-off = {d['loss_rate_if_default'].median():.1%} of approval, mean {d['loss_rate_if_default'].mean():.1%}")
    L.append(f"Jobs supported per $1M approved (median): {(df['jobs'] / df['gross_approval'] * 1e6).median():.2f}")
    cty = df.groupby(["state", "county"]).agg(loans=("gross_approval", "size"), dollars=("gross_approval", "sum"), jobs=("jobs", "sum"),
                                              default_rate=("default_window", "mean"))
    L.append(f"County-level segments: {len(cty):,}; median loans per county {cty['loans'].median():.0f}; counties with <20 loans: {(cty['loans'] < 20).mean():.0%}")
    cty.to_csv("out/county_level.csv")
    if "poverty_rate" in df and df["poverty_rate"].notna().any():
        g = df.groupby("high_poverty")["default_window"].agg(["mean", "count"])
        L.append(f"\nDefault rate by county poverty tier:\n{g.round(4).to_string()}")
        c2 = df.dropna(subset=["fips"]).groupby("fips").agg(d=("gross_approval", "sum"), pop=("population", "first"), pov=("poverty_rate", "first"))
        c2["pc"] = c2["d"] / c2["pop"]
        rho, p = stats.spearmanr(c2["pov"], c2["pc"], nan_policy="omit")
        L.append(f"Spearman(county poverty, loan dollars per capita) = {rho:.3f} (p={p:.2g})")
    open("out/findings.txt", "w").write("\n".join(L)); print("\n".join(L))

if __name__ == "__main__":
    raw = load()
    df = prep(raw)
    df = join_acs(df)
    keep_drop = [c for c in PII if c in df.columns] + ["zip"]            # drop identifiers (zip only after the join step)
    df.drop(columns=[c for c in keep_drop if c in df.columns]).to_csv(f"out/sba{PROGRAM_LABEL}_clean.csv", index=False)
    summaries(df)
