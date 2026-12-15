"""14_e3_compare.py -- classify reproduced E3 estimates against the published targets (plan/prespec_E3.md).

Reads analysis/private/e3/targets_final.csv (published values) and analysis/out/e3_results/rank_NNN.csv
(target_id, step, estimate, se, ...). Published se: printed se; else from the interval
(width / (2 z), z from ci_level, default 95%); else blank.
Classes per estimate (step 1 and step 2 separately):
  exact      |diff| <= rounding (0.5 * 10^-decimals) and se ratio in [0.95, 1.05]
  close      |diff| <= 0.25 published se and se ratio in [0.8, 1.25]
  discrepant otherwise
The se-ratio bands are widened by the rounding of the printed se (half a unit in its last digit, or for
an interval-derived se the bounds' rounding over z): pass if lo*(se_pub - r) <= se <= hi*(se_pub + r).
'class_strict' applies the bands with no rounding allowance (the rule as first written).
Rows without published uncertainty: 'exact_point' if |diff| <= rounding, else 'discrepant_point'
(reported separately; see change log). Writes analysis/out/e3_compare.csv (ids and numbers only).
"""
import glob
import numpy as np
import pandas as pd
from statistics import NormalDist

t = pd.read_csv("analysis/private/e3/targets_final.csv", dtype=str, keep_default_na=False)
num = lambda s: pd.to_numeric(s.str.replace("−", "-").str.strip(), errors="coerce")
t["pub_est"], t["pub_se"] = num(t.estimate), num(t.se)
lev = num(t.ci_level).fillna(95)
lev = np.where(lev > 1, lev / 100, lev)
z = np.array([NormalDist().inv_cdf(0.5 + l / 2) for l in lev])
t["pub_se"] = t.pub_se.fillna((num(t.ci_high) - num(t.ci_low)) / (2 * z))
# rounding of the published se: half a unit in its last printed digit; for interval-derived se, the
# bounds' rounding divided by z; for t-derived se, left at 0 (strict)
dp = lambda col: t[col].str.extract(r"\.(\d+)")[0].str.len().fillna(0).astype(float)
t["se_round"] = np.where(num(t.se).notna(), 0.5 * 10.0 ** (-dp("se")),
                         np.where(num(t.ci_low).notna(), 0.5 * 10.0 ** (-dp("ci_low")) / z, 0.0))
tstat = pd.to_numeric(t.sample_notes.str.extract(r"\bt\s*=\s*(-?[\d.]+)")[0], errors="coerce")
t["pub_se"] = t.pub_se.fillna((t.pub_est / tstat).abs())
dec = pd.to_numeric(t.decimals, errors="coerce")
dec = dec.fillna(t.estimate.str.extract(r"\.(\d+)")[0].str.len()).fillna(0)
t["round"] = 0.5 * 10.0 ** (-dec)
res = pd.concat([pd.read_csv(f) for f in sorted(glob.glob("analysis/out/e3_results/rank_*.csv"))], ignore_index=True)
d = res.merge(t[["target_id", "pub_est", "pub_se", "round", "se_round"]], on="target_id", how="left", validate="m:1")
d["diff"] = d.estimate - d.pub_est
d["se_ratio"] = d.se / d.pub_se
ad = d["diff"].abs()


def cls(r, rounding_aware=True):
    if pd.isna(r.estimate) or pd.isna(r.pub_est):
        return "not_estimated"
    if pd.isna(r.pub_se):
        return "exact_point" if abs(r["diff"]) <= r["round"] + 1e-12 else "discrepant_point"
    sr = r.se_round if rounding_aware else 0.0
    ok = lambda lo, hi: pd.notna(r.se) and lo * (r.pub_se - sr) <= r.se <= hi * (r.pub_se + sr)
    if abs(r["diff"]) <= r["round"] + 1e-12 and ok(0.95, 1.05):
        return "exact"
    if abs(r["diff"]) <= 0.25 * r.pub_se and ok(0.8, 1.25):
        return "close"
    return "discrepant"


d["class"] = d.apply(cls, axis=1)
d["class_strict"] = d.apply(lambda r: cls(r, rounding_aware=False), axis=1)
d["rank"] = d.target_id.str[:3].astype(int)
d.to_csv("analysis/out/e3_compare.csv", index=False)
print(d.groupby(["step", "class"]).size().unstack(fill_value=0).to_string())
print(d.groupby(["rank", "step"])["class"].agg(lambda s: s.value_counts().to_dict()).to_string())
