"""15_e3_summary.py -- per-deposit and overall summary of the E3 reproduction (step 1 and step 2).

Reads analysis/out/e3_compare.csv, analysis/out/e3_status.csv and analysis/e3/causes.csv (reviewed cause labels). Writes analysis/out/e3_summary.csv
(one row per included deposit) and prints the overall tallies, the anchor and random sets separately.
Deposit class (step 1): 'reproduced' if every estimated target is exact/close/exact_point;
'mostly' if >= 80%; otherwise 'not reproduced'.
"""
import pandas as pd

c = pd.read_csv("analysis/out/e3_compare.csv")
# cause labels: the reviewed table analysis/e3/causes.csv (frozen from the v4.2 run), not the scripts' own cause_guess
cz = pd.read_csv("analysis/e3/causes.csv")
c = c.drop(columns=["cause_guess"], errors="ignore").merge(cz.rename(columns={"cause": "cause_guess"}), on=["target_id", "step"], how="left")
c["cause_category"] = c["category"].fillna("")
s = pd.read_csv("analysis/out/e3_status.csv")
ok = {"exact", "close", "exact_point"}
rows = []
for (rk, st), g in c.groupby(["rank", "step"]):
    est = g[g["class"] != "not_estimated"]
    rows.append({"rank": rk, "step": st, "n_targets": len(g), "n_estimated": len(est),
                 "exact": (est["class"].isin(["exact", "exact_point"])).sum(),
                 "close": (est["class"] == "close").sum(),
                 "discrepant": est["class"].isin(["discrepant", "discrepant_point"]).sum(),
                 "share_ok": round(est["class"].isin(ok).mean(), 3) if len(est) else float("nan"),
                 "share_ok_strict": round(est["class_strict"].isin(ok).mean(), 3) if len(est) else float("nan"),
                 "cause_categories": ";".join(sorted({k for v in g.loc[g["class"].isin(["discrepant", "discrepant_point", "not_estimated"]), "cause_category"] for k in str(v).split(";") if k})),
                 "causes": "; ".join(sorted(set(g.loc[g["class"].isin(["discrepant", "discrepant_point", "not_estimated"]),
                                                      "cause_guess"].dropna().astype(str))))})
d = pd.DataFrame(rows).merge(s[["rank", "set", "tables", "article_ref"]], on="rank", how="left")
d["deposit_class"] = pd.cut(d.share_ok.fillna(0), [-1, 0.7999, 0.9999, 1], labels=["not reproduced", "mostly", "reproduced"])
d.to_csv("analysis/out/e3_summary.csv", index=False)
s1 = d[d.step == 1]
for name, g in [("anchor", s1[s1.set == "anchor"]), ("random", s1[s1.set == "random"])]:
    print(f"{name}: {len(g)} deposits; deposit class {g.deposit_class.value_counts().to_dict()}; "
          f"targets {g.n_targets.sum()}, estimated {g.n_estimated.sum()}, exact {g.exact.sum()}, close {g.close.sum()}, "
          f"discrepant {g.discrepant.sum()}")
st = c[c.step == 1]
print("step-1 targets by class:", st["class"].value_counts().to_dict())
print("step-1 strict:", st["class_strict"].value_counts().to_dict())
print("step-1 causes of discrepant/not estimated:",
      st[~st["class"].isin(ok)].cause_guess.value_counts(dropna=False).to_dict())
print(s1[s1.deposit_class != "reproduced"][["rank", "tables", "share_ok", "causes"]].to_string(index=False))
