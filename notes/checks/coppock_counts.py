"""Item 7: compare IRW counts with Coppock, Blyth, Aviña & Sevi's cleaned data, paper by paper.

Metadata only. Coppock side: papers.csv / studies.csv of their IRW contribution archive
(2026-11-16); IRW side: results/descriptives/table_level.csv (irw_meta v95_0).
Usage: python3 notes/checks/coppock_counts.py <dir of the Coppock archive>
Writes results/descriptives/coppock_counts.csv.
"""
import csv, sys, statistics
from pathlib import Path
arch = Path(sys.argv[1]); here = Path(__file__).resolve().parents[2]
papers = [r for r in csv.DictReader(open(arch / "papers.csv")) if r["irw_class"] == "in_irw"]
studies = list(csv.DictReader(open(arch / "studies.csv")))
irw = {r["table"]: r for r in csv.DictReader(open(here / "results/descriptives/table_level.csv"))}
out = []
for p in papers:
    st = [s for s in studies if s["paper_id"] == p["paper_id"]]
    tabs = [t.strip() for t in p["irw_tables"].split(";") if t.strip()]
    have = [t for t in tabs if t in irw]
    c_resp = sum(int(s["n_respondents"]) for s in st); c_tasks = sum(int(s["n_tasks"]) for s in st)
    i_resp = sum(int(irw[t]["n_respondents"]) for t in have)
    i_tasks = sum(round(int(irw[t]["n_rows"]) / int(irw[t]["n_profiles"])) for t in have)
    out.append(dict(paper_id=p["paper_id"], n_studies=len(st), n_tables=len(tabs), n_tables_in_v95=len(have),
                    coppock_resp=c_resp, irw_resp=i_resp, coppock_tasks=c_tasks, irw_tasks=i_tasks,
                    resp_ratio=round(i_resp / c_resp, 3) if c_resp else "", tasks_ratio=round(i_tasks / c_tasks, 3) if c_tasks else "",
                    tables=";".join(tabs)))
f = here / "results/descriptives/coppock_counts.csv"
with open(f, "w", newline="") as fh:
    w = csv.DictWriter(fh, out[0].keys()); w.writeheader(); w.writerows(out)
one = [r for r in out if r["n_studies"] == 1 and r["n_tables_in_v95"] == 1]
def summ(rows, k):
    v = [r[k] for r in rows if r[k] != ""]
    return dict(n=len(v), median=statistics.median(v), within2=sum(abs(x - 1) <= .02 for x in v),
                above=sum(x > 1.02 for x in v), below=sum(x < .98 for x in v))
print("papers", len(out), "| all IRW tables found in v95:", sum(r["n_tables"] == r["n_tables_in_v95"] for r in out))
print("one study <-> one table:", len(one))
for k in ("resp_ratio", "tasks_ratio"):
    print(" all papers", k, summ([r for r in out if r["n_tables_in_v95"]], k))
    print(" 1:1       ", k, summ(one, k))
