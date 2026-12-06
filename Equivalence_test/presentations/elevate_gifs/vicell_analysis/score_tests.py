"""Score every TOST reported in memo 26-0084 draft 3: memo margin (3*SD_XR) vs methods A/B/C.
Uses the app engine (application/ecr_engine.py, real_data_comparison.py) unchanged.
"""
import sys, json
import numpy as np, pandas as pd
sys.path.insert(0, r"Z:\Initiatives\2026\Equivalence_test\application")
from real_data_comparison import compare_all_margins
from ecr_engine import auto_select_method, DataSummary

N_SIM = int(sys.argv[1]) if len(sys.argv) > 1 else 2000

f = r"Z:\Projects by Product\Belatacept\2026\26-0084 Bela BLU and XR Vicell tech transfer\Data\Vicell Blu Data for Stats.xlsx"
df = pd.read_excel(f, sheet_name="Finalised Settings (2)")
df.columns = ["Passage", "Process", "Flask", "Vessel", "Day", "Sample", "Operator", "Inst", "InstID", "CellType", "VCD", "Viab"]
df = df[df.Inst.isin(["XR", "Blu"])]

# (label, attribute, passages, day, justification)  -- exactly the memo's 13 VCD + 4 viability tests
TESTS = [
    ("P3-P6 (Day0) Inoc expansion", "VCD", [3, 4, 5, 6], 0),
    ("P7 (Day0) n-3", "VCD", [7], 0),
    ("P8 (Day0) n-2", "VCD", [8], 0),
    ("P9 (Day0) n-1", "VCD", [9], 0),
    ("P3-P5 (Day3) Inoc expansion", "VCD", [3, 4, 5], 3),
    ("P6 (Day3) Inoc expansion", "VCD", [6], 3),
    ("P7 (Day4) n-3", "VCD", [7], 4),
    ("P8 (Day4) n-2", "VCD", [8], 4),
    ("P9 (Day3) n-1", "VCD", [9], 3),
    ("P10 (Day0) Production", "VCD", [10], 0),
    ("P10 (Day4) Production", "VCD", [10], 4),
    ("P10 (Day5) Production", "VCD", [10], 5),
    ("P10 (Day6) Production", "VCD", [10], 6),
    ("P3-P6 (Day3) Inoc expansion", "Viab", [3, 4, 5, 6], 3),
    ("P7 (Day4) n-3", "Viab", [7], 4),
    ("P8 (Day4) n-2", "Viab", [8], 4),
    ("P9 (Day3) n-1", "Viab", [9], 3),
]

out_rows = []
store = {}
for label, attr, passages, day in TESTS:
    sub = df[df.Passage.isin(passages) & (df.Day == day)]
    pre = sub[sub.Inst == "XR"][attr].dropna().to_numpy(float)    # XR = incumbent = pre
    post = sub[sub.Inst == "Blu"][attr].dropna().to_numpy(float)  # Blu = new = post
    memo_eac = 3 * pre.std(ddof=1)
    res = compare_all_margins(pre, post, [memo_eac], sample_name=label, methods=("A", "B", "C"), n_sim=N_SIM)
    s = res["summary"]
    flow_pick, _ = auto_select_method(s)
    rows = {e["key"]: e["row"] for e in res["rows"]}
    best = res["best_method_key"]
    rec = {
        "test": f"{attr} {label}", "attr": attr, "label": label,
        "n_XR": s.n_pre, "n_Blu": s.n_post, "mean_XR": s.mu_pre, "mean_Blu": s.mu_post,
        "sd_XR": s.sigma_pre, "sd_Blu": s.sigma_post, "diff": s.mean_diff,
        "obs_shift_sigma": res["observed_shift_std"], "best": best, "flow_pick": flow_pick,
    }
    for k, r in rows.items():
        kk = "memo" if k == "Expert1" else k
        rec[f"{kk}_eac"] = r.eac; rec[f"{kk}_eac_sig"] = r.eac_sigma
        rec[f"{kk}_tost"] = "PASS" if r.tost_pass else "FAIL"
        rec[f"{kk}_zone"] = r.zone; rec[f"{kk}_tostp"] = r.tost_pvalue; rec[f"{kk}_dp"] = r.dtest_pvalue
        rec[f"{kk}_iecr"] = r.iecr; rec[f"{kk}_gzr"] = r.max_gzr; rec[f"{kk}_pr"] = r.max_pr; rec[f"{kk}_minecr"] = r.min_ecr
        rec[f"{kk}_power"] = r.tost_power_at_zero
    out_rows.append(rec)
    store[rec["test"]] = {k: rows[k].__dict__ for k in rows}

T = pd.DataFrame(out_rows)
T.to_csv("scores.csv", index=False)
json.dump(store, open("scores.json", "w"), indent=1, default=float)

pd.set_option("display.width", 250)
print(f"n_sim = {N_SIM}\n")
cols = ["test", "n_XR", "n_Blu", "sd_XR", "sd_Blu", "diff", "obs_shift_sigma",
        "memo_eac", "memo_tost", "memo_zone", "memo_iecr", "memo_gzr", "memo_pr",
        "best", "flow_pick"]
print(T[cols].round(3).to_string(index=False))
print()
for m in "ABC":
    cols = ["test", f"{m}_eac", f"{m}_eac_sig", f"{m}_tost", f"{m}_zone", f"{m}_tostp", f"{m}_iecr", f"{m}_gzr", f"{m}_pr"]
    print(f"--- Method {m} ---")
    print(T[cols].round(3).to_string(index=False))
    print()
print("--- Discrepancies (memo verdict differs from best-method verdict or from Method A verdict) ---")
for _, r in T.iterrows():
    b = r["best"]
    flags = []
    if r["memo_tost"] != r[f"{b}_tost"]:
        flags.append(f"best={b}:{r[f'{b}_tost']}")
    if r["memo_tost"] != r["A_tost"]:
        flags.append(f"A:{r['A_tost']}")
    if flags:
        print(f"{r['test']:42s} memo {r['memo_tost']} ({r['memo_zone']})  vs  {', '.join(flags)}   d-test p={r['memo_dp']:.4f}")
