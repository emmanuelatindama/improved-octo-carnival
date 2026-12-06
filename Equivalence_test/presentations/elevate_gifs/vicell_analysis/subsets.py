"""Resource-saving check: for the tests where the memo (3*SD_XR) and Method A agree,
would structured subsets of the measurements have reached the same verdict?

Designs are real resource choices (one operator/vessel, one sample per unit, one
instrument per technology, ...). Every pick of a design is evaluated (e.g. each of the
3x2 instrument pairs), with the margin re-estimated from the subset's own XR data.
"""
import sys, itertools, json
import numpy as np, pandas as pd
from scipy import stats
sys.path.insert(0, r"Z:\Initiatives\2026\Equivalence_test\application")
from ecr_engine import run_test, eac_A, compute_diagnostics, DataSummary

N_SIM = 3000
f = r"Z:\Projects by Product\Belatacept\2026\26-0084 Bela BLU and XR Vicell tech transfer\Data\Vicell Blu Data for Stats.xlsx"
df = pd.read_excel(f, sheet_name="Finalised Settings (2)")
df.columns = ["Passage", "Process", "Flask", "Vessel", "Day", "Sample", "Operator", "Inst", "InstID", "CellType", "VCD", "Viab"]
df = df[df.Inst.isin(["XR", "Blu"])].copy()
df["Rep"] = df.Operator.astype(str) + "/" + df.Vessel.astype(str)   # operator-or-vessel replicate within instrument

# agreeing tests (memo verdict == Method A verdict)
TESTS = [
    ("VCD", "P3-P6 (Day0) Inoc expansion", [3, 4, 5, 6], 0),
    ("VCD", "P3-P5 (Day3) Inoc expansion", [3, 4, 5], 3),
    ("VCD", "P6 (Day3) Inoc expansion", [6], 3),
    ("VCD", "P8 (Day4) n-2", [8], 4),
    ("VCD", "P10 (Day0) Production", [10], 0),
    ("VCD", "P10 (Day6) Production", [10], 6),
    ("Viab", "P3-P6 (Day3) Inoc expansion", [3, 4, 5, 6], 3),
    ("Viab", "P9 (Day3) n-1", [9], 3),
    ("Viab", "P8 (Day4) n-2", [8], 4),
]


def verdicts(pre, post):
    """Return dict with Method A and memo (3SD) verdicts + zones on this subset."""
    out = {}
    if len(pre) < 2 or len(post) < 2:
        return None
    sd = pre.std(ddof=1)
    for key, eac in (("A", eac_A(sd, 1.43)), ("memo", 3 * sd)):
        r = run_test(pre, post, eac, key)
        out[key] = ("PASS" if r.tost_pass else "FAIL", r.zone)
    return out


def designs(sub):
    """Yield (design name, list of (pick label, xr_mask, blu_mask))."""
    xr, blu = sub[sub.Inst == "XR"], sub[sub.Inst == "Blu"]
    reps = sorted(sub.Rep.unique()); samples = sorted(sub.Sample.unique())
    xi, bi = sorted(xr.InstID.unique()), sorted(blu.InstID.unique())
    passages = sorted(sub.Passage.unique())
    D = []
    if len(passages) > 1:
        D.append(("single passage (full design within it)",
                  [(f"P{p}", sub.Passage == p) for p in passages]))
    D.append(("two of three samples per unit",
              [(f"samples {a},{b}", sub.Sample.isin([a, b])) for a, b in itertools.combinations(samples, 2)]))
    D.append(("one operator/vessel replicate",
              [(f"rep {r}", sub.Rep == r) for r in reps]))
    D.append(("one sample per unit",
              [(f"sample {s}", sub.Sample == s) for s in samples]))
    D.append(("one XR instrument + one Blu instrument",
              [(f"XR{i}+Blu{j}", sub.InstID.isin([i, j])) for i in xi for j in bi]))
    D.append(("one instrument each, one replicate",
              [(f"XR{i}+Blu{j}, rep {r}", sub.InstID.isin([i, j]) & (sub.Rep == r)) for i in xi for j in bi for r in reps]))
    D.append(("one instrument each, one sample per unit",
              [(f"XR{i}+Blu{j}, sample {s}", sub.InstID.isin([i, j]) & (sub.Sample == s)) for i in xi for j in bi for s in samples]))
    return D


def power_n(sd_pre, sd_post, eac, target=0.8, ratio=1.0):
    """Smallest n_pre (n_post = ceil(ratio*n_pre)) with TOST power >= target at delta=0 (two-sample, unequal sd)."""
    for n1 in range(3, 200):
        n2 = int(np.ceil(ratio * n1))
        dfree = n1 + n2 - 2
        se = np.sqrt(sd_pre**2 / n1 + sd_post**2 / n2)
        t_e = stats.t.ppf(0.95, dfree); ncp = eac / se
        pw = min(stats.nct.cdf(-t_e, dfree, -ncp), 1 - stats.nct.cdf(t_e, dfree, ncp))
        if pw >= target:
            return n1, n2, pw
    return None


rows = []
for attr, label, ps, day in TESTS:
    sub = df[df.Passage.isin(ps) & (df.Day == day)].dropna(subset=[attr])
    pre_f = sub[sub.Inst == "XR"][attr].to_numpy(float); post_f = sub[sub.Inst == "Blu"][attr].to_numpy(float)
    full = verdicts(pre_f, post_f)
    sd_pre, sd_post = pre_f.std(ddof=1), post_f.std(ddof=1)
    eacA_full = eac_A(sd_pre, 1.43)
    pn = power_n(sd_pre, sd_post, eacA_full, 0.8, ratio=2 / 3)
    pn_eq = power_n(sd_pre, sd_post, eacA_full, 0.8, ratio=1.0)
    print(f"\n##### {attr} {label}: n={len(pre_f)}/{len(post_f)}  sd XR {sd_pre:.4f} Blu {sd_post:.4f}  full verdict A {full['A']} memo {full['memo']}")
    print(f"   planning: Method A margin {eacA_full:.4f} ({1.43:.2f} sd); 80% power at delta=0 needs n_XR/n_Blu = {pn[0]}/{pn[1]} (2:3 ratio) or {pn_eq[0]}/{pn_eq[1]} (equal)")
    base = dict(attr=attr, test=label, n_full=f"{len(pre_f)}/{len(post_f)}", full_A=full["A"][0], full_A_zone=full["A"][1],
                full_memo=full["memo"][0], plan_n=f"{pn[0]}/{pn[1]}", plan_n_eq=f"{pn_eq[0]}/{pn_eq[1]}")
    for dname, picks in designs(sub):
        agreeA = agreeM = 0; nx = []; nb = []; zonesA = []
        for plabel, mask in picks:
            s = sub[mask]
            pre = s[s.Inst == "XR"][attr].to_numpy(float); post = s[s.Inst == "Blu"][attr].to_numpy(float)
            v = verdicts(pre, post)
            if v is None:
                continue
            nx.append(len(pre)); nb.append(len(post))
            agreeA += v["A"][0] == full["A"][0]; agreeM += v["memo"][0] == full["memo"][0]; zonesA.append(v["A"][1])
        k = len(nx)
        # calibration of this design at the full-data fingerprint
        summ = DataSummary(mu_pre=pre_f.mean(), sigma_pre=sd_pre, n_pre=int(round(np.mean(nx))),
                           mu_post=post_f.mean(), sigma_post=sd_post, n_post=int(round(np.mean(nb))))
        diag = compute_diagnostics(eac_A(sd_pre, 1.43), summ, n_sim=N_SIM)
        nmeas = int(round(np.mean(nx) + np.mean(nb)))
        rec = dict(base, design=dname, picks=k, n_sub=f"{int(np.mean(nx))}/{int(np.mean(nb))}", meas=nmeas,
                   saving=1 - nmeas / (len(pre_f) + len(post_f)),
                   agree_A=f"{agreeA}/{k}", agree_memo=f"{agreeM}/{k}",
                   zonesA="".join(sorted(set(zonesA))), iECR_A=diag["iECR"], maxGZR_A=diag["max_GZR"], maxPR_A=diag["max_PR"])
        rows.append(rec)
        print(f"   {dname:45s} picks {k:2d}  n {rec['n_sub']:>6s} ({nmeas:2d} meas, -{rec['saving']:.0%})  same verdict: A {rec['agree_A']:>6s}  memo {rec['agree_memo']:>6s}  A-zones {rec['zonesA']}  iECR_A {diag['iECR']:.3f} GZR {diag['max_GZR']:.3f} PR {diag['max_PR']:.3f}")

pd.DataFrame(rows).to_csv("subsets.csv", index=False)
