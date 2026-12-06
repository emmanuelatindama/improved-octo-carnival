"""Constrained resource-saving search (v2).
Constraints: keep all operator/vessel replicates; n_XR <= 16 and n_Blu <= 16; TOST power >= 0.80 at
delta=0 (Method A margin, full-data SDs); every pick of the design reproduces the full-study Method A verdict.
Designs vary: passages kept (pooled tests), XR instruments kept, Blu instruments kept, samples per unit kept.
"""
import sys, itertools
import numpy as np, pandas as pd
from scipy import stats
sys.path.insert(0, r"Z:\Initiatives\2026\Equivalence_test\application")
from ecr_engine import run_test, eac_A, compute_diagnostics, DataSummary

N_SIM = 4000
NMAX = 16
f = r"Z:\Projects by Product\Belatacept\2026\26-0084 Bela BLU and XR Vicell tech transfer\Data\Vicell Blu Data for Stats.xlsx"
df = pd.read_excel(f, sheet_name="Finalised Settings (2)")
df.columns = ["Passage", "Process", "Flask", "Vessel", "Day", "Sample", "Operator", "Inst", "InstID", "CellType", "VCD", "Viab"]
df = df[df.Inst.isin(["XR", "Blu"])].copy()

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


def tost_power(sd_pre, sd_post, n1, n2, eac):
    dfree = n1 + n2 - 2
    se = np.sqrt(sd_pre**2 / n1 + sd_post**2 / n2)
    t_e = stats.t.ppf(0.95, dfree); ncp = eac / se
    return float(min(stats.nct.cdf(-t_e, dfree, -ncp), 1 - stats.nct.cdf(t_e, dfree, ncp)))


def verdict(pre, post, lam=1.43):
    r = run_test(pre, post, eac_A(pre.std(ddof=1), lam), "A")
    return ("PASS" if r.tost_pass else "FAIL"), r.zone


def verdict_memo(pre, post):
    r = run_test(pre, post, 3 * pre.std(ddof=1), "memo")
    return "PASS" if r.tost_pass else "FAIL"


all_rows = []
for attr, label, ps, day in TESTS:
    sub = df[df.Passage.isin(ps) & (df.Day == day)].dropna(subset=[attr])
    pre_f = sub[sub.Inst == "XR"][attr].to_numpy(float); post_f = sub[sub.Inst == "Blu"][attr].to_numpy(float)
    n1f, n2f = len(pre_f), len(post_f)
    sd1, sd2 = pre_f.std(ddof=1), post_f.std(ddof=1)
    eacA = eac_A(sd1, 1.43)
    fullv = verdict(pre_f, post_f)
    full_diag = compute_diagnostics(eacA, DataSummary(pre_f.mean(), sd1, n1f, post_f.mean(), sd2, n2f), n_sim=N_SIM)
    print(f"\n##### {attr} {label}: full n {n1f}/{n2f}, verdict A {fullv}, iECR_A(full) {full_diag['iECR']:.3f} "
          f"GZR {full_diag['max_GZR']:.3f} PR {full_diag['max_PR']:.3f}, power(full) {tost_power(sd1, sd2, n1f, n2f, eacA):.3f}")
    xi = sorted(sub[sub.Inst == "XR"].InstID.unique()); bi = sorted(sub[sub.Inst == "Blu"].InstID.unique())
    samples = sorted(sub.Sample.unique())
    cands = []
    for k in range(1, len(ps) + 1):
        for i in range(1, len(xi) + 1):
            for j in range(1, len(bi) + 1):
                for s in range(1, len(samples) + 1):
                    if (k, i, j, s) == (len(ps), len(xi), len(bi), len(samples)):
                        continue
                    picks = []
                    for pc in itertools.combinations(ps, k):
                        for ic in itertools.combinations(xi, i):
                            for jc in itertools.combinations(bi, j):
                                for sc in itertools.combinations(samples, s):
                                    m = sub.Passage.isin(pc) & sub.Sample.isin(sc) & (
                                        ((sub.Inst == "XR") & sub.InstID.isin(ic)) | ((sub.Inst == "Blu") & sub.InstID.isin(jc)))
                                    picks.append(sub[m])
                    ns = np.array([[len(p[p.Inst == "XR"]), len(p[p.Inst == "Blu"])] for p in picks])
                    if ns[:, 0].max() > NMAX or ns[:, 1].max() > NMAX or ns.min() < 3:
                        continue
                    n1, n2 = int(ns[:, 0].min()), int(ns[:, 1].min())
                    pw = tost_power(sd1, sd2, n1, n2, eacA)
                    if pw < 0.80:
                        continue
                    vs = [verdict(p[p.Inst == "XR"][attr].to_numpy(float), p[p.Inst == "Blu"][attr].to_numpy(float)) for p in picks]
                    vm = [verdict_memo(p[p.Inst == "XR"][attr].to_numpy(float), p[p.Inst == "Blu"][attr].to_numpy(float)) for p in picks]
                    agree = sum(v[0] == fullv[0] for v in vs)
                    agree_m = sum(v == "PASS" if fullv[0] == "PASS" else v == "FAIL" for v in vm)
                    cands.append(dict(k=k, i=i, j=j, s=s, picks=len(picks), n1=n1, n2=n2, n1m=ns[:, 0].mean(), n2m=ns[:, 1].mean(),
                                      meas=int(ns.sum(1).mean().round()), power=pw, agree=agree, agree_m=agree_m,
                                      zones="".join(sorted({v[1] for v in vs}))))
    good = [c for c in cands if c["agree"] == c["picks"]]
    good.sort(key=lambda c: (c["meas"], -c["power"]))
    print(f"   designs within constraints: {len(cands)}; all-picks-agree: {len(good)}")
    for c in good[:4]:
        summ = DataSummary(pre_f.mean(), sd1, int(round(c["n1m"])), post_f.mean(), sd2, int(round(c["n2m"])))
        d = compute_diagnostics(eacA, summ, n_sim=N_SIM)
        desc = (f"{c['k']}/{len(ps)} passages, " if len(ps) > 1 else "") + f"{c['i']}/{len(xi)} XR inst, {c['j']}/{len(bi)} Blu inst, {c['s']}/3 samples"
        row = dict(attr=attr, test=label, design=desc, picks=c["picks"], n_full=f"{n1f}/{n2f}", n_new=f"{c['n1']}/{c['n2']}",
                   meas_full=n1f + n2f, meas_new=c["meas"], saved=1 - c["meas"] / (n1f + n2f), power=c["power"],
                   verdict=fullv[0], zones=c["zones"], agree_memo=f"{c['agree_m']}/{c['picks']}",
                   iecr_full=full_diag["iECR"], iecr_new=d["iECR"], iecr_cost=full_diag["iECR"] - d["iECR"],
                   gzr_new=d["max_GZR"], pr_new=d["max_PR"])
        all_rows.append(row)
        print(f"   {desc:58s} picks {c['picks']:3d} n {row['n_new']:>5s} meas {c['meas']:3d} (-{row['saved']:.0%}) power {c['power']:.2f} "
              f"zones {c['zones']:6s} memo-agree {row['agree_memo']:>7s} iECR {d['iECR']:.3f} (cost {row['iecr_cost']:+.3f}) GZR {d['max_GZR']:.3f} PR {d['max_PR']:.3f}")
    # also the near-misses for context
    near = sorted([c for c in cands if c["agree"] < c["picks"]], key=lambda c: c["meas"])[:3]
    for c in near:
        print(f"      (not all picks agree) k{c['k']} i{c['i']} j{c['j']} s{c['s']}: n {c['n1']}/{c['n2']} agree {c['agree']}/{c['picks']} power {c['power']:.2f} zones {c['zones']}")

pd.DataFrame(all_rows).to_csv("subsets2.csv", index=False)
