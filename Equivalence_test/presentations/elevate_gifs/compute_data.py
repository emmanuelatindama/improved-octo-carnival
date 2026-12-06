"""Data for the GIFs: baseline OC curves (4 methods) and subset tuning curves."""
import sys, json, time
import numpy as np
from itertools import product
sys.path.insert(0, r"Z:\Initiatives\2026\Equivalence_test\HA")
from verify_core import all_eacs, scenario_params, ecr_profile

t0 = time.time()
out = {}
# --- baseline: m=50, S=5, n_pre=n_post=20, sd ratio 1, kappa 0.05, default tuning
m, S, k, n1, n2 = 50.0, 5.0, 0.05, 20, 20
mu, USL, LSL, d_pre, Ppk = scenario_params(m, S, k)
eacs = all_eacs(m, S, k, n1)
r = ecr_profile(eacs, mu, 1.0, 1.0, n1, n2, n_sim=20000, n_shift=41, seed=7)
# need GZR/PR arrays too -> recompute with raw zones
from verify_core import draw_stats, zones
shifts = np.linspace(0, 4, 41)
curves = {M: {"ECR": [], "GZR": [], "PR": []} for M in eacs}
for i, d in enumerate(shifts):
    rng = np.random.default_rng([7, i])
    dh, se, df = draw_stats(d, 1.0, 1.0, n1, n2, 20000, rng)
    for M, e in eacs.items():
        a, g, p = zones(e, dh, se, df)
        curves[M]["ECR"].append(a); curves[M]["GZR"].append(g); curves[M]["PR"].append(p)
out["baseline"] = dict(shifts=shifts.tolist(), eacs=eacs, curves=curves,
                       iECR={M: r[M]["iECR"] for M in eacs}, mu=mu, USL=USL, LSL=LSL,
                       d_pre=d_pre, Ppk=Ppk)
print("baseline iECR", {M: round(r[M]["iECR"], 3) for M in eacs}, "eacs", eacs, flush=True)

# --- tuning subset (paper Sec. tuning): 162 scenarios, notebook budget
SUBSET = []
for n1, rr, mm, SS in product([8, 20, 30], [1/3, 1/2, 1.0, 2.0],
                              [5, 10, 15, 25, 35, 50], [2.5, 5.0, 10.0]):
    n2 = int(round(rr * n1))
    if 4 <= n2 <= 30:
        SUBSET.append((mm, SS, n1, n2))
FINE = {'A': ('lam', np.linspace(1.0, 2.0, 15)), 'B': ('lam_pct', np.linspace(0.01, 0.05, 15)),
        'C': ('ES', np.linspace(0.5, 1.5, 15)), 'D': ('rho', np.linspace(0.6, 1.0, 15))}
tun = {}
for M, (pname, vals) in FINE.items():
    ys = []
    for v in vals:
        acc = []
        for j, (mm, SS, a1, a2) in enumerate(SUBSET):
            mu_, *_ = scenario_params(mm, SS, 0.05)
            kw = dict(lam=1.5, lam_pct=0.05, ES=1.5, rho=0.8); kw[pname] = float(v)
            e = all_eacs(mm, SS, 0.05, a1, **kw)
            res = ecr_profile({M: e[M]}, mu_, 1.0, 1.0, a1, a2, n_sim=1000, n_shift=8, seed=500 + j * 97)
            acc.append(res[M]["iECR"])
        ys.append(float(np.mean(acc)))
    tun[M] = dict(param=pname, x=vals.tolist(), y=ys)
    i = int(np.argmax(ys)); print(M, pname, "theta*", round(vals[i], 3), "peak", round(ys[i], 3), f"{time.time()-t0:.0f}s", flush=True)
out["tuning"] = tun
json.dump(out, open("data.json", "w"), indent=1)
print("done", time.time() - t0)
