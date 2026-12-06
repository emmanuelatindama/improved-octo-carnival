"""Numerics for the closed-form ECR paper.

Everything the paper quotes is produced here: the closed-form iECR identity, the
maximiser Delta*, the chi-square CDF expression for the objective N(Delta), the
four EAC methods' grid-optimal tuning constants on the paper's tuning subset, a
fresh Monte Carlo check of each closed form, and the comparison against the
simulation paper's cached factorial grid (fac_cache.pkl).

Conventions follow the simulation paper: sigma_pre = 1, alpha_d = alpha_e = 0.05,
pooled t-tests, delta_max = 4 sigma_pre, margins fixed from the pre-change
parameters (conditional design).

Outputs (all in this folder):
  figs/*.pdf           figures used by ecr_closed_form.tex
  tables/*.tex         table bodies input by the paper
  results.json         every number, for the record
"""
import json
import os
import sys
import numpy as np
import pandas as pd
from scipy import stats, optimize, special
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

HERE = os.path.dirname(os.path.abspath(__file__))
FIGS = os.path.join(HERE, "figs")
TABS = os.path.join(HERE, "tables")
os.makedirs(FIGS, exist_ok=True)
os.makedirs(TABS, exist_ok=True)

ALPHA_D = ALPHA_E = 0.05
UMAX = 4.0                      # delta_max / sigma_pre, as in the simulation paper
RNG = np.random.default_rng(20261104)

# dataviz palette (validated): A blue, B orange, C aqua, D violet
COL = {"A": "#2a78d6", "B": "#eb6834", "C": "#1baf7a", "D": "#6250d6"}
INK, INK2, GRID = "#0b0b0b", "#52514e", "#e2e1dc"
plt.rcParams.update({
    "font.size": 8.5, "axes.titlesize": 9, "axes.labelsize": 8.5,
    "legend.fontsize": 7.5, "xtick.labelsize": 7.5, "ytick.labelsize": 7.5,
    "axes.edgecolor": INK2, "axes.labelcolor": INK, "xtick.color": INK2,
    "ytick.color": INK2, "axes.spines.top": False, "axes.spines.right": False,
    "axes.grid": True, "grid.color": GRID, "grid.linewidth": 0.6,
    "lines.linewidth": 1.6, "pdf.fonttype": 42, "font.family": "DejaVu Sans",
})
RESULTS = {}

# table skeletons (the bodies are generated; \input of a bare body inside a tabular breaks)
HDR_CFG = r'''\begin{tabular}{@{}l c c c c c c c c@{}}
\toprule
$(n_{pre},n_{post})$ & $df$ & $\Delta_0$ & $\Delta^{*}$ & $\Delta^{*}/\Delta_0$ & \shortstack{peak\\CF} & \shortstack{peak\\DI} & \shortstack{argmax\\MC} & \shortstack{peak\\MC} \\
\midrule
'''
HDR_TUN = r'''\begin{tabular}{@{}l c c c c c c c c c@{}}
\toprule
Method & $\theta$ & \shortstack{$\theta^{*}$\\FOC} & \shortstack{$\theta^{*}$\\w-med} & \shortstack{$\theta^{*}$\\Sim.} & \shortstack{peak\\CF} & \shortstack{peak\\DI} & \shortstack{peak\\MC} & \shortstack{peak\\Sim.} & \shortstack{short-\\fall} \\
\midrule
'''
HDR_GRID = r'''\begin{tabular}{@{}l c c c@{}}
\toprule
Method & Simulated & Closed form & Difference \\
\midrule
'''
FTR = r'''\bottomrule
\end{tabular}
'''


# ----------------------------------------------------------------------------
# 1. closed-form machinery
# ----------------------------------------------------------------------------
class Design:
    """One (n_pre, n_post) design under equal variances, sigma_pre = 1."""

    def __init__(self, n1, n2):
        self.n1, self.n2 = int(n1), int(n2)
        self.df = self.n1 + self.n2 - 2
        self.sig_eff = np.sqrt(1.0 / n1 + 1.0 / n2)
        self.td = stats.t.ppf(1 - ALPHA_D / 2, self.df)
        self.te = stats.t.ppf(1 - ALPHA_E, self.df)
        self.c = self.td + self.te
        self.delta0 = self.c * self.sig_eff
        # c4(df) = sqrt(2/df) Gamma((df+1)/2)/Gamma(df/2);  E sqrt(V) = sqrt(df) c4
        self.c4 = np.sqrt(2.0 / self.df) * np.exp(special.gammaln((self.df + 1) / 2)
                                                   - special.gammaln(self.df / 2))
        self.F = stats.chi2(self.df).cdf            # law of V
        self.G = stats.chi2(self.df + 1).cdf        # size-biased law: sqrt(v) f_df ~ f_{df+1}
        self.med_ratio = np.sqrt(stats.chi2.ppf(0.5, self.df) / self.df)
        self.delta_star_median = self.delta0 * self.med_ratio

    # thresholds in V-space:  W = Delta  <=> V = v0 ;  T_e = Delta <=> V = v1
    def v0(self, D):
        return self.df * (np.asarray(D) / self.delta0) ** 2

    def v1(self, D):
        return self.df * (np.asarray(D) / (self.te * self.sig_eff)) ** 2

    def N(self, D):
        """E| max(Delta - T_e, 0) - T_d |  in closed form (chi-square CDFs)."""
        D = np.asarray(D, dtype=float)
        v0, v1 = self.v0(D), self.v1(D)
        F, G = self.F, self.G
        return (D * (2 * F(v0) - F(v1))
                + self.c4 * self.sig_eff * (self.c * (G(v1) - 2 * G(v0))
                                            + self.td * (1 - G(v1))))

    def N_naive(self, D):
        """E|Delta - W| without the clip (valid only where P(T_e <= Delta) = 1)."""
        D = np.asarray(D, dtype=float)
        v0 = self.v0(D)
        return D * (2 * self.F(v0) - 1) + self.c4 * self.delta0 * (1 - 2 * self.G(v0))

    def Nprime(self, D):
        return 2 * self.F(self.v0(D)) - self.F(self.v1(D))

    def delta_star(self):
        """Exact root of the first-order condition 2P(W<D) = P(T_e<=D)."""
        # N' <= 0 on (0, Delta_0/2]: there F(v1) >= F(v0) and both are tiny, so the
        # bracket must start where the sign is unambiguous.
        return optimize.brentq(self.Nprime, 0.5 * self.delta0, 3.0 * self.delta0, xtol=1e-13)

    def iecr_cf(self, D, umax=UMAX):
        return 1.0 - self.N(D) / umax

    def epsilon(self, D):
        return 1.0 - self.F(self.v1(D))

    # direct quadrature of the double integral at finite umax (carries R)
    def iecr_direct(self, D, umax=UMAX, nq=1500, nu=1500):
        q = (np.arange(nq) + 0.5) / nq
        se = self.sig_eff * np.sqrt(stats.chi2.ppf(q, self.df) / self.df)
        u = (np.arange(nu) + 0.5) / nu * umax
        a = self.td * se
        b = D - self.te * se
        lo = np.clip(np.minimum(a, b), 0, None)[:, None]
        hi = np.maximum(a, b)[:, None]
        d = u[None, :]
        Fn = lambda x: stats.norm.cdf((x - d) / self.sig_eff)
        p = (Fn(hi) - Fn(lo)) + (Fn(-lo) - Fn(-hi))
        return 1.0 - p.mean()

    # Monte Carlo on the sufficient statistics (delta_hat, s_p^2), common random numbers
    def mc_draws(self, n_shift, nsim, umax=UMAX, rng=RNG):
        shifts = np.linspace(0, umax, n_shift)
        Z = rng.standard_normal((n_shift, nsim))
        V = rng.chisquare(self.df, nsim)
        dhat = np.abs(shifts[:, None] + self.sig_eff * Z)
        se = self.sig_eff * np.sqrt(V / self.df)
        return shifts, dhat, se

    def iecr_mc(self, D, draws):
        shifts, dhat, se = draws
        a = self.td * se
        b = D - self.te * se
        lo = np.clip(np.minimum(a, b), 0, None)
        hi = np.maximum(a, b)
        dis = (dhat > lo[None, :]) & (dhat < hi[None, :])
        ecr = 1.0 - dis.mean(axis=1)
        return np.trapezoid(ecr, shifts) / (shifts[-1] - shifts[0])


def sanity_checks():
    """Closed-form N(Delta) vs brute-force quadrature over the chi law; derivative check."""
    out = {}
    worst = 0.0
    for (n1, n2) in [(8, 8), (8, 4), (20, 20), (30, 10)]:
        d = Design(n1, n2)
        q = (np.arange(400000) + 0.5) / 400000
        se = d.sig_eff * np.sqrt(stats.chi2.ppf(q, d.df) / d.df)
        for D in [0.3, 0.8, 1.5, d.delta0, 2.5, 4.0]:
            brute = np.abs(np.maximum(D - d.te * se, 0) - d.td * se).mean()
            worst = max(worst, abs(brute - d.N(D)))
        # derivative
        for D in [0.5, 1.0, 2.0, 3.0]:
            h = 1e-5
            num = (d.N(D + h) - d.N(D - h)) / (2 * h)
            worst_d = abs(num - d.Nprime(D))
            out.setdefault("deriv_worst", 0.0)
            out["deriv_worst"] = max(out["deriv_worst"], worst_d)
    out["N_closed_vs_brute_worst"] = worst
    print(f"[sanity] closed-form N vs brute quadrature: worst {worst:.2e}; "
          f"N' vs central difference: worst {out['deriv_worst']:.2e}")
    return out


# ----------------------------------------------------------------------------
# 2. the eight reference designs: Delta0, Delta*, peak, fresh Monte Carlo
# ----------------------------------------------------------------------------
CONFIGS = [(8, 8), (12, 12), (20, 20), (30, 30), (20, 7), (12, 24), (8, 4), (30, 10)]


def table_configs(nsim=20000, n_shift=41):
    rows = []
    curves = {}
    for (n1, n2) in CONFIGS:
        d = Design(n1, n2)
        ds = d.delta_star()
        eps = d.epsilon(ds)
        cf_star = d.iecr_cf(ds)
        cf_0 = d.iecr_cf(d.delta0)
        dq_star = d.iecr_direct(ds)
        # fresh Monte Carlo sweep
        draws = d.mc_draws(n_shift, nsim)
        grid = np.round(np.arange(max(0.3, d.delta0 - 0.6), d.delta0 + 0.6 + 1e-9, 0.02), 3)
        mc = np.array([d.iecr_mc(D, draws) for D in grid])
        # smooth the argmax with a local quadratic fit around the best 11 points
        k = int(mc.argmax())
        sl = slice(max(0, k - 6), min(len(grid), k + 7))
        coef = np.polyfit(grid[sl], mc[sl], 2)
        am = -coef[1] / (2 * coef[0]) if coef[0] < 0 else grid[k]
        mc_at_star = d.iecr_mc(ds, draws)
        mc_at_0 = d.iecr_mc(d.delta0, draws)
        rows.append(dict(n1=n1, n2=n2, df=d.df, delta0=d.delta0, dstar=ds,
                         dstar_med=d.delta_star_median, ratio=ds / d.delta0,
                         eps=eps, cf_star=cf_star, cf_0=cf_0, dq_star=dq_star,
                         R=dq_star - cf_star, mc_argmax=am, mc_peak=mc.max(),
                         mc_at_star=mc_at_star, mc_at_0=mc_at_0))
        curves[(n1, n2)] = dict(grid=grid, mc=mc, draws=None)
        print(f"[configs] ({n1:2d},{n2:2d}) df={d.df:2d} D0={d.delta0:.4f} D*={ds:.4f} "
              f"eps={eps:.1e} cf*={cf_star:.4f} dq*={dq_star:.4f} "
              f"MC argmax={am:.3f} MC peak={mc.max():.4f} MC@D*={mc_at_star:.4f}")
    df = pd.DataFrame(rows)
    with open(os.path.join(TABS, "tab_configs.tex"), "w", encoding="utf-8", newline="\n") as f:
        f.write(HDR_CFG)
        for r in rows:
            f.write(f"{r['n1']}, {r['n2']} & {r['df']} & {r['delta0']:.4f} & {r['dstar']:.4f} & "
                    f"{r['ratio']:.4f} & {r['cf_star']:.4f} & {r['dq_star']:.4f} & "
                    f"{r['mc_argmax']:.3f} & {r['mc_peak']:.4f} \\\\\n")
        f.write(FTR)
    return df, curves


# ----------------------------------------------------------------------------
# 3. the tuning subset and the four EAC methods
# ----------------------------------------------------------------------------
PAIRS = [(8, 4), (8, 8), (8, 16), (20, 7), (20, 10), (20, 20), (30, 10), (30, 15), (30, 30)]
M_GRID = [5, 10, 15, 25, 35, 50]
S_GRID = [2.5, 5, 10]
KAPPA = 0.05
ALPHA_CHI = 0.05


def c_factor(n1):
    return np.sqrt((n1 - 1) / stats.chi2.ppf(ALPHA_CHI, n1 - 1))


def tuning_subset():
    rows = []
    for (n1, n2) in PAIRS:
        for m in M_GRID:
            for S in S_GRID:
                rows.append(dict(n1=n1, n2=n2, m=m, S=S, mu=m + KAPPA * S,
                                 d=S * (1 - KAPPA), cC=c_factor(n1)))
    sub = pd.DataFrame(rows)
    assert len(sub) == 162
    return sub


# margin multipliers g_i so that Delta_M = theta * g_i, theta the tuning constant
METHODS = {
    "A": dict(name=r"$\sigma$-Scaled", theta=r"$\lambda$", g=lambda r: 1.0,
              paper_theta=1.43, paper_peak=0.908, default=1.5, grid=(0.6, 2.6)),
    "B": dict(name=r"\%-of-Mean", theta=r"$\lambda_\%$", g=lambda r: r["mu"],
              paper_theta=0.039, paper_peak=0.836, default=0.05, grid=(0.005, 0.12)),
    "C": dict(name=r"Effect-Size", theta=r"$ES$", g=lambda r: r["cC"],
              paper_theta=1.00, paper_peak=0.930, default=1.5, grid=(0.4, 2.0)),
    "D": dict(name=r"Ppk-Informed", theta=r"$1-\rho$", g=lambda r: r["d"],
              paper_theta=0.17, paper_peak=0.842, default=0.2, grid=(0.02, 0.5)),
}


def tuning_analysis(sub, nsim=4000, n_shift=41):
    designs = {p: Design(*p) for p in PAIRS}
    sub = sub.copy()
    sub["dstar"] = [designs[(r.n1, r.n2)].delta_star() for r in sub.itertuples()]
    sub["delta0"] = [designs[(r.n1, r.n2)].delta0 for r in sub.itertuples()]
    oracle = float(np.mean([1 - designs[(r.n1, r.n2)].N(r.dstar) / UMAX for r in sub.itertuples()]))
    oracle_dq = float(np.mean([designs[(r.n1, r.n2)].iecr_direct(r.dstar, nq=600, nu=600)
                               for r in sub.itertuples()]))
    print(f"[tuning] oracle (scenario-specific Delta*) mean iECR: closed {oracle:.4f}, "
          f"with remainder {oracle_dq:.4f}")
    RESULTS["oracle_cf"] = oracle
    RESULTS["oracle_dq"] = oracle_dq

    # common random numbers per design for the fresh Monte Carlo sweep
    draws = {p: designs[p].mc_draws(n_shift, nsim) for p in PAIRS}

    out = {}
    for key, M in METHODS.items():
        g = np.array([M["g"](r) for _, r in sub.iterrows()])
        des = [designs[(r.n1, r.n2)] for r in sub.itertuples()]

        def J(theta):               # grid-averaged closed-form iECR
            return 1 - np.mean([d.N(theta * gi) for d, gi in zip(des, g)]) / UMAX

        def dJ(theta):              # first-order condition  sum g_i N_i'(theta g_i)
            return np.sum([gi * d.Nprime(theta * gi) for d, gi in zip(des, g)])

        def dJ_naive(theta):        # weighted-median condition (clip ignored)
            return np.sum([gi * (2 * d.F(d.v0(theta * gi)) - 1) for d, gi in zip(des, g)])

        lo, hi = M["grid"]
        theta_star = optimize.brentq(dJ, lo, hi, xtol=1e-12)
        theta_wm = optimize.brentq(dJ_naive, lo, hi, xtol=1e-12)
        peak = J(theta_star)
        peak_dq = float(np.mean([d.iecr_direct(theta_star * gi, nq=600, nu=600)
                                 for d, gi in zip(des, g)]))
        at_default = J(M["default"])
        at_paper = J(M["paper_theta"])
        eps_max = max(d.epsilon(theta_star * gi) for d, gi in zip(des, g))
        tgrid = np.linspace(lo, hi, 81)
        Jcurve = np.array([J(t) for t in tgrid])
        tdq = np.linspace(lo, hi, 21)
        Jdq = np.array([np.mean([d.iecr_direct(t * gi, nq=300, nu=300) for d, gi in zip(des, g)])
                        for t in tdq])
        # fresh Monte Carlo on a coarser grid
        tmc = np.linspace(lo, hi, 21)
        Jmc = np.array([np.mean([designs[(r.n1, r.n2)].iecr_mc(t * gi, draws[(r.n1, r.n2)])
                                 for r, gi in zip(sub.itertuples(), g)]) for t in tmc])
        kmc = Jmc.argmax()
        sl = slice(max(0, kmc - 3), min(len(tmc), kmc + 4))
        coef = np.polyfit(tmc[sl], Jmc[sl], 2)
        theta_mc = -coef[1] / (2 * coef[0]) if coef[0] < 0 else tmc[kmc]
        peak_mc = float(np.polyval(coef, theta_mc)) if coef[0] < 0 else float(Jmc.max())
        mc_at_theta_star = float(np.mean([designs[(r.n1, r.n2)].iecr_mc(theta_star * gi, draws[(r.n1, r.n2)])
                                          for r, gi in zip(sub.itertuples(), g)]))
        out[key] = dict(theta_star=theta_star, theta_wm=theta_wm, peak=peak, peak_dq=peak_dq,
                        at_default=at_default, at_paper=at_paper, eps_max=eps_max,
                        tgrid=tgrid, Jcurve=Jcurve, tdq=tdq, Jdq=Jdq, tmc=tmc, Jmc=Jmc, theta_mc=theta_mc,
                        peak_mc=peak_mc, mc_at_theta_star=mc_at_theta_star,
                        margins=theta_star * g, g=g, shortfall=oracle - peak)
        print(f"[tuning] {key}: theta*={theta_star:.4f} (weighted-median {theta_wm:.4f}; "
              f"paper {M['paper_theta']}) peak cf={peak:.4f} dq={peak_dq:.4f} "
              f"MC theta={theta_mc:.4f} MC peak={peak_mc:.4f} MC@theta*={mc_at_theta_star:.4f} "
              f"(paper {M['paper_peak']}); eps_max={eps_max:.1e}; shortfall vs oracle {oracle-peak:.4f}")
    # per-method sigma-unit margins at theta*
    with open(os.path.join(TABS, "tab_tuning.tex"), "w", encoding="utf-8", newline="\n") as f:
        f.write(HDR_TUN)
        for key, M in METHODS.items():
            o = out[key]
            f.write(f"{key}: {M['name']} & {M['theta']} & {o['theta_star']:.3f} & {o['theta_wm']:.3f} & "
                    f"{M['paper_theta']:.3g} & {o['peak']:.3f} & {o['peak_dq']:.3f} & "
                    f"{o['peak_mc']:.3f} & {M['paper_peak']:.3f} & {o['shortfall']:.3f} \\\\\n")
        f.write(FTR)
    with open(os.path.join(TABS, "tab_oracle.tex"), "w", encoding="utf-8", newline="\n") as f:
        f.write(f"{oracle:.4f} & {oracle_dq:.4f}\n")
    return sub, out, designs


# ----------------------------------------------------------------------------
# 4. the full factorial grid (fac_cache.pkl from the simulation paper)
# ----------------------------------------------------------------------------
def grid_comparison():
    cands = [os.path.join(HERE, "..", "fac_cache.pkl"),
             r"C:/Users/atindame/OneDrive - Bristol Myers Squibb/Documents/Ongoing_projects/Equivalence_test/fac_cache.pkl"]
    path = next((p for p in cands if os.path.exists(p)), None)
    if path is None:
        print("[grid] fac_cache.pkl not found; skipping")
        return None
    fac = pd.read_pickle(path).reset_index(drop=True)
    print(f"[grid] {path}: {len(fac)} rows")
    rng = np.random.default_rng(5)
    NSE = 40000
    chi = {}
    fac["iECR_cf"] = np.nan
    for (n1, n2, rho), gidx in fac.groupby(["n_pre", "n_post", "var_ratio"]).groups.items():
        n1, n2, rho = int(n1), int(n2), float(rho)
        d = Design(n1, n2)
        D = fac.loc[gidx, "EAC_sigma"].values
        if abs(rho - 1.0) < 1e-12:
            fac.loc[gidx, "iECR_cf"] = 1 - d.N(D) / UMAX
        else:
            if (n1, n2) not in chi:
                chi[(n1, n2)] = (rng.chisquare(n1 - 1, NSE), rng.chisquare(n2 - 1, NSE))
            x1, x2 = chi[(n1, n2)]
            sp2 = (x1 + rho ** 2 * x2) / d.df
            se = np.sqrt(sp2 * (1 / n1 + 1 / n2))
            N = np.abs(np.maximum(D[:, None] - d.te * se, 0) - d.td * se).mean(axis=1)
            fac.loc[gidx, "iECR_cf"] = 1 - N / UMAX
    e = fac["iECR_cf"] - fac["iECR"]
    key = ["mu_sig", "S_sig", "n_pre", "n_post", "var_ratio", "kappa"]
    best_sim = fac.loc[fac.groupby(key, sort=False)["iECR"].idxmax(), "Method"].values
    best_cf = fac.loc[fac.groupby(key, sort=False)["iECR_cf"].idxmax(), "Method"].values
    eq = fac[fac["var_ratio"] == 1.0]
    e_eq = eq["iECR_cf"] - eq["iECR"]
    res = dict(rows=len(fac), rms=float(np.sqrt((e ** 2).mean())), mean=float(e.mean()),
               p95=float(e.abs().quantile(0.95)), maxabs=float(e.abs().max()),
               corr=float(fac["iECR_cf"].corr(fac["iECR"])),
               spearman=float(stats.spearmanr(fac["iECR_cf"], fac["iECR"]).statistic),
               winner_agree=float((best_sim == best_cf).mean()),
               rms_eq=float(np.sqrt((e_eq ** 2).mean())), maxabs_eq=float(e_eq.abs().max()),
               rms_eq_n8plus=float(np.sqrt(((eq[eq.n_pre >= 8]["iECR_cf"] - eq[eq.n_pre >= 8]["iECR"]) ** 2).mean())),
               by_method={m: dict(sim=float(g["iECR"].mean()), cf=float(g["iECR_cf"].mean()))
                          for m, g in fac.groupby("Method")},
               by_npre={int(n): float(np.sqrt(((g["iECR_cf"] - g["iECR"]) ** 2).mean()))
                        for n, g in fac.groupby("n_pre")})
    print(f"[grid] closed - simulated: RMS {res['rms']:.4f}, mean {res['mean']:+.4f}, "
          f"p95 {res['p95']:.4f}, max {res['maxabs']:.4f}; corr {res['corr']:.4f}; "
          f"winner agreement {res['winner_agree']:.1%}; equal-variance RMS {res['rms_eq']:.4f}")
    for m, v in res["by_method"].items():
        print(f"        {m}: simulated {v['sim']:.4f}  closed {v['cf']:.4f}")
    with open(os.path.join(TABS, "tab_grid.tex"), "w", encoding="utf-8", newline="\n") as f:
        f.write(HDR_GRID)
        for m in "ACDB":
            v = res["by_method"][m]
            f.write(f"{m}: {METHODS[m]['name']} & {v['sim']:.4f} & {v['cf']:.4f} & {v['cf']-v['sim']:+.4f} \\\\\n")
        f.write(FTR)
    return res, fac


# ----------------------------------------------------------------------------
# 5. figures
# ----------------------------------------------------------------------------
def fig_iecr_curves(curves):
    fig, axes = plt.subplots(2, 2, figsize=(6.9, 4.6), sharey=False)
    for ax, (n1, n2) in zip(axes.ravel(), [(8, 8), (8, 4), (20, 20), (30, 30)]):
        d = Design(n1, n2)
        cv = curves[(n1, n2)]
        D = np.linspace(0.2, d.delta0 + 1.6, 300)
        ax.plot(D, d.iecr_cf(D), color=COL["A"], label="closed form (no remainder)")
        Dq = np.linspace(0.2, d.delta0 + 1.6, 40)
        ax.plot(Dq, [d.iecr_direct(x, nq=500, nu=500) for x in Dq], ls="--", color=COL["B"],
                lw=1.3, label=r"double integral at $\delta_{max}=4\sigma_{pre}$")
        ax.plot(cv["grid"], cv["mc"], "o", ms=2.6, color=INK, alpha=0.75, label="Monte Carlo", zorder=4)
        ds = d.delta_star()
        ax.axvline(ds, color=INK2, lw=0.8)
        ax.axvline(d.delta0, color=INK2, lw=0.8, ls=":")
        y0, y1 = ax.get_ylim()
        ax.text(ds, y0 + 0.02 * (y1 - y0), r"$\Delta^{*}$", ha="right", va="bottom", fontsize=7.5, color=INK2)
        ax.text(d.delta0, y0 + 0.14 * (y1 - y0), r"$\Delta_0$", ha="left", va="bottom", fontsize=7.5, color=INK2)
        ax.set_title(rf"$n_{{pre}}={n1},\ n_{{post}}={n2}$  ($df={d.df}$)", loc="left")
        ax.set_xlabel(r"margin $\Delta/\sigma_{pre}$")
        ax.set_ylabel("iECR")
    axes[0, 0].legend(loc="upper left", frameon=False, fontsize=6.8)
    fig.tight_layout()
    fig.savefig(os.path.join(FIGS, "iecr_closed_vs_mc.pdf"))
    plt.close(fig)


def fig_ceiling(cfg):
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(6.9, 2.7))
    dfs = np.arange(4, 121)
    ratio = np.sqrt(stats.chi2.ppf(0.5, dfs) / dfs)
    ax1.plot(dfs, ratio, color=COL["A"], label=r"$\sqrt{\chi^2_{0.5,df}/df}$ (exact)")
    ax1.plot(dfs, 1 - 1 / (3 * dfs), ls="--", color=COL["B"], lw=1.3, label=r"$1-1/(3\,df)$")
    ax1.set_xlabel(r"degrees of freedom $df$")
    ax1.set_ylabel(r"$\Delta^{*}/\Delta_0$")
    ax1.set_title("(a) the maximiser sits below $\\Delta_0$", loc="left")
    ax1.legend(frameon=False, loc="lower right")
    ns = np.arange(4, 61)
    peak = []
    for n in ns:
        d = Design(n, n)
        peak.append(d.iecr_cf(d.delta_star()))
    ax2.plot(ns, peak, color=COL["A"], label="closed form, equal groups")
    eq = cfg[cfg.n1 == cfg.n2]
    ax2.plot(eq.n1, eq.mc_peak, "o", ms=4, color=INK, label="Monte Carlo peak", zorder=4)
    un = cfg[cfg.n1 != cfg.n2]
    for r in un.itertuples():
        d = Design(r.n1, r.n2)
        ax2.plot([2 * r.n1 * r.n2 / (r.n1 + r.n2)], [r.mc_peak], "s", ms=3.6, color=COL["C"], zorder=4)
    ax2.plot([], [], "s", ms=3.6, color=COL["C"], label="Monte Carlo peak, unequal groups\n(at the harmonic-mean group size)")
    ax2.set_xlabel(r"group size $n$ ($n_{pre}=n_{post}$)")
    ax2.set_ylabel(r"iECR at $\Delta^{*}$")
    ax2.set_title("(b) the achievable ceiling", loc="left")
    ax2.legend(frameon=False, loc="lower right")
    fig.tight_layout()
    fig.savefig(os.path.join(FIGS, "ceiling.pdf"))
    plt.close(fig)


def fig_tuning(out, oracle):
    fig, axes = plt.subplots(2, 2, figsize=(6.9, 4.6))
    for ax, key in zip(axes.ravel(), "ABCD"):
        M, o = METHODS[key], out[key]
        ax.plot(o["tgrid"], o["Jcurve"], color=COL[key], label="closed form (no remainder)")
        ax.plot(o["tdq"], o["Jdq"], ls="--", color=INK2, lw=1.1, label=r"double integral at $\delta_{max}=4\sigma_{pre}$")
        ax.plot(o["tmc"], o["Jmc"], "o", ms=2.8, color=INK, alpha=0.75, label="Monte Carlo", zorder=4)
        ax.axhline(oracle, color=INK2, lw=0.8, ls="--")
        ax.axvline(o["theta_star"], color=INK2, lw=0.8)
        ax.plot([M["paper_theta"]], [M["paper_peak"]], marker="*", ms=9, color=COL["B"],
                mec=INK, mew=0.5, ls="none", label="simulation paper optimum", zorder=5)
        ax.set_title(f"Method {key}: {M['name'].replace(chr(92)+'%', '%')}", loc="left")
        ax.set_xlabel(f"tuning constant {M['theta']}")
        ax.set_ylabel("mean iECR, tuning subset")
        ax.text(o["tgrid"][-1], oracle, "oracle", ha="right", va="bottom", fontsize=7, color=INK2)
        ax.text(o["theta_star"], ax.get_ylim()[0] + 0.03 * np.diff(ax.get_ylim())[0],
                r" $\theta^{*}$", ha="left", va="bottom", fontsize=7.5, color=INK2)
    axes[0, 0].legend(loc="lower left", frameon=False, fontsize=6.8)
    fig.tight_layout()
    fig.savefig(os.path.join(FIGS, "tuning_closed_vs_mc.pdf"))
    plt.close(fig)


def fig_tracking(sub, out):
    fig, axes = plt.subplots(1, 4, figsize=(6.9, 2.3), sharey=True)
    lim = (0.3, 4.6)
    for ax, key in zip(axes, "ABCD"):
        o = out[key]
        ax.plot(lim, lim, color=INK2, lw=0.8, ls="--")
        ax.plot(sub["dstar"], o["margins"], "o", ms=3, color=COL[key], alpha=0.65, mec="white", mew=0.3)
        ax.set_xlim(lim); ax.set_ylim(lim)
        ax.set_title(f"Method {key}  (shortfall {o['shortfall']:.3f})", loc="left", fontsize=8)
        ax.set_xlabel(r"scenario optimum $\Delta^{*}_i/\sigma_{pre}$")
    axes[0].set_ylabel(r"margin at $\theta^{*}$: $\theta^{*}g_i/\sigma_{pre}$")
    fig.tight_layout()
    fig.savefig(os.path.join(FIGS, "tracking.pdf"))
    plt.close(fig)


def fig_grid(fac):
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(6.9, 2.8))
    sub = fac.sample(6000, random_state=1)
    for m in "ABCD":
        s = sub[sub.Method == m]
        ax1.plot(s["iECR"], s["iECR_cf"], "o", ms=1.8, color=COL[m], alpha=0.45, mec="none", label=f"Method {m}")
    ax1.plot([0.3, 1], [0.3, 1], color=INK2, lw=0.8, ls="--")
    ax1.set_xlabel("simulated iECR (factorial grid)")
    ax1.set_ylabel("closed-form iECR")
    ax1.set_title("(a) 41,472 method-scenario rows (6,000 shown)", loc="left")
    ax1.legend(frameon=False, markerscale=3, loc="upper left")
    e = fac["iECR_cf"] - fac["iECR"]
    for m in "ABCD":
        ax2.hist(e[fac.Method == m], bins=np.linspace(-0.03, 0.03, 61), histtype="step",
                 color=COL[m], lw=1.3, label=f"Method {m}")
    ax2.set_xlabel("closed form minus simulation")
    ax2.set_ylabel("rows")
    ax2.set_title("(b) residual by method", loc="left")
    ax2.legend(frameon=False)
    fig.tight_layout()
    fig.savefig(os.path.join(FIGS, "grid_closed_vs_sim.pdf"))
    plt.close(fig)


def fig_objective():
    """N(Delta), its two pieces, and N'(Delta) for one design."""
    d = Design(8, 8)
    D = np.linspace(0.05, 4.0, 400)
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(6.9, 2.6))
    ax1.plot(D, d.N(D), color=COL["A"], label=r"$N(\Delta)=E|\max(\Delta-T_e,0)-T_d|$")
    ax1.plot(D, d.N_naive(D), ls="--", color=COL["B"], lw=1.3, label=r"$E|\Delta-W|$ (clip ignored)")
    ds = d.delta_star()
    ax1.axvline(ds, color=INK2, lw=0.8); ax1.axvline(d.delta0, color=INK2, lw=0.8, ls=":")
    ax1.set_xlabel(r"$\Delta/\sigma_{pre}$"); ax1.set_ylabel(r"expected window width $/\sigma_{pre}$")
    ax1.set_title(r"(a) the objective, $n_{pre}=n_{post}=8$", loc="left")
    ax1.legend(frameon=False, loc="upper center")
    ax1.text(ds, 0.05, r"$\Delta^{*}$", ha="right", fontsize=7.5, color=INK2)
    ax1.text(d.delta0, 0.05, r"$\Delta_0$", ha="left", fontsize=7.5, color=INK2)
    ax2.plot(D, 2 * d.F(d.v0(D)), color=COL["A"], label=r"$2\,P(W<\Delta)$")
    ax2.plot(D, d.F(d.v1(D)), color=COL["C"], label=r"$P(T_e \leq \Delta)$")
    ax2.plot(D, d.Nprime(D), color=INK, lw=1.2, ls="--", label=r"$N'(\Delta)$ = difference")
    ax2.axhline(0, color=INK2, lw=0.6)
    ax2.axvline(ds, color=INK2, lw=0.8)
    ax2.set_xlabel(r"$\Delta/\sigma_{pre}$"); ax2.set_ylabel("probability")
    ax2.set_title("(b) the first-order condition", loc="left")
    ax2.legend(frameon=False, loc="lower right")
    fig.tight_layout()
    fig.savefig(os.path.join(FIGS, "objective.pdf"))
    plt.close(fig)


# ----------------------------------------------------------------------------
if __name__ == "__main__":
    RESULTS["sanity"] = sanity_checks()
    cfg, curves = table_configs()
    RESULTS["configs"] = cfg.to_dict(orient="records")
    sub = tuning_subset()
    sub, out, designs = tuning_analysis(sub)
    RESULTS["tuning"] = {k: {kk: (float(v) if np.isscalar(v) else None) for kk, v in o.items()
                             if kk not in ("tgrid", "Jcurve", "tdq", "Jdq", "tmc", "Jmc", "margins", "g")}
                         for k, o in out.items()}
    grid = grid_comparison()
    if grid is not None:
        RESULTS["grid"] = grid[0]
    fig_iecr_curves(curves)
    fig_ceiling(cfg)
    fig_tuning(out, RESULTS["oracle_cf"])
    fig_tracking(sub, out)
    fig_objective()
    if grid is not None:
        fig_grid(grid[1])
    # a few scalar facts quoted in the text
    d88 = Design(8, 8)
    RESULTS["facts"] = dict(
        c4_14=float(d88.c4), med_ratio_14=float(d88.med_ratio),
        paradox_prob_at_delta0={int(df): float(stats.chi2.cdf(df, df)) for df in (10, 14, 38, 58)},
        r0_14=float((d88.c / d88.te) ** d88.df),
        baseline_se=float(Design(20, 20).sig_eff), baseline_td=float(Design(20, 20).td),
        baseline_te=float(Design(20, 20).te),
        delta0_largen={int(n): float(Design(n, n).delta0) for n in (20, 50, 100, 200, 1000)},
    )
    with open(os.path.join(HERE, "results.json"), "w", encoding="utf-8") as f:
        json.dump(RESULTS, f, indent=1, default=float)
    print("done")
