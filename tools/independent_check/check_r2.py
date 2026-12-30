"""Recompute the revision 2 numbers from the raw inputs, with no code shared with the R scripts.
Run from the repository root: py -3.14 tools/independent_check/check_r2.py"""
import math, tempfile
from pathlib import Path
import numpy as np, pandas as pd
from scipy import optimize, stats
from check import raw_tables

R2 = Path("data_output/manuscript/revision2"); RIV = ["San Lorenzo", "Pajaro", "Salinas", "Carmel"]
AREA = {"San Lorenzo": 115, "Pajaro": 1272, "Salinas": 4156, "Carmel": 247}
OUT = []

def same(name, py, r, tol=1e-3):
    d = abs(py - r) / abs(r) if r else (0.0 if py == r else math.inf)
    OUT.append(dict(quantity=name, python_value=py, r_value=r, relative_difference=d, tolerance=tol, agrees=d <= tol))

def fix(x):
    x = x.str.replace(r"_[0-9]+$", "", regex=True)
    return x.replace({"SRR20230303SD": "SRR20250303SD", "SRR20240205SS_2": "SRR20240205SS"})

# ---- samples and particles
with tempfile.TemporaryDirectory() as f: tables = raw_tables(Path(f))
part, summ = tables
s = summ[(summ.sample_type == "river water") & (summ.sample_or_blank == "sample") & (summ.material_simple == "plastic") & ~summ.Client_ID_MSSupdate.str.contains("Blank")].copy()
s["id"] = fix(s.Client_ID_MSSupdate); s = s.groupby("id").agg(river=("sample_location", "first"), raw=("count", "sum"), ext=("extrap_count", "sum")); s["factor"] = s.ext / s.raw
flag = part.bad_spectra.astype(str).str.upper().eq("FALSE") & part.acc_analy_conf.eq("confident")
p = part[flag & ~part.material_class.isin(["mineral", "organic matter"]) & part.max_length_um.ge(115) & part.max_length_um.lt(480)].copy()
w = p[p.sample_type == "river water"].copy(); w["id"] = fix(w.Client_ID_MSSupdate); extra = w[w.id.isin(["CRR20250313SS", "SRR20250314SD"])]; w = w[w.id.isin(s.index)]
w["stage"] = w.sample_id.str.extract(r"(PreDS|Pst[0-9]*DS)")[0]

def conc(d, factor=None):
    c = s[["river"]].copy(); c["count"] = d.groupby("id").size().reindex(s.index).fillna(0) * (s.factor if factor is None else factor); c["L"] = c["count"] / 200
    c["date"] = pd.to_datetime(c.index.str.extract(r"(\d{8})")[0].values); c["season"] = np.where(c.date < "2024-08-01", 1, 2); return c
base = conc(w); pre = conc(w[w.stage != "PreDS"])

# ---- blanks and MDA
names = lambda t: set(part[part.sample_type == t].Client_ID_MSSupdate.dropna())
fb = p[p.sample_type == "field blank"].groupby("Client_ID_MSSupdate").size().reindex(sorted(names("field blank"))).fillna(0)
mda = lambda x: x.mean() + 3 + 3.29 * x.std(ddof=1) * math.sqrt(1 + 1 / len(x))
MDA = mda(fb)

# ---- November-May flow
def season(river, y):
    key = river.replace(" ", ""); h = pd.read_csv(f"data_input/usgs/hourly_{key}.csv"); d = pd.read_csv(f"data_input/usgs/dv_{key}.csv"); d = d.set_index(pd.to_datetime(d.date)).flow_cfs
    t = pd.to_datetime(h.hour, utc=True).dt.tz_convert("America/Los_Angeles"); day = t.dt.tz_localize(None).dt.normalize(); k = (day >= f"{y}-11-01") & (day <= f"{y + 1}-05-31")
    q = h.flow_cfs[k].where(h.flow_cfs[k] >= 0); gap = q.isna(); q = q.fillna(pd.Series(d.reindex(day[k]).values, index=q.index))
    return pd.DataFrame(dict(t=t[k], day=day[k], m3s=q * 0.3048 ** 3, L=q * 0.3048 ** 3 * 3.6e6, gap=gap)), d * 0.3048 ** 3
F = {(r, y): season(r, y) for r in RIV for y in (2023, 2024)}
vol = pd.read_csv(R2 / "flux_season_volume.csv"); fl = pd.read_csv(R2 / "flux_season.csv").set_index(["scenario", "river"]).particles
for r in RIV:
    for y in (2023, 2024):
        h, d = F[r, y]; v = vol[(vol.river == r) & (vol.season == f"Season {y - 2022}")].iloc[0]; dates = base[(base.river == r) & (base.season == y - 2022)].date.unique()
        same(f"Volume {r} {y}", h.L.sum(), v.volume_L); same(f"Hours filled {r} {y}", int(h.gap.sum()), v.hours_filled)
        same(f"Share above highest sampled flow {r} {y}", h.L[h.m3s > d.reindex(dates).max()].sum() / h.L.sum(), v.volume_share_above_sampled_daily)

def compare(name, per_river):
    for r in RIV: same(f"Flux {name} {r}", per_river[r], fl[name, r])
    same(f"Flux {name} Total", sum(per_river.values()), fl[name, "Total"])
def constant(c, y=2023, drop=False):
    c = c[c.season == y - 2022]
    if drop: c = c[~((c.river == "Carmel") & (c.date == "2023-12-07"))]
    return {r: c.L[c.river == r].mean() * F[r, y][0].L.sum() for r in RIV}
main = constant(base); V = {r: F[r, 2023][0].L.sum() for r in RIV}
compare("Constant concentration", main); compare("Without Carmel samples of 7 Dec 2023", constant(base, drop=True)); compare("Without scans before density separation", constant(pre)); compare("Both exclusions", constant(pre, drop=True))
compare("Constant concentration, November 2024 to May 2025", constant(base, 2024))
for k in (60, 70): compare(f"{k}% recovery", {r: x * 100 / k for r, x in main.items()})
compare("Mean field blank subtracted", {r: main[r] - fb.mean() / 200 * V[r] for r in RIV})
for label, x in (("zero", 0), ("the limit", MDA)):
    c = base.copy(); c.loc[c["count"] < MDA, "L"] = x / 200; compare(f"Below detection limit set to {label}", constant(c))
dm = base.groupby(["river", "date", "season"], as_index=False).L.mean(); dm["q"] = [F[r, 2023][1][t] / AREA[r] for r, t in zip(dm.river, dm.date)]
def interpolate(dm):
    inter = {}
    for r in RIV:
        k = dm[(dm.river == r) & (dm.season == 1)].sort_values("date"); h = F[r, 2023][0]; noon = (k.date + pd.Timedelta(hours=12)).dt.tz_localize("America/Los_Angeles")
        sec = lambda x: (x - pd.Timestamp("2023-01-01", tz="UTC")).dt.total_seconds(); inter[r] = float((np.interp(sec(h.t) + 1800, sec(noon), k.L) * h.L).sum())
    return inter
compare("Interpolated between sample dates", interpolate(dm))
early = pd.read_csv(R2 / "flux_season_without_early_scans.csv").set_index(["scenario", "river"]).particles_without_early_scans
for r, x in interpolate(pre.groupby(["river", "date", "season"], as_index=False).L.mean()).items(): same(f"Interpolated flux without scans before density separation {r}", x, early["Interpolated between sample dates", r])
def curve(d, x):
    X = np.column_stack([(d.river == r).astype(float) for r in RIV] + [x]); y = np.log10(d.L.values); b = np.linalg.lstsq(X, y, rcond=None)[0]; return b, np.mean(10 ** (y - X @ b))
off = dm.q[dm.q > 0].min() / 2; b, sm = curve(dm, np.log10(dm.q + off))
compare("Capped rating curve", {r: float((sm * 10 ** (b[i] + b[4] * np.log10(np.minimum(F[r, 2023][0].m3s / AREA[r], dm.q[dm.river == r].max()) + off)) * F[r, 2023][0].L).sum()) for i, r in enumerate(RIV)})
cum = {r: (F[r, 2023][0].L.cumsum() - F[r, 2023][0].L / 2) / AREA[r] / 1e9 for r in RIV}; d1 = dm[dm.season == 1]
b, sm = curve(d1, np.array([cum[r][F[r, 2023][0].day == t].mean() for r, t in zip(d1.river, d1.date)])); assert b[4] < 0
compare("Supply-limited curve", {r: float((sm * 10 ** (b[i] + b[4] * cum[r]) * F[r, 2023][0].L).sum()) for i, r in enumerate(RIV)})

# ---- censored concentrations
def ros(x, lim):
    det = np.sort(x[x >= lim]); n, k = len(x), len(det); pe = k / n; pp = np.r_[(1 - pe) * np.arange(1, n - k + 1) / (n - k + 1), (1 - pe) + pe * np.arange(1, k + 1) / (k + 1)]
    z = stats.norm.ppf(pp); g = np.polyfit(z[n - k:], np.log(det), 1); return np.r_[np.exp(np.polyval(g, z[:n - k])), det]
def mle(x, lim):
    y = np.log(x[x >= lim]); m = (x < lim).sum(); f = lambda t: -stats.norm.logpdf(y, t[0], np.exp(t[1])).sum() - m * stats.norm.logcdf(math.log(lim), t[0], np.exp(t[1]))
    t = optimize.minimize(f, [y.mean() - .5, 0], method="Nelder-Mead", options=dict(xatol=1e-9, fatol=1e-10, maxiter=4000)).x; return math.exp(t[0] + math.exp(2 * t[1]) / 2), math.exp(t[0])
cs = pd.read_csv(R2 / "censored_summary.csv").set_index(["limit", "method", "statistic"]); x = base.L.values; L = MDA / 200; lab = "Field blank MDA"; get = lambda m, st, c="estimate": cs.loc[(lab, m, st), c]
same("Field-blank MDA per L", L, 0.4015078357532087); same("Samples below MDA", int((x < L).sum()), 43)
for m, v in (("Substitute zero", 0), ("Substitute half limit", L / 2), ("Substitute limit", L)): same(f"{m}, mean", np.where(x < L, v, x).mean(), get(m, "mean"))
same("Recorded mean", x.mean(), get("Recorded counts", "mean")); same("Recorded median", np.median(x), get("Recorded counts", "median"))
same("Kaplan-Meier mean, lower bound", x[x >= L].sum() / len(x), get("Reverse KM", "mean lower bound")); same("Kaplan-Meier mean, upper bound", (x[x >= L].sum() + (x < L).sum() * L) / len(x), get("Reverse KM", "mean upper bound"))
mle_name = [m for m in cs.index.get_level_values(1).unique() if "MLE" in m and "date" not in m.lower()][0]; ros_name = [m for m in cs.index.get_level_values(1).unique() if "ROS" in m][0]
same("ROS mean", ros(x, L).mean(), get(ros_name, "mean")); same("ROS median", np.median(ros(x, L)), get(ros_name, "median")); same("MLE mean", mle(x, L)[0], get(mle_name, "mean")); same("MLE median", mle(x, L)[1], get(mle_name, "median"))
rng = np.random.default_rng(1); groups = [[g.L.values for _, g in z.groupby("date")] for _, z in base.groupby("river")]; B = {"mean": [], "ros": [], "mle": []}
for _ in range(2000):
    y = np.concatenate([g[i] for g in groups for i in rng.integers(len(g), size=len(g))]); B["mean"].append(y.mean())
    if len(set(y[y >= L])) >= 3: B["ros"].append(ros(y, L).mean()); B["mle"].append(mle(y, L)[0])
for k, m in (("mean", "Recorded counts"), ("ros", ros_name), ("mle", mle_name)):
    for c, pct in (("low95", 2.5), ("high95", 97.5)): same(f"{m} mean {c}", np.percentile(B[k], pct), get(m, "mean", c), .07)

# ---- open items
oe = pd.read_csv(R2 / "open_items_effects.csv").set_index(["case", "metric"]).estimate; last = {"CRR20231207SD": "Pst3DS", "CRR20231207SS": "Pst3DS", "PRR20231218SS": "Pst3DS", "SRR20231207SS": "PstDS", "SLR20231220SD": "Pst3DS"}
final = w[[last.get(i, g) == g or i not in last for i, g in zip(w.id, w.stage)]]
for k, d in (("a", w), ("b", w[w.stage != "PreDS"]), ("c", final)):
    c = conc(d); same(f"Case {k} mean", c.L.mean(), oe[k, "mean_L"]); same(f"Case {k} median", c.L.median(), oe[k, "median_L"]); same(f"Case {k} particles", len(d), oe[k, "observed_particles"])
    same(f"Case {k} Carmel mean", c.L[c.river == "Carmel"].mean(), oe[k, "Carmel_mean_L"]); same(f"Case {k} below MDA", int((c["count"] < MDA).sum()), oe[k, "n_below_field_MDA"])
    same(f"Case {k} Carmel 7 December", c.L[(c.river == "Carmel") & (c.date == "2023-12-07")].mean(), oe[k, "Carmel_2023-12-07_mean_L"])
    if k == "c": print("Flux with the last separation only (billion):", sum(constant(c).values()) / 1e9)
same("Case e mean", (x.sum() + len(extra) / 200) / 59, oe["e", "mean_L"])

d = pd.DataFrame(OUT); d.to_csv(R2 / "independent_check_r2.csv", index=False); print(f"{d.agrees.sum()} of {len(d)} values agree"); print(d[~d.agrees].to_string())
print(p[p.sample_id.str.contains("PstKOH", na=False)].material_class.value_counts().to_string())
sb = set(summ[summ.sample_type == "field blank"].Client_ID_MSSupdate.dropna()); print("Field blanks in the summary without particle records:", len(sb - names("field blank")), sorted(sb - names("field blank")))
