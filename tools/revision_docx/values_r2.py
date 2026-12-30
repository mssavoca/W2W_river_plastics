"""Numbers and tables that are new in R2, read from the exports. Text refers to them as <<name>>."""
import csv
from values import rows, pick, sig, fx, bil, ci, RIV
R2 = "data_output/manuscript/revision2/"
K5 = RIV | {"t": "Total"}
SC = {"con": "Constant concentration", "nod": "Without Carmel samples of 7 Dec 2023", "pre": "Without scans before density separation", "both": "Both exclusions", "int": "Interpolated between sample dates",
      "rat": "Capped rating curve", "sup": "Supply-limited curve", "blk": "Mean field blank subtracted", "zero": "Below detection limit set to zero", "mda": "Below detection limit set to the limit", "r60": "60% recovery", "r70": "70% recovery",
      "s2": "Constant concentration, November 2024 to May 2025"}
SHOW = {"con": "Constant concentration", "nod": "Constant, without Carmel samples of 7 December 2023", "pre": "Constant, without scans made before density separation", "both": "Constant, without either", "int": "Interpolated between sampling dates",
        "rat": "Rating curve", "sup": "Supply-limited", "blk": "Field blanks subtracted", "zero": "Samples below MDA set to zero", "mda": "Samples below MDA set to the MDA", "r60": "60% recovery", "r70": "70% recovery"}
FAM1, FAM2 = ["con", "nod", "pre", "both", "int", "rat", "sup"], ["blk", "zero", "mda", "r60", "r70"]

def r2(name): return rows(name, R2)

def build():
    V = {}; F = r2("flux_season")
    for k, n in SC.items():
        for q, riv in K5.items():
            r = pick(F, scenario=n, river=riv); V[f"s_{k}_{q}"] = bil(r["particles"])
            if r["low95"]: V[f"s_{k}_{q}_ci"] = f"{bil(r['low95'])}-{bil(r['high95'])}"
    t = [r for r in F if r["river"] == "Total" and r["family"] == "concentration"]; assert len(t) == 7
    lo, hi = min(t, key=lambda r: float(r["particles"])), max(t, key=lambda r: float(r["particles"])); assert (lo["scenario"], hi["scenario"]) == (SC["int"], SC["con"])   # the text names them
    V |= {"s_lo": bil(lo["particles"]), "s_hi": bil(hi["particles"]), "s_clo": sig(lo["flow_weighted_conc_L"]), "s_chi": sig(hi["flow_weighted_conc_L"])}
    e = [float(r["particles_without_early_scans"]) for r in r2("flux_season_without_early_scans") if r["river"] == "Total"]; assert len(e) == 4 and max(e) == float(pick(F, scenario=SC["pre"], river="Total")["particles"])
    V |= {"e_lo": bil(min(e)), "e_hi": bil(max(e))}   # range if every scenario leaves out the scans made before density separation
    for k, first in (("con", "Pajaro"), ("rat", "Salinas"), ("sup", "San Lorenzo"), ("int", "San Lorenzo")):   # rank order stated in the text
        assert max((r for r in F if r["scenario"] == SC[k] and r["river"] != "Total"), key=lambda r: float(r["particles"]))["river"] == first
    VOL = r2("flux_season_volume"); V["_vol"] = VOL
    for q, riv in K5.items(): r = pick(VOL, season="Season 1", river=riv); V[f"v_{q}"] = sig(float(r["volume_L"]) / 1e9, 3); V[f"v_{q}_above"] = sig(100 * float(r["volume_share_above_sampled_daily"]))
    V["v2_t"] = sig(float(pick(VOL, season="Season 2", river="Total")["volume_L"]) / 1e9, 3); r = pick(VOL, season="Season 1", river="Total"); V["v_hours"] = f"{int(r['n_hours']):,}"
    V["v_fill_sa"], V["v_fill_ca"] = (pick(VOL, season="Season 1", river=x)["hours_filled"] for x in ("Salinas", "Carmel")); assert int(V["v_fill_sa"]) + int(V["v_fill_ca"]) == int(r["hours_filled"])
    wy = {}                                        # share of water year 2024 (October to September) that passed from November to May
    for q, riv in RIV.items():
        with open(f"data_input/usgs/dv_{riv.replace(' ', '')}.csv") as f: d = {x["date"]: float(x["flow_cfs"]) for x in csv.DictReader(f)}
        y = {k: v for k, v in d.items() if "2023-10-01" <= k <= "2024-09-30"}; assert len(y) == 366; wy[q] = 100 * sum(v for k, v in y.items() if "2023-11-01" <= k <= "2024-05-31") / sum(y.values())
    V["wy"] = f"{min(wy.values()):.0f}-{max(wy.values()):.0f}"
    B = {r["component"]: r for r in r2("flux_season_budget")}; V["_bud2"] = B; V["bud_c"] = fx(100 * float(B["concentration"]["share_standalone_log_variance"]), 0)
    C = r2("flux_season_coverage"); g = lambda m, tot: [100 * float(r["coverage"]) for r in C if r["method"] == m and (r["river"] == "Total") == tot]
    for k, m, tot in (("ln1", "lognormal", False), ("lnt", "lognormal", True), ("pb1", "percentile_bootstrap", False), ("pbt", "percentile_bootstrap", True)): x = g(m, tot); V["cov_" + k] = f"{min(x):.0f}-{max(x):.0f}"
    # ---- censored concentrations
    S = r2("censored_summary"); V["_cen"] = S; names = {r["method"] for r in S}; V["_ros"] = next(n for n in names if "ROS" in n); V["_mle"] = next(n for n in names if "MLE" in n and "date" not in n.lower())
    lim = [r["limit"] for r in S if r["method"] == V["_ros"] and r["statistic"] == "mean"]; V["_lims"] = lim; g = lambda l, m, st: pick(S, limit=l, method=m, statistic=st)
    for k, m in (("ros", V["_ros"]), ("mle", V["_mle"])): r = g(lim[0], m, "mean"); V |= {f"{k}": sig(r["estimate"]), f"{k}_ci": ci(r["low95"], r["high95"]), f"{k}_x": sig(g(lim[1], m, "mean")["estimate"])}
    V["cz"], V["cm"] = sig(g(lim[0], "Substitute zero", "mean")["estimate"]), sig(g(lim[0], "Substitute limit", "mean")["estimate"])
    P = {r["comparison"]: float(r["p"]) for r in r2("censored_comparisons")}; V |= {"cp_riv": f"{P['rivers']:.2f}", "cp_sea": f"{P['seasons']:.2f}", "cp_dep": f"{P['depths']:.2f}", "cp_min": f"{min(P.values()):.2f}"}
    # ---- scans, dropped samples
    O = r2("open_items_effects"); V["_oe"] = O; o = lambda c, m: float(pick(O, case=c, metric=m)["estimate"])
    V |= {"fin_mean": sig(o("c", "mean_L")), "fin_med": sig(o("c", "median_L")), "fin_dec": f"{o('c', 'Carmel_2023-12-07_mean_L') + 1e-9:.2f}"}
    BP = {r["polymer"]: r for r in rows("blank_corrected_polymers")}; r = BP["poly(acrylamide/amid)s"]; V["bc_pa0"], V["bc_pa1"] = fx(r["percent"], 0), fx(r["corrected_percent"], 0)
    V["n_nob"] = str(sum(r["sample_type"] == "field blank" and r["has_particle_records"] == "FALSE" for r in r2("open_items_blanks")))
    ck = r2("independent_check_r2"); assert all(r["agrees"] == "True" for r in ck); V["check2"] = str(len(ck))
    return V

# ---- tables: (rows, column widths, options)
def main2(V):
    k4 = list(RIV); line = lambda k, n: [n] + [V[f"s_{k}_{r}"] for r in k4] + [f"{V[f's_{k}_t']} ({V[f's_{k}_t_ci']})"]
    out = [["", "San Lorenzo", "Pajaro", "Salinas", "Carmel", "Total (95% CI)"], ["Water discharged (billion L)"] + [V[f"v_{r}"] for r in k4] + [V["v_t"]], ["Water passing above the highest sampled daily flow (%)"] + [V[f"v_{r}_above"] for r in k4] + [V["v_t_above"]],
           ["Flux under different assumptions about concentration (billion particles)"]] + [line(k, SHOW[k]) for k in FAM1]
    out += [["Constant concentration with different treatment of blanks, the MDA, or recovery (billion particles)"]] + [line(k, SHOW[k]) for k in FAM2]
    return out, [3400, 1150, 950, 950, 950, 1960], {}

def volumes(V):
    import datetime as dt
    d = lambda s: "; ".join(f"{x.day} {x:%b}" for x in map(dt.date.fromisoformat, s.split(" | ")))
    out = [["River", "Water (billion L)", "Hours filled with daily means", "Highest sampled daily flow (m^{3} s^{-1})", "Water passing above that flow (%)", "Sampling dates"]]
    for s, lab in (("Season 1", "November 2023 to May 2024"), ("Season 2", "November 2024 to May 2025")):
        out.append([lab])
        for n in RIV.values(): r = pick(V["_vol"], season=s, river=n); out.append([n, sig(float(r["volume_L"]) / 1e9, 3), f"{int(r['hours_filled']):,}", sig(r["highest_sampled_daily_m3s"]), sig(100 * float(r["volume_share_above_sampled_daily"])), d(r["sampling_dates"])])
    return out, [1300, 1200, 1400, 1700, 1500, 2260], {}

def fluxci2(V):
    line = lambda k, n: [n] + [f"{V[f's_{k}_{r}']} ({V[f's_{k}_{r}_ci']})" for r in K5]
    out = [["Scenario", *RIV.values(), "Total"], ["Assumption about concentration"]] + [line(k, SHOW[k]) for k in FAM1] + [["Constant concentration, treatment of blanks, the MDA, or recovery"]] + [line(k, SHOW[k]) for k in FAM2]
    return out + [["Second season"], ["Constant, November 2024 to May 2025"] + [V[f"s_s2_{r}"] for r in K5]], [2260, 1380, 1400, 1400, 1400, 1520], {}

def budget2(V):
    b = V["_bud2"]["field_blanks"]; BLANK_RANGE = f"{100 * (1 - float(b['blank_multiplier_max'])):.0f}-{100 * (1 - float(b['blank_multiplier_min'])):.0f}"
    N = {"concentration": ("Concentration", "variation among sampling dates (log-normal)"), "field_blanks": ("Blanks", "subtraction of field blanks, lowering the mean concentration by " + BLANK_RANGE + "% (methods in Table S15)"), "aliquot_subsampling": ("Subsampling", "counting error in the analyzed part of a sample"),
         "gauge_discharge": ("Discharge", "±15% systematic error at each gauge"), "ungauged_area": ("Area below the gauge", "flow from none to all of the ungauged tributary area"), "all_together": ("All of the above", ""), "recovery_only": ("Recovery (not in the total)", "60-70% recovery at all sizes, from another study")}
    return [["Source", "What was varied", "Median", "95% range"]] + [[a, b, bil(V["_bud2"][k]["median_particles"]), f"{bil(V['_bud2'][k]['low95'])}-{bil(V['_bud2'][k]['high95'])}"] for k, (a, b) in N.items()], [2300, 4360, 1200, 1500], {}

def censored(V):
    S, L = V["_cen"], V["_lims"]; e = lambda r: f"{sig(float(r['estimate']) + 1e-9)} ({ci(r['low95'], r['high95'])})"; out = [["Method", "Mean (95% CI)", "Median (95% CI)"]]
    head = ["MDA from all nine field blanks (0.40 L^{-1}; 43 of 57 samples below)", "MDA without the two highest field blanks (0.077 L^{-1}; 19 of 57 samples below)", "MDA from the six laboratory blanks (0.92 L^{-1}; 50 of 57 samples below)"]
    for l, h, m in zip(L, head, ("0.40", "0.077", "0.92")):
        g = lambda me, st: pick(S, limit=l, method=me, statistic=st); assert h.split("(")[1].startswith(m) and abs(float(g("Substitute limit", "mean")["estimate"]) - float(g("Substitute zero", "mean")["estimate"])) > 0
        km = g("Reverse KM", "median"); below = km["estimate"] in ("NA", "")
        out += [[h], ["Counts as recorded", e(g("Recorded counts", "mean")), e(g("Recorded counts", "median"))],
                ["Kaplan-Meier", f"between {sig(g('Reverse KM', 'mean lower bound')['estimate'])} and {sig(g('Reverse KM', 'mean upper bound')['estimate'])}", f"below {m}" if below else e(km)],
                ["Regression on order statistics", e(g(V["_ros"], "mean")), e(g(V["_ros"], "median"))], ["Maximum likelihood, log-normal", e(g(V["_mle"], "mean")), e(g(V["_mle"], "median"))]]
    return out, [4200, 2580, 2580], {}

def scans(V):
    g = lambda c, m: pick(V["_oe"], case=c, metric=m); C = [("a", "All scans (used in the paper)"), ("b", "Without scans made before density separation"), ("c", "Only scans made after the last separation")]
    out = [["Result"] + [n for _, n in C]]; num = lambda m, f: [f(g(c, m)) for c, _ in C]
    slope = next(r["metric"] for r in V["_oe"] if "slope" in r["metric"]); flux = next(r["metric"] for r in V["_oe"] if "flux" in r["metric"].lower() and "total" in r["metric"].lower())
    est = lambda r: sig(float(r["estimate"]) + 1e-9); scale = 1 if float(g("a", flux)["estimate"]) < 1e6 else 1e9
    out += [["Particles"] + num("observed_particles", lambda r: f"{int(float(r['estimate'])):,}"), ["Mean concentration, microplastics L^{-1}"] + num("mean_L", est), ["Median concentration, microplastics L^{-1}"] + num("median_L", est),
            ["Mean, Carmel, microplastics L^{-1}"] + num("Carmel_mean_L", est), ["Mean, Carmel on 7 December 2023, microplastics L^{-1}"] + num("Carmel_2023-12-07_mean_L", est), ["Samples below the MDA (of 57)"] + num("n_below_field_MDA", lambda r: f"{int(float(r['estimate']))}")]
    out += [[f"{n[0].upper() + n[1:]} (%)"] + num(n, lambda r: fx(r["estimate"], 0)) for n in ("polypropylene", "polystyrene", "polyethylene", "polyamides", "polyesters")]
    out += [["Slope of the length distribution, a"] + num(slope, lambda r: fx(r["estimate"], 2)), ["Flux, November to May, constant concentration (billion particles)"] + num(flux, lambda r: sig(float(r["estimate"]) / scale))]
    return out, [3660, 1900, 1900, 1900], {}
