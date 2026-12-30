"""New tables for the R1 files, built from the exports. Each function returns (rows, column widths, options)."""
import collections
from values import rows, pick, sig, fx, ci, cis, bil, pct, pv, RIV, D
PN = {"poly(propylene)": "polypropylene", "polystyrenes (polyphenylethylenes, -methylstyrene)": "polystyrene", "poly(ethylene)": "polyethylene", "poly(acrylamide/amid)s": "polyamides",
      "poly(esters/ethers/diglycidylethers/terephthalates)s": "polyesters, incl. PET", "polyurethanes (isocyanates)": "polyurethanes", "polyhaloolefins (vinylhalides)": "polyhaloolefins, incl. PVC", "poly(tetrafluoroethylene)": "polytetrafluoroethylene",
      "polyacrylates (propenoates)": "polyacrylates", "cellulose derivatives (ether cellulose)": "cellulose derivatives"}
SC = [("a", "Constant concentration (main)"), ("b", "Constant, without Carmel samples of 7 December 2023"), ("pre", "Constant, without scans made before density separation"), ("preb", "Constant, without either"),
      ("c", "Only samples during or nearest the period"), ("d", "Rating curve"), ("e", "Supply-limited")]
ALT = [("p85", "85th percentile"), ("p95", "95th percentile"), ("old", "Fixed calendar windows")]
p_ = lambda p: pv(p).replace("= ", "")

def main1(V):
    t = [r for r in rows("table1", D) if r["basis"] == "main"]; fl = [r for r in rows("qaqc_flagged_samples") if r["blank_type"] == "field blank" and r["scenario"] == "all measured" and r["limit"] == "LOD" and r["basis"] == "subsampling corrected"]
    assert len(fl) == 57 and str(sum(float(x["conc_L"]) < V["_mda_L"] for x in fl)) == V["fb_mda_below"]; out = [["River", "Sample depth", "Samples", "Median, microplastics L^{-1}", "Mean, microplastics L^{-1}", "Samples below MDA", "Mean, blanks subtracted"]]
    for r in t:
        f = [x for x in fl if x["river"] == r["river"] and x["depth"] == r["depth"]]; assert len(f) == int(r["n_small"]); m = sum(float(x["conc_L"]) for x in f) / len(f)
        out.append([r["river"] if r["depth"] == "surface" else "", r["depth"], r["n_small"], f"{sig(r['small_median_L'])} ({sig(r['small_p25_L'])}-{sig(r['small_p75_L'])})", sig(m), str(sum(float(x["conc_L"]) < V["_mda_L"] for x in f)), sig(m - V["_bg"])])
    out.append(["All rivers", "both", "57", f"{V['conc_med']} ({V['conc_iqr']})", V["conc_mean"], V["fb_mda_below"], V["bc_mean"]])
    return out, [1300, 1250, 950, 2150, 1500, 1050, 1160], {"bold_rows": (9,)}

def main2(V):
    hd = ["", "San Lorenzo", "Pajaro", "Salinas", "Carmel", "Total (95% CI)"]; k4 = ("sl", "pa", "sa", "ca")
    tot = sum(float(pick(V["_fp"], river=RIV[k], percentile="90")["volume_L"]) for k in k4)
    out = [hd, ["Water discharged (billion L)"] + [V["vol_" + k] for k in k4] + [sig(tot / 1e9, 3)], ["Share of November-May discharge (%)"] + [V["sh_" + k] for k in k4] + [""], ["Flux in the first high-flow period (billion particles)"]]
    for k, n in SC: out.append([n] + [V[f"f_{k}_{r}"] for r in k4] + [f"{V[f'f_{k}_t']} ({V[f'f_{k}_t_ci']})"])
    out.insert(5, ["Constant, after subtracting field blanks"] + [V[f"bc_f_{r}"] for r in k4] + [f"{V['bc_f_t']} ({V['bc_f_t_ci']})"])
    out.append(["Other definitions of high flow, constant concentration (billion particles)"])
    for k, n in ALT: out.append([n] + [V[f"f_{k}_{r}"] for r in k4] + [f"{V[f'f_{k}_t']} ({V[f'f_{k}_t_ci']})"])
    return out, [3400, 1150, 950, 950, 950, 1960], {}

def ranges(V):
    return [["Number", "Particle length", "What it covers and assumes"],
     [f"Mean {V['conc_mean']} and median {V['conc_med']} microplastics L^{{-1}}", "115-480 µm", "57 samples of about 200 L from four rivers and two wet seasons; spectral match rated confident with correlation > 0.66; all scans kept; counts scaled for subsampling; not corrected for blanks or recovery"],
     ["Polymer shares", "115-480 µm", "Same particles; lower bounds for polymers denser than seawater; identifications not yet checked by hand"],
     [f"Slope {V['a_all']} (95% CI: {V['a_all_ci']})", "115-480 µm", "One power law within these limits; sampling dates, not particles, are the independent units"],
     [f"Flux {V['f_a_t']} billion (95% CI: {V['f_a_t_ci']} billion)", "115-480 µm", f"First high-flow period of 2023-2024 in each of four rivers ({V['sh_sl']}-{V['sh_ca']}% of November-May discharge); constant concentration equal to the first-season mean; passage of the gauges, with no retention or ungauged area; not corrected for blanks or recovery"],
     [f"Flux under other assumptions, {V['f_lo']}-{V['f_hi']} billion", "115-480 µm", "As above, with concentration from other sets of samples or from fitted curves"],
     [f"Illustration: {V['x_lim']} particles L^{{-1}}", "1-5000 µm", "Extrapolated, not measured; one power law from 1 to 5000 µm; the range comes from lower fitting limits of 100-200 µm and is not a confidence interval; tests on other data support extrapolation only to about 50 µm"],
     ["Counts of particles from the 500 µm sieve", "500-5000 µm", "Not used; identified by eye; similar to blanks"]], [2900, 1300, 5160], {}

def dates(V):
    import datetime as dt
    d = rows("sampling_dates"); out = [["River", "Season", "Dates", "Samples", "Sampling dates"]]
    for r in RIV.values():
        for s in ("Season 1", "Season 2"):
            x = {q["depth"]: q["dates"].split(" | ") for q in d if q["river"] == r and q["season"] == s}; al = sorted(set(x["surface"]) | set(x["subsurface"])); n = sum(len(v) for v in x.values()); L = []
            for a in al:
                t = dt.date.fromisoformat(a); w = [k for k in x if a in x[k]]; L.append(f"{t.day} {t:%b %Y}" + (f" ({w[0]} only)" if len(w) == 1 else ""))
            out.append([r if s == "Season 1" else "", s, str(len(al)), str(n), "; ".join(L)])
    tot = [sum(int(x[i]) for x in out[1:]) for i in (2, 3)]; assert tot == [30, 57], tot
    out.append(["All rivers", "", "30", "57", ""]); return out, [1300, 1100, 800, 1000, 5160], {"bold_rows": (9,)}

def recon(V):
    return [["Step", "Particles kept", "Removed at this step"], ["All records in the µFTIR particle export (river samples, blanks, spikes, and other samples)", V["n_all_raw"], ""],
     ["River-water samples", V["n_river_water"], "40,980"], ["Plastic (not mineral or natural organic matter)", V["n_plastic"], "27,437"], ["In the 57 river samples", V["n_sample_set"], "15"],
     ["Match rated confident", V["n_confident"], "497"], ["Correlation above 0.66", V["n_spectra_qc"], "1,204"], ["Length 115-480 µm", V["n_length_window"], f"4,117 ({V['n_below115']} shorter than 115 µm, {V['n_480_500']} of 480-500 µm, and {V['n_above500']} longer than 500 µm)"],
     ["Scaled to whole samples with the subsampling factor", "about " + V["n_corrected"], ""]], [4700, 1700, 2960], {}

def blanks(V):
    b = [r for r in rows("qaqc_blanks") if r["block"] == "blank inventory" and r["in_main_basis"] == "TRUE"]; assert len(b) == 15
    out = [["Blank", "Type", "Microplastics, 115-480 µm"]] + [[r["id"].replace("_", " "), "field" if r["blank_type"] == "field blank" else "laboratory", r["n_window"]] for r in b]
    return out, [5000, 1800, 2560], {}

def lod(V):
    out = [["Blanks", "n (with particles)", "Mean count (SD)", "Median (maximum)", "MDA (particles)", "MDA (L^{-1})", "River samples below MDA"]]
    for t, n, m in (("field blank", "Field", "Field, without the two highest"), ("lab blank", "Laboratory", "Laboratory, without the highest"), ("pooled", "All", None)):
        for r in V["_mda"]:
            if r["blank_type"] != t or (r["scenario"] != "all measured" and m is None): continue
            lab = n if r["scenario"] == "all measured" else m; md = float(r["median_count"])
            if r["scenario"] != "all measured": assert int(r["n_excluded"]) == (2 if t == "field blank" else 1)
            out.append([lab, f"{r['n_blanks']} ({r['n_positive']})", f"{sig(r['mean_count'])} ({sig(r['sd_count'])})", f"{md:g} ({r['max_count']})", fx(r["mda_count"], 0), sig(r["mda_L"]), f"{r['n_below']} of 57"])
    return out, [2200, 1150, 1300, 1300, 1100, 1050, 1260], {}

def blankeffect(V):
    out = [["Result", "As measured (used in the paper)", "Field blanks subtracted"], ["Mean concentration (microplastics L^{-1})"]]
    for r in V["_bc"]:
        out.append([{"Overall": "All rivers"}.get(r["group"], r["group"]), f"{sig(r['mean_L'])} ({ci(r['mean_low95_L'], r['mean_high95_L'])})" if r["group"] != "Overall" else f"{V['conc_mean']} ({V['conc_ci']})", f"{sig(r['corrected_mean_L'])} ({ci(r['corrected_low95_L'], r['corrected_high95_L'])})"])
    out += [["Median concentration, all rivers (microplastics L^{-1})", V["conc_med"], V["bc_med"]], ["Slope of the length distribution, a", f"{V['a_all']} ({V['a_all_ci']})", f"{V['bc_a']} ({V['bc_a_ci']})"], ["Polymer shares (%)"]]
    out += [[PN[r["polymer"]], fx(r["percent"], 0), fx(r["corrected_percent"], 0)] for r in V["_bp"][:5]]
    out.append(["Flux in the first high-flow period, constant concentration (billion particles)"])
    out += [[n, f"{V[f'f_a_{k}']} ({V[f'f_a_{k}_ci']})", f"{V[f'bc_f_{k}']} ({V[f'bc_f_{k}_ci']})"] for k, n in [("t", "Total")] + list(RIV.items())]
    return out, [4360, 2500, 2500], {}

def segur(V):
    return [["Step", "Published procedure", "This study", "Reason or effect"],
     ["Input", "Binned concentrations as reported by each study", "Lengths of <<n_spectra_qc>> quality-screened river particles in 5 µm bins", "Judgment: bin width. Widths of 10, 25, and 50 µm gave 100-510, 100-525, and 100-550 µm"],
     ["Unit of analysis", "One set of limits per size distribution", "One set for all rivers, depths, and shapes combined", "Departure: separate limits would make concentrations cover different sizes and not be comparable"],
     ["Weighting", "Concentrations", "Particle counts, not scaled for subsampling", "Judgment: the limits describe which particles the instrument detected"],
     ["Step 1: candidate bins", "Bins above a regression line through the whole cumulative distribution; none below the peak of the bin-normalized distribution or above 5000 µm", "Same; bins without particles left out", "Follows the published script, which receives no empty bins"],
     ["Step 2: final window", "Longest run of at least three adjacent bins with R^{2} ≥ 0.90; ties decided by R^{2}; all candidate bins if none qualifies", "Same", "Selected 115-480 µm; the fallback was not needed"],
     ["Slope", "From the regression on the cumulative distribution", "Not used; slopes come from the interval likelihood", "Departure: cumulative counts are correlated, and missing large particles steepen the slope"],
     ["Edges of the limits", "Bin edges", "Moved to the edges of measurement intervals (110-479 µm) for fitting", "Judgment: measured lengths take only certain values; the same 3,085 particles are included"],
     ["Fibers", "Same procedure for each shape", "Lower limit set to 200 µm for fibers", "Judgment: short fibers are poorly resolved with 25 µm pixels"],
     ["Uncertainty", "Limits treated as fixed", "Limits treated as fixed; lower limits of 100-200 µm tested", "No single lower limit is clearly correct (Fig. {{F:limits}}a)"]], [1500, 2700, 2500, 2660], {"size": 16}

def hindcast(V):
    out = [["Smallest size predicted (µm)", "Studies (distributions)", "Below the fitted range: predicted/measured, median (range)", "Within a factor of two", "All sizes from the new limit: predicted/measured, median (range)"]]
    for k in ("h50", "h20", "h5"):
        lo, hi = V[k + "_rng"].split("-"); out.append([lo if lo == hi else V[k + "_rng"], f"{V[k + '_n']} ({V[k + '_nd']})", f"{V[k + '_med']} ({V[k + '_min']}-{V[k + '_max']})", f"{V[k + '_in']} of {V[k + '_n']}", f"{V[k + '_tmed']} ({V[k + '_trng']})"])
    return out, [1700, 1500, 2360, 1300, 2500], {}

def large(V):
    g = [r for r in rows("qaqc_large_particles") if r["block"] == "group summary"]; out = [["Type", "n", "Total particles", "Mean", "Median (25th-75th percentile)", "Maximum"]]
    for t, n in (("river water", "River samples"), ("lab blank", "Laboratory blanks"), ("field blank", "Field blanks")):
        r = pick(g, sample_type=t); f = lambda x: f"{float(x):g}"; out.append([n, r["n_units"], r["total_particles"], fx(r["mean_count"], 1), f"{f(r['median_count'])} ({f(r['p25_count'])}-{f(r['p75_count'])})", f(r["max_count"])])
    return out, [2200, 900, 1500, 1100, 2560, 1100], {}

def rescaled(V):
    Z = rows("psd_rescaled"); out = [["Slopes", "Samples", "Target range (µm)", "Mean (95% CI)", "Median (95% CI)"]]
    def add(m, lab, river, rl, lo): r = pick(Z, method=m, estimator="atom_interval", river=river, target_lo_um=lo); out.append([lab, rl, f"{lo}-5000", f"{sig(r['mean_L'])} ({ci(r['mean_low95_L'], r['mean_high95_L'])})", f"{sig(r['median_L'])} ({ci(r['median_low95_L'], r['median_high95_L'])})"])
    for lo in ("50", "20", "10", "1"): add("Partially pooled weighted", "Partially pooled", "All rivers", "All rivers", lo)
    for n in RIV.values(): add("Partially pooled weighted", "Partially pooled", n, n, "1")
    add("River-specific weighted", "Separate for each river", "All rivers", "All rivers", "1"); add("Pooled weighted", "One slope", "All rivers", "All rivers", "1"); add("Pooled unweighted", "One slope, not weighted for subsampling", "All rivers", "All rivers", "1")
    return out, [2700, 1300, 1500, 1960, 1900], {}

def stability(V):
    leg = {(r["scenario"], r["window_lo"], r["window_hi"], r["bin_um"]): r["mean_L"] for r in rows("psd_stability") if r["method"].startswith("Legacy") and r["river"] == "All rivers"}
    out = [["Limits (µm)", "Particles", "Measured mean", "Mean, 1-5000 µm (95% CI)", "Median, 1-5000 µm", "Mean, continuous likelihood"]]; last = None
    names = {"Lower limit": "Lower limit varied", "Upper limit": "Upper limit varied", "Segur bin width": "Limits selected with other bin widths"}
    for r in V["_stab"]:
        if r["scenario"] == "Upper limit" and int(float(r["window_hi"])) % 50 and r["window_hi"] != "480": continue
        if r["scenario"] != last: out.append([names[r["scenario"]]]); last = r["scenario"]
        l = leg.get((r["scenario"], r["window_lo"], r["window_hi"], r["bin_um"])); lab = f"{r['window_lo']}-{r['window_hi']}" + (f" ({r['bin_um']} µm bins)" if r["scenario"].startswith("Segur") else "")
        out.append([lab, f"{int(float(r['n_particles'])):,}", sig(r["mean_measured_L"]), f"{sig(r['mean_L'])} ({ci(r['mean_low95_L'], r['mean_high95_L'])})", sig(r["median_L"]), sig(l) if l and l != "NA" else ""])
    return out, [2000, 1050, 1250, 2560, 1300, 1200], {}

def effects(V):
    P = rows("effect_power"); Q = [r for r in rows("effect_equivalence") if r["analysis"] == "date-aware"]; out = [["Comparison", "Ratio (95% CI)", "Adjusted 95% CI", "Smallest detectable ratio", "Equivalent within 2-fold", "Equivalent within 3-fold"]]
    for r in V["_eff"]:
        m = [x for x in P if x["contrast"] == r["contrast"]][0]; e = {b: pick(Q, contrast=r["contrast"], bound_factor=b) for b in ("2", "3")}
        adj = f"{ci(r['tukey_ci_low'], r['tukey_ci_high'])}" if r["tukey_ci_low"] not in ("", "NA") else ""
        out.append([r["contrast"][0].upper() + r["contrast"][1:], f"{sig(r['ratio'])} ({ci(r['ci_low'], r['ci_high'])})", adj, sig(m["minimum_detectable_ratio"])] + [("yes" if e[b]["equivalent"] == "TRUE" else "no") + f" (P {pv(e[b]['p_tost'])})" for b in ("2", "3")])
    return out, [2100, 1700, 1300, 1300, 1480, 1480], {}

def cq(V):
    M = V["_cq"]; out = [["Unit", "River", "Season", "Also adjusted for", "n", "Slope (95% CI)", "P"]]
    un = {"date, fixed river": ("Date mean", "fixed"), "date, random river": ("Date mean", "random"), "sample, fixed river and random date": ("Sample", "fixed"), "sample, random river and date": ("Sample", "random")}
    adj = {"q only": "–", "+ limb": "rising or falling", "+ phase": "before or after first high flow", "+ limb + phase": "both"}
    rs = sorted(M, key=lambda r: (r["primary"] != "TRUE", r["season"] != "Both seasons", list(un).index(r["model"]), list(adj).index(r["adjustment"]) if r["adjustment"] in adj else 9))
    for r in rs:
        if r["season"] != "Both seasons" and not (r["model"].startswith("date") and r["model"].endswith("fixed river")): continue
        a = adj.get(r["adjustment"]) or "– (scans before density separation excluded)"
        out.append([*un[r["model"]], r["season"].replace("Both seasons", "Both").replace("Season ", ""), a, r["n"], f"{fx(r['b'], 2)} ({cis(r['low95'], r['high95'])})", p_(r["p"])])
    return out, [1150, 900, 850, 2900, 500, 2360, 700], {}

def periods(V):
    import datetime as dt
    out = [["River", "Threshold (m^{3} s^{-1})", "Start", "End", "Hours", "Water (billion L)", "Share of Nov-May discharge (%)", "Sampling dates in the period"]]
    f = lambda s: (lambda t: f"{t.day} {t:%b %Y} {t:%H:%M}")(dt.datetime.strptime(s[:19], "%Y-%m-%dT%H:%M:%S")); g = lambda s: "; ".join(f"{dt.date.fromisoformat(x).day} {dt.date.fromisoformat(x):%b}" for x in s.split(" | ")) if s else "none"
    for p in ("90", "85", "95"):
        out.append([f"{p}th percentile"])
        for n in RIV.values(): r = pick(V["_fp"], river=n, percentile=p); out.append([n, sig(r["threshold_m3s"]), f(r["onset"]), f(r["end"]), f"{int(r['hours']):,}", sig(float(r["volume_L"]) / 1e9), sig(100 * float(r["season_discharge_share"])), g(r["sampling_dates"])])
    return out, [1150, 1100, 1450, 1450, 750, 950, 1160, 1350], {}

def fluxci(V):
    k5 = ("sl", "pa", "sa", "ca", "t"); out = [["Scenario", "San Lorenzo", "Pajaro", "Salinas", "Carmel", "Total"]]
    for k, n in SC + ALT: out.append([n] + [f"{V[f'f_{k}_{r}']} ({V[f'f_{k}_{r}_ci']})" for r in k5])
    return out, [2660, 1300, 1300, 1350, 1350, 1400], {}

def budget(V):
    N = {"concentration": ("Concentration", "variation among sampling dates (log-normal)"), "field_blanks": ("Blanks", "subtraction of field blanks, lowering concentration by 15-29%"), "aliquot_subsampling": ("Subsampling", "counting error in the analyzed part of a sample"),
         "gauge_discharge": ("Discharge", "±15% systematic error at each gauge"), "ungauged_area": ("Area below the gauge", "flow from none to all of the ungauged tributary area"), "all_together": ("All of the above", ""), "recovery_only": ("Recovery (not in the total)", "60-70% recovery at all sizes, from another study")}
    out = [["Source", "What was varied", "Median", "95% range"]]
    for k, (a, b) in N.items(): r = V["_bud"][k]; out.append([a, b, bil(r["median_particles"]), f"{bil(r['low95'])}-{bil(r['high95'])}"])
    return out, [2300, 4360, 1200, 1500], {}

def poly(V):
    P = [r for r in rows("polymer_composition", D) if r["basis"] == "main"]; types = sorted({r["sample_type"] for r in P}); fb = [t for t in types if "field" in t][0]; lb = [t for t in types if "lab" in t and "field" not in t][0]; B = rows("qaqc_blank_polymers")
    out = [["Polymer type", "River particles", "% of river particles", "Mean % per river sample", "Mean % per field blank", "Mean % per laboratory blank", "Field blanks with it", "Laboratory blanks with it"]]
    f = lambda r: f"{fx(r['mean_percent'], 1)} ({fx(r['ci_low_percent'], 1)}-{fx(r['ci_high_percent'], 1)})"
    for r in sorted([r for r in P if r["sample_type"] == "river water"], key=lambda r: -float(r["pooled_count"])):
        if float(r["pooled_count"]) == 0: continue
        a = [pick(P, sample_type=t, polymer=r["polymer"]) for t in (fb, lb)]; n = [pick(B, blank_type=t, polymer=r["polymer"])["n_blanks_with_polymer"] for t in ("field blank", "lab blank")]
        out.append([PN.get(r["polymer"], r["polymer"]), f"{int(float(r['pooled_count'])):,}", fx(r["pooled_percent"], 1), f(r), f(a[0]), f(a[1])] + n)
    return out, [2000, 850, 900, 1350, 1350, 1350, 760, 800], {"size": 16}
