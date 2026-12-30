"""Every new number in the R1 text, read from the exports. Text refers to them as <<name>>."""
import csv, math, os
D = "data_output/manuscript/"; R1 = D + "revision1/"
RIV = {"sl": "San Lorenzo", "pa": "Pajaro", "sa": "Salinas", "ca": "Carmel"}

def rows(name, base=R1):
    with open(base + name + ".csv", encoding="utf-8-sig") as f: return list(csv.DictReader(f))
def pick(rs, **kw):
    out = [r for r in rs if all(r.get(k) == v for k, v in kw.items())]
    assert len(out) == 1, (kw, len(out)); return out[0]
def sig(x, n=2):
    """n significant figures, plain notation, thousands separators, trailing zeros kept (0.80, 1.0)."""
    x = float(x)
    if x == 0: return "0"
    d = n - 1 - math.floor(math.log10(abs(x))); y = round(x, d); d = n - 1 - math.floor(math.log10(abs(y)))
    return f"{y:,.{max(d, 0)}f}"
def fx(x, d): return f"{float(x):,.{d}f}".replace("-0.00", "0.00") if float(x) == 0 else f"{float(x):,.{d}f}"
def pv(p): p = float(p); return "< 0.001" if p < .001 else (f"= {p:.2f}" if p >= .01 else f"= {p:.3f}")
def bil(x): return sig(float(x) / 1e9)
def pct(x, d=0): return f"{100 * float(x):.{d}f}"
def ci(lo, hi, f=sig): return f"{f(lo)}-{f(hi)}"
def cis(lo, hi, d=2): return f"{fx(lo, d)} to {fx(hi, d)}"

def build():
    V = {}
    # ---- counts
    rec = {r["step"]: r for r in rows("qaqc_reconciliation") if r["step"]}
    for k in ("all_raw", "river_water", "plastic", "sample_set", "confident", "spectra_qc", "length_window", "legacy_plastic", "legacy_qc_pass",
              "legacy_confident_low_correlation", "legacy_possible", "restored_plastic", "restored_qc_pass"): V["n_" + k] = f"{int(float(rec[k]['n_rows'])):,}"
    V["n_plastic_set"] = V["n_sample_set"]; V["n_possible"] = f"{int(float(rec['confident']['n_removed'])):,}"; V["n_lowcor"] = f"{int(float(rec['spectra_qc']['n_removed'])):,}"
    V["n_corrected"] = sig(rec["subsampling_corrected"]["particle_total"])
    lc = {r["length_class"]: r["n_rows"] for r in rows("qaqc_reconciliation") if r["block"] == "QC by length"}
    V["n_below115"] = f"{int(lc['<115 um']):,}"; V["n_480_500"] = lc["[480,500] um"]; V["n_above500"] = lc[">500 um"]
    # ---- concentrations
    cs = rows("concentration_summary", D); o = pick(cs, basis="main", grouping="overall", group="Overall"); V["conc_mean"] = fx(o["mean_L"], 2); V["conc_med"] = sig(float(o["median_L"]) + 1e-9); V["conc_iqr"] = ci(o["p25_L"], o["p75_L"])
    ic = {r["quantity"]: r for r in rows("independent_check")}; V["check_n"] = str(sum(r["agrees"] in ("True", "False") for r in ic.values())); V["check_ok"] = str(sum(r["agrees"] == "True" for r in ic.values()))
    V["conc_ci"] = ci(ic["Concentration / Overall / mean 95% CI low (particles/L)"]["python_value"], ic["Concentration / Overall / mean 95% CI high (particles/L)"]["python_value"])
    for k, n in RIV.items():
        r = pick(cs, basis="main", grouping="river", group=n); V[f"conc_{k}"] = sig(r["mean_L"])
    dr = rows("qaqc_dropped_samples"); r = [x for x in dr if x["group"] == "Overall" and x["n_samples"] == "59"][0]; V["conc59_mean"], V["conc59_med"] = sig(r["mean_concentration_L"]), sig(r["median_concentration_L"])
    ver = rows("qaqc_verification_design"); V["ver_n"] = str(sum(int(r["n_drawn"]) for r in ver)); V["ver_per"] = ver[0]["n_drawn"]; V["ver_hw"] = pct(ver[0]["wilson_95_half_width"])
    # ---- blanks and detection limits
    b = [r for r in rows("qaqc_blanks") if r["block"] == "blank statistics"]
    for k, n in (("fb", "field blank"), ("lb", "lab blank"), ("pb", "pooled")):
        r = pick(b, blank_type=n, scenario="all measured"); V |= {f"{k}_n": r["n_blanks"], f"{k}_pos": r["n_positive"], f"{k}_mean": sig(r["mean_count"]), f"{k}_med": sig(r["median_count"], 1) if float(r["median_count"]) == int(float(r["median_count"])) else r["median_count"], f"{k}_max": r["max_count"]}
        V[f"{k}_sd"] = sig(r["sd_count"])
    bs = rows("blank_sensitivity", D); V["_blank_rows"] = bs
    x = [float(r["corrected_mean_L"]) for r in bs if r["grouping"] == "overall" and r["basis"] == "main"]; V["bs_rng"] = ci(min(x), max(x))
    # ---- SWB-MP1-rev1 minimum detectable amount and blank subtraction (R/blank_correction.R)
    MD = rows("blank_mda"); V["_mda"] = MD
    for k, n in (("fb", "field blank"), ("lb", "lab blank"), ("pb", "pooled")):
        r = pick(MD, blank_type=n, scenario="all measured"); x = [q for q in MD if q["blank_type"] == n and q["scenario"] != "all measured"][0]
        V |= {f"{k}_mda": sig(r["mda_L"]), f"{k}_mdan": fx(r["mda_count"], 0), f"{k}_mda_below": r["n_below"], f"{k}_mda_x": sig(x["mda_L"]), f"{k}_mda_xk": x["n_blanks"], f"{k}_mda_xbelow": x["n_below"], f"{k}_mda_zero": sig(r["mean_replace_zero_L"]), f"{k}_mda_full": sig(r["mean_replace_mda_L"])}
    V["_mda_L"] = float(pick(MD, blank_type="field blank", scenario="all measured")["mda_L"])
    BC = rows("blank_corrected_concentration"); V["_bc"] = BC; o = pick(BC, group="Overall"); V["_bg"] = float(o["background_L"])
    V |= {"bc_mean": sig(o["corrected_mean_L"]), "bc_ci": ci(o["corrected_low95_L"], o["corrected_high95_L"]), "bc_med": sig(o["corrected_median_L"]), "bc_pct": fx(o["blank_percent"], 0), "bc_bg": sig(o["background_L"])}
    rp = [float(r["blank_percent"]) for r in BC if r["group"] != "Overall"]; V["bc_rpct"] = f"{min(rp):.0f}-{max(rp):.0f}"
    V["bc_rank_p"] = f"{min(float(r['p']) for r in rows('blank_rank_tests')):.2f}"
    r = rows("blank_corrected_slope")[0]; V |= {"bc_a": fx(r["corrected_slope"], 2), "bc_a_ci": cis(r["corrected_low95"], r["corrected_high95"])}
    BP = rows("blank_corrected_polymers"); V["_bp"] = BP; big = BP[:5]; assert big[0]["polymer"] == "poly(propylene)"
    V |= {"bc_pp0": fx(big[0]["percent"], 0), "bc_pp1": fx(big[0]["corrected_percent"], 0), "bc_pmax": sig(max(abs(float(r["corrected_percent"]) - float(r["percent"])) for r in BP[1:]))}
    BF = rows("blank_corrected_flux"); V["_bf"] = BF
    for k, n in (RIV | {"t": "Total"}).items(): r = pick(BF, scenario="a: season 1 constant", percentile="90", river=n); V[f"bc_f_{k}"], V[f"bc_f_{k}_ci"] = bil(r["corrected_particles"]), f"{bil(r['corrected_low95'])}-{bil(r['corrected_high95'])}"
    lr = {r["set"]: r for r in rows("particle_length_range")}; x = lr["quality-screened river particles"]; assert x["n"] == rec["spectra_qc"]["n_rows"].split(".")[0]
    V["len_min"], V["len_max"] = fx(x["min_um"], 0), fx(float(x["max_um"]) / 1000, 1)
    # ---- density separation, protocol
    ex = [r for r in rows("qaqc_exclude_preds") if r["block"] == "concentration"]; sc = sorted({r["scenario"] for r in ex}); V["_ex_sc"] = sc
    pre = [s for s in sc if s != "All scans" and "blank" not in s.lower()][0]; x = pick(ex, scenario=pre, group="Overall"); V["pre_mean"], V["pre_med"] = sig(x["mean_concentration_L"]), sig(x["median_concentration_L"])
    V["pre_n"] = str(3085 - int(x["n_window"])); V["pre_ca"] = sig(pick(ex, scenario=pre, group="Carmel")["mean_concentration_L"])
    V["ca7dec"] = sig(pick(ex, scenario="All scans", group="Carmel 2023-12-07")["mean_concentration_L"]); V["ca7dec_pre"] = sig(pick(ex, scenario=pre, group="Carmel 2023-12-07")["mean_concentration_L"])
    bl = [s for s in sc if "blank" in s.lower()]; V["preb_mean"] = sig(pick(ex, scenario=bl[0], group="Overall")["mean_concentration_L"]) if bl else "?"
    ds = [r for r in rows("qaqc_density_separation") if r["block"] == "paired summary"][0]; V |= {"ds_before": pct(ds["dense_share_before"]), "ds_after": pct(ds["dense_share_after"]), "ds_diff": fx(100 * float(ds["after_minus_before_dense_share"]), 1), "ds_ci": cis(100 * float(ds["ci95_low"]), 100 * float(ds["ci95_high"]), 0)}
    pr = [r for r in rows("qaqc_protocol") if r["block"] == "date-level regression"]
    x = pick(pr, metric="log10 concentration (particles/L)", adjustment="River and season"); V |= {"prot_ratio": sig(10 ** float(x["estimate_subsampled_minus_whole"])), "prot_ci": ci(10 ** float(x["ci_low"]), 10 ** float(x["ci_high"])), "prot_p": pv(x["p_value"]), "prot_pmin": f"{min(float(r['p_BH_within_polymer_tests']) for r in pr if r['p_BH_within_polymer_tests'] and r['adjustment'] == 'River and season'):.2f}"}
    # ---- 500-5000 um
    lp = [r for r in rows("qaqc_large_particles") if r["block"] == "group summary"]
    for k, n in (("lr", "river water"), ("lf", "field blank"), ("ll", "lab blank")):
        r = pick(lp, sample_type=n); V |= {f"{k}_n": r["n_units"], f"{k}_tot": r["total_particles"], f"{k}_mean": fx(r["mean_count"], 1), f"{k}_med": sig(r["median_count"], 2 if "." in r["median_count"] else 1)}
    vs = [r for r in rows("qaqc_large_particles") if r["block"] == "river versus blanks"]; V["lb_p_l"] = pv(pick(vs, sample_type="lab blank")["wilcoxon_sample_p"]); V["lb_p_f"] = pv(pick(vs, sample_type="field blank")["wilcoxon_sample_p"]); V["lb_sub"] = fx(pick(vs, sample_type="pooled blanks")["mean_count_after_subtraction"], 1)
    # ---- effect sizes
    E = [r for r in rows("effect_ratios") if r["analysis"] == "date-aware"]; V["_eff"] = E
    def er(c): r = pick(E, contrast=c); return sig(r["ratio"]), ci(r["ci_low"], r["ci_high"])
    names = [r["contrast"] for r in E]; V["_effn"] = names
    riv = [r for r in E if r["term"] == "river"]; V["riv_rmin"], V["riv_rmax"] = sig(min(float(r["ratio"]) for r in riv)), sig(max(float(r["ratio"]) for r in riv)); V["riv_cimin"], V["riv_cimax"] = sig(min(float(r["ci_low"]) for r in riv)), sig(max(float(r["ci_high"]) for r in riv))
    for k, t in (("sea", "season"), ("dep", "depth")):
        r = [x for x in E if x["term"] == t][0]; V[f"{k}_r"], V[f"{k}_ci"], V[f"{k}_p"] = sig(r["ratio"]), ci(r["ci_low"], r["ci_high"]), pv(r["p_two_sided"])
    P = rows("effect_power"); om = [r for r in P if r["term"] == "river_omnibus"]; V["mdr_riv"] = f"{min(float(r['minimum_detectable_ratio']) for r in om):.1f}-{max(float(r['minimum_detectable_ratio']) for r in om):.1f}"
    V["pow2"] = pct(om[0]["power_at_twofold"]); V["dates2"] = om[0]["dates_per_river_for_twofold"]; V["riv_F"] = fx(om[0]["observed_f"], 2); V["riv_P"] = fx(om[0]["observed_p"], 2); V["riv_df"] = om[0]["df2"]
    for k, t in (("sea", "season"), ("dep", "depth")): V[f"mdr_{k}"] = sig([r for r in P if r["term"] == t][0]["minimum_detectable_ratio"])
    Q = rows("effect_equivalence")
    for k, t in (("sea", "season"), ("dep", "depth")): V[f"eq3_{k}"] = pv([r for r in Q if r["analysis"] == "date-aware" and r["term"] == t and r["bound_factor"] == "3"][0]["p_tost"])
    V["icc"] = fx(E[0]["mixed_icc"], 2)
    bu = rows("effect_buoyancy")[0]; V |= {"bu_s": fx(bu["surface_percent"], 0), "bu_d": fx(bu["subsurface_percent"], 0), "bu_diff": fx(bu["difference_pp"], 1), "bu_ci": cis(bu["difference_ci_low_pp"], bu["difference_ci_high_pp"], 0), "bu_mdd": fx(bu["minimum_detectable_difference_pp"], 0), "bu_n": bu["n_paired_dates"], "bu_p": pv(bu["p_two_sided"])}
    pp = [r for r in rows("effect_polymers") if r["polymer"] == "polypropylene" and r["numerator"] == "San Lorenzo" and r["denominator"] == "Carmel"][0]; V["pp_d"] = fx(pp["difference_pp"], 0); V["pp_ci"] = cis(pp["simultaneous_ci_low_pp"], pp["simultaneous_ci_high_pp"], 0)
    # ---- slopes
    S = rows("psd_slopes"); V["_slopes"] = S
    def sl(river, shape): return pick(S, estimator="atom_interval", weighting="weighted", river=river, shape=shape)
    allr = [r["river"] for r in S if r["shape"] == "all" and r["river"] not in RIV.values()][0]; V["_allr"] = allr
    for k, sh in (("all", "all"), ("fr", "fragment"), ("fi", "fiber")): r = sl(allr, sh); V[f"a_{k}"], V[f"a_{k}_ci"] = fx(r["slope"], 2), cis(r["low95"], r["high95"]); V[f"a1_{k}"], V[f"a1_{k}_ci"] = fx(r["slope"], 1), cis(r["low95"], r["high95"], 1)
    for k, n in RIV.items(): r = sl(n, "all"); V[f"a_{k}"], V[f"a_{k}_ci"], V[f"as_{k}"], V[f"as_{k}_ci"] = fx(r["slope"], 2), cis(r["low95"], r["high95"]), fx(r["shrunk_slope"], 2), cis(r["shrunk_low95"], r["shrunk_high95"])
    H = rows("psd_heterogeneity"); h = [r for r in H if r["estimator"] == "atom_interval" and r["weighting"] == "weighted"]; d = [r for r in h if "sandwich" in r["method"]][0]; pi = [r for r in h if "independence" in r["method"]][0]; pe = [r for r in h if "permutation" in r["method"]][0]
    V |= {"Q": fx(d["Q"], 1), "Q_p": pv(d["p"]), "Qi": fx(pi["Q"], 1), "Qi_p": pv(pi["p"]), "perm_p": pv(pe["p"]), "tau2": fx(d["tau2"], 3), "I2": fx(d["I2_pct"], 0), "nperm": f"{int(pe['n_permutations']):,}"}
    dp = [r for r in rows("psd_depth") if r["depth"] == "surface - subsurface" and r["estimator"] == "atom_interval" and r["weighting"] == "weighted"][0]; V |= {"dd": fx(dp["slope"], 2), "dd_ci": cis(dp["low95"], dp["high95"]), "dd_p": pv(dp["p"]), "dd_mde": fx(dp["mde_80"], 1)}
    for t in ("surface", "subsurface"): V["a_" + t] = fx([r for r in rows("psd_depth") if r["depth"] == t and r["estimator"] == "atom_interval" and r["weighting"] == "weighted"][0]["slope"], 2)
    g = rows("psd_gof"); r = [x for x in g if x["river"] == allr][0] if any(x["river"] == allr for x in g) else g[-1]; V |= {"gof_p": pv(r["p"]), "gof_d": fx(100 * float(r["max_cdf_difference"]), 1), "gof_x": fx(r["size_at_max_um"], 0)}
    sm = {r["estimator"]: r["selection_mean_rmse"] for r in rows("psd_simulation") if r["weighting"] == "weighted"}; V |= {"rm_a": fx(sm["atom_interval"], 2), "rm_c": fx(sm["continuous"], 2), "rm_p": fx(sm["pixel_interval"], 2)}
    # ---- rescaled
    Z = rows("psd_rescaled")
    def rz(m, river="All rivers", lo="1"): return pick(Z, method=m, estimator="atom_interval", river=river, target_lo_um=lo)
    mn = sorted({r["method"] for r in Z}); V["_methods"] = mn; pp_ = [m for m in mn if m.startswith("Partially")][0]; rs_ = [m for m in mn if m.startswith("River")][0]
    r = rz(pp_); V |= {"x_mean": sig(r["mean_L"]), "x_ci": ci(r["mean_low95_L"], r["mean_high95_L"]), "x_med": sig(r["median_L"]), "x_medci": ci(r["median_low95_L"], r["median_high95_L"]), "x_b10": pct(r["share_below_10"])}
    for lo in ("10", "20", "50"): r = rz(pp_, lo=lo); V[f"x{lo}"], V[f"x{lo}_ci"] = sig(r["mean_L"]), ci(r["mean_low95_L"], r["mean_high95_L"])
    for k, m in (("rs", rs_), ("pw", "Pooled weighted"), ("pu", "Pooled unweighted")): r = rz(m); V[f"x_{k}"], V[f"x_{k}_ci"] = sig(r["mean_L"]), ci(r["mean_low95_L"], r["mean_high95_L"])
    for k, n in RIV.items(): r = rz(pp_, n); V[f"x_{k}"], V[f"x_{k}_ci"] = sig(r["mean_L"]), ci(r["mean_low95_L"], r["mean_high95_L"])
    st = [r for r in rows("psd_stability") if r["scenario"] == "Lower limit" and r["method"] == pp_ and r["river"] == "All rivers" and r["estimator"] == "atom_interval"]; m = [float(r["mean_L"]) for r in st]; V["x_lim"] = ci(min(m), max(m)); V["_stab"] = [r for r in rows("psd_stability") if r["method"] == pp_ and r["river"] == "All rivers" and r["estimator"] == "atom_interval"]
    up = [r for r in rows("psd_stability") if r["scenario"] == "Upper limit" and r["method"] == pp_ and r["river"] == "All rivers" and r["estimator"] == "atom_interval"]; V["x_up"] = ci(min(float(r["mean_L"]) for r in up), max(float(r["mean_L"]) for r in up)) if up else "?"
    # ---- tests of the extrapolation (R/psd_extrapolation.R)
    XS = rows("extrapolation_summary"); V["_xs"] = XS; XH = {r["reach"]: r for r in rows("extrapolation_hindcast_summary")}; V["_xh"] = XH
    sh = "Separate slopes for fragments and fibers"
    for lo in ("1", "50"):
        r = pick(XS, method=sh, target_lo_um=lo); V[f"xs{lo}_rng"] = ci(r["min_L"], r["max_L"]); V[f"xs{lo}"] = sig(r["at_limit_L"])
    r = pick(XS, method="All choices", target_lo_um="50"); V["xa50"] = ci(r["min_L"], r["max_L"])
    fold = [float(pick(XS, method="All choices", target_lo_um=t)["fold"]) for t in ("50", "1")]; V["xa50_fold"], V["xa1_fold"] = sig(fold[0]), sig(fold[1])
    for k, b in (("h50", "1.5 to 2.5"), ("h20", "2.5 to 6.5"), ("h5", "above 6.5")):
        r = XH[b]; V |= {f"{k}_n": r["n_studies"], f"{k}_med": sig(r["median_ratio"]), f"{k}_min": sig(r["min_ratio"]), f"{k}_max": sig(r["max_ratio"]), f"{k}_in": r["n_within_2x"], f"{k}_nd": r["n_distributions"], f"{k}_rng": f"{fx(r['lowest_um'], 0)}-{fx(r['highest_um'], 0)}", f"{k}_tmed": sig(r["total_median"]), f"{k}_trng": f"{sig(r['total_min'])}-{sig(r['total_max'])}"}
    V["hc_lit"] = str(len({r["study"] for r in rows("extrapolation_literature")})); V["hc_nd"] = str(len({r["PSD_ID"] for r in rows("extrapolation_literature")}))
    ds_ = [r for r in rows("extrapolation_dutch") if r["site"] != "All samples" and r["target_lo_um"] == "50"]; V["hd_n"] = str(len(ds_)); V["hd_in"] = str(sum(.5 <= float(r["ratio"]) <= 2 for r in ds_)); V["hd_med"] = sig(sorted(float(r["ratio"]) for r in ds_)[len(ds_) // 2 - 1] * .5 + sorted(float(r["ratio"]) for r in ds_)[len(ds_) // 2] * .5)
    lv = rows("psd_leave_one_river"); V["x_nopa"] = sig(pick(lv, river_omitted="Pajaro")["mean_L"]); V["x_pashare"] = pct(pick(lv, river_omitted="Pajaro")["share_of_overall_mean"])
    ps = [r for r in rows("psd_sensitivity") if r["river"] == "All rivers" and r["scenario"].startswith("Exclude")][0]; V["x_pre"] = sig(ps["mean_L"]); V["x_pre_ci"] = ci(ps["mean_low95_L"], ps["mean_high95_L"])
    # ---- flow, flux
    FP = [r for r in rows("flux_periods") if r["season"] == "Season 1"]; V["_fp"] = FP
    for k, n in RIV.items(): r = pick(FP, river=n, percentile="90"); V[f"sh_{k}"] = sig(100 * float(r["season_discharge_share"])); V[f"vol_{k}"] = sig(float(r["volume_L"]) / 1e9); V[f"hrs_{k}"] = f"{int(r['hours']):,}"; V[f"thr_{k}"] = sig(r["threshold_m3s"])
    vol = {k: float(pick(FP, river=n, percentile="90")["volume_L"]) for k, n in RIV.items()}; V["volshare"] = pct((vol["sa"] + vol["ca"]) / sum(vol.values()))
    F = rows("flux_scenarios"); V["_flux"] = F
    tags = {"a": ("a: season 1 constant", "90"), "b": ("b: Carmel Dec 7 omitted", "90"), "c": ("c: event or nearest date", "90"), "d": ("d: rating curve capped", "90"), "e": ("e: supply limited", "90"), "p85": ("a: season 1 constant", "85"), "p95": ("a: season 1 constant", "95"), "old": ("a: season 1 constant", "previous window")}
    names = sorted({r["scenario"] for r in F}); preA = [n for n in names if n.startswith("p90 constant") and "Carm" not in n][0]; preB = [n for n in names if n.startswith("p90 constant") and "Carm" in n][0]; tags |= {"pre": (preA, "90"), "preb": (preB, "90")}; V["_tags"] = tags
    for k, (s, p) in tags.items():
        for rk, rn in (RIV | {"t": "Total"}).items(): r = pick(F, scenario=s, percentile=p, river=rn); V[f"f_{k}_{rk}"], V[f"f_{k}_{rk}_ci"] = bil(r["particles"]), f"{bil(r['low95'])}-{bil(r['high95'])}"
    V["f_lo"], V["f_hi"] = sig(min(float(pick(F, scenario=tags[k][0], percentile="90", river="Total")["particles"]) for k in "bcde") / 1e9), sig(max(float(pick(F, scenario=tags[k][0], percentile="90", river="Total")["particles"]) for k in "bcde") / 1e9)
    V["ca_first"] = pct(pick(F, scenario=tags["a"][0], percentile="90", river="Carmel")["probability_first"]); V["sa_first_b"] = pct(pick(F, scenario=tags["b"][0], percentile="90", river="Salinas")["probability_first"])
    C = rows("flux_coverage"); g = lambda m, riv: [float(r["coverage"]) for r in C if r["method"] == m and ((r["river"] == "Total") == (riv == "Total"))]
    V["cov_b"] = f"{100 * min(g('percentile_bootstrap', '')):.0f}-{100 * max(g('percentile_bootstrap', '')):.0f}"; V["cov_bt"] = f"{100 * min(g('percentile_bootstrap', 'Total')):.0f}-{100 * max(g('percentile_bootstrap', 'Total')):.0f}"
    V["cov_l"] = f"{100 * min(g('lognormal', '')):.0f}-{100 * max(g('lognormal', '')):.0f}"; V["cov_lt"] = f"{100 * sum(g('lognormal', 'Total')) / len(g('lognormal', 'Total')):.0f}"
    U = {r["component"]: r for r in rows("flux_uncertainty_budget")}; V["_bud"] = U; V["bud_conc"] = pct(U["concentration"]["share_standalone_log_variance"])
    ct = rows("cq_timing")[0]; assert float(ct["share_p_below_05"]) == 0; V["cq_t"] = cis(ct["b_min"], ct["b_max"]); V["cq_t_ratio"] = fx(ct["median_hourly_ratio"], 1); V["cq_t_max"] = fx(ct["max_hourly_ratio"], 1)
    V["sal_fill"] = next(r["season_hours_filled"] for r in rows("flux_periods") if r["river"] == "Salinas" and r["percentile"] == "90" and r["season"] == "Season 1")
    M = rows("cq_models"); p = [r for r in M if r["primary"] == "TRUE"]; assert len(p) == 1; p = p[0]; V |= {"cq_b": fx(p["b"], 2), "cq_ci": cis(p["low95"], p["high95"]), "cq_p": pv(p["p"]), "cq_r2": pct(p["r2_marginal"]), "cq_mde": fx(p["minimum_detectable_abs_b_80pct"], 1), "cq_n": p["n"]}; V["_cq"] = M
    ps = [float(r["p"]) for r in M if r["season"] == "Both seasons" and r["model"].startswith("date")]; V["cq_pmin_date"] = f"{min(ps):.2f}"
    cx = [r for r in M if "separation" in (r["model"] + r["adjustment"] + r["season"]).lower() or "pre-density" in (r["model"] + r["adjustment"] + r["season"]).lower()]; V["_cqx"] = cx
    cf = [r for r in rows("cq_confounding") if r["season"] == "Both seasons" and r["term"] == "phase"][0]; V["cq_conf"] = pct(cf["partial_r2_given_river"]); V["n_rise"], V["n_fall"], V["n_bef"] = cf["n_rising"], cf["n_falling"], cf["n_before"]
    return V

if __name__ == "__main__":
    for k, v in build().items(): print(k, "=", v if not isinstance(v, (list, dict)) or k in ("_ex_sc", "_effn", "_methods", "_allr", "_tags") else f"[{len(v)}]")
