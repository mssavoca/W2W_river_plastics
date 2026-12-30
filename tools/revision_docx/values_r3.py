"""Numbers and tables that are new in R3, read from the exports. Text refers to them as <<name>>."""
import values_r2
from values import rows, pick, sig, fx, bil
from values_r2 import RIV
R3 = "data_output/manuscript/revision3/"
CASES = [("used", "Labels as recorded (used in the paper)"), ("by_number", "One sample per filter number"), ("by_number_no_early", "One sample per filter number, without earlier scans of filters scanned twice"), ("other_way", "Opposite assignment")]
SETS = {"particle_water_6": "w", "mixed_22": "m", "summary_9": "s9", "summary_22": "s22"}

def r3(name): return rows(name, R3)

def build():
    V = values_r2.build(); L = {(r["case"], r["metric"]): float(r["estimate"]) for r in r3("label_readings")}; V["_lab"] = L
    for c, k in (("by_number", "n"), ("other_way", "o"), ("by_number_no_early", "e")):
        V |= {f"l_{k}_mean": sig(L[c, "mean_L"]), f"l_{k}_flux": bil(L[c, "flux_Total"]), f"l_{k}_ca": sig(L[c, "mean_Carmel"]), f"l_{k}_sa": sig(L[c, "mean_Salinas"])}
        assert bil(L[c, "flux_interpolated_Total"]) == V["s_lo"]                       # the text says the lowest total does not change
        assert max(v for (a, m), v in L.items() if a == c and m.endswith("_Total")) == L[c, "flux_Total"] and min(v for (a, m), v in L.items() if a == c and m.endswith("_Total")) == L[c, "flux_interpolated_Total"]
    assert abs(L["used", "mean_L"] - L["by_number", "mean_L"]) < 1e-9 and L["other_way", "n_samples"] == 55
    V |= {"l_ca0": sig(L["used", "mean_Carmel"]), "l_sa0": sig(L["used", "mean_Salinas"])}
    # ---- filter numbers
    N = r3("filter_numbers"); two = [r["filter_no"] for r in N if int(r["n_samples"]) > 1]; assert two == ["MBMS_11", "MBMS_16"]; V["nf"] = str(len(N))
    I = r3("filter_inventory"); g = lambda f, s, i, k="particles_115_480": next(int(r[k]) for r in I if r["filter_no"] == f and r["stage"] == s and r["id"] == i)
    V |= {"f11_sa": str(g("MBMS_11", "Pst3DS", "SRR20231207SD")), "f11_ca": str(g("MBMS_11", "Pst3DS", "CRR20231207SD")), "f16_pre": str(g("MBMS_16", "PreDS", "PRR20231218SS")), "f16_post": str(g("MBMS_16", "PstDS", "PRR20231218SD")),
          "f04": str(g("MBMS_04", "PreDS", "CRR20231207SD")), "f11_all": str(g("MBMS_11", "Pst3DS", "SRR20231207SD", "plastic_records")), "f_early": str(g("MBMS_02", "PreDS", "CRR20231207SS") + g("MBMS_04", "PreDS", "CRR20231207SD"))}
    both = {r["filter_no"] for r in I if r["stage"] == "PreDS"} & {r["filter_no"] for r in I if r["stage"] != "PreDS"}; assert both == {"MBMS_09", "MBMS_16"}
    Q = {r["id"]: r for r in rows("qaqc_reconciliation_by_sample")}; V |= {"sum_sa": Q["SRR20231207SD"]["lab_summary_count"], "sum_ca": Q["CRR20231207SD"]["lab_summary_count"]}; assert int(V["sum_sa"]) > int(V["f11_all"])
    # ---- blanks
    B = {r["set"]: r for r in r3("blank_sets")}; V["_bs"] = B; assert sig(B["particle_9"]["mda_L"]) == "0.40" and B["particle_9"]["n_below"] == "43"
    for s, k in SETS.items(): V |= {f"mda_{k}": sig(B[s]["mda_L"]), f"nb_{k}": B[s]["n_below"]}
    W = r3("blank_list"); V["_bl"] = W; rest = [r for r in W if not r["particle_count"]]; V |= {"nb_all": str(len(W)), "nb_rest": str(len(rest)), "nb_air": str(sum("air" in r["Client_ID_MSSupdate"].lower() for r in rest))}; assert V["nb_rest"] == V["n_nob"]
    # ---- polymer shares, season comparison, subsampling
    P = r3("polymer_shares"); sh = lambda c, l: fx(pick(P, case=c, label=l)["percent"], 0); V["_sh"] = sh
    V |= {"sh_pp": sh("all", "polypropylene"), "sh_ps": sh("all", "polystyrene"), "sh_pe": sh("all", "polyethylene"), "sh_pa": sh("all", "polyamides")}
    C = {r["metric"]: r for r in r3("season_comparison")}; V |= {"x_w": sig(C["water_L"]["ratio"]), "x_c": sig(C["conc_L"]["ratio"]), "x_f": sig(C["particles"]["ratio"]), "s2_c": sig(C["conc_L"]["season2"])}
    vol = [r for r in V["_vol"] if r["season"] == "Season 2"]; ab = {r["river"]: sig(100 * float(r["volume_share_above_sampled_daily"])) for r in vol}; V["_ab2"] = ab
    three = [ab[r] for r in ("San Lorenzo", "Pajaro", "Salinas")]; V |= {"ab2_lo": min(three, key=float), "ab2_hi": max(three, key=float), "ab2_ca": ab["Carmel"], "fill2": f"{int(next(r for r in vol if r['river'] == 'Salinas')['hours_filled']):,}"}
    for k, n in RIV.items(): V[f"w2_{k}"] = sig(float(pick(vol, river=n)["volume_L"]) / 1e9, 3); V[f"a2_{k}"] = ab[n]
    V["a2_t"] = ab["Total"]
    D = [r["id"] for r in r3("subsampling_factors") if r["differs"] == "TRUE"]; assert sorted(D) == ["CRR20250313SD", "SLR20240122SS", "SRR20250403SS"]
    f = {m: pick(V["_oe"], case="f", metric=m) for m in ("mean_L", "season_flux_total")}; ch = 100 * abs(float(f["mean_L"]["estimate"]) / float(f["mean_L"]["base"]) - 1); assert ch < .5
    V |= {"fac0": sig(float(f["season_flux_total"]["base"]) / 1e9, 3), "fac1": sig(float(f["season_flux_total"]["estimate"]) / 1e9, 3)}
    k = r3("independent_check_r3"); k = [r for r in k if r["r_value"]]; assert all(r["agrees"] == "True" for r in k); V["check3"] = str(int(V["check2"]) + len(k))
    return V

def mda_row(V, s, label):
    """A row of Table S5: n (with particles), mean (SD), median (maximum), MDA, samples below."""
    W, b = V["_bl"], V["_bs"][s]
    x = {"particle_water_6": [r["particle_count"] for r in W if r["particle_count"] and r["water"] == "TRUE"], "mixed_22": [r["particle_count"] or r["summary_count"] for r in W],
         "summary_9": [r["summary_count"] for r in W if r["particle_count"]], "summary_22": [r["summary_count"] for r in W]}[s]; assert len(x) == int(b["n"])
    return [label, f"{b['n']} ({sum(int(v) > 0 for v in x)})", f"{sig(b['mean'])} ({sig(b['sd'])})", f"{sig(b['median'], 2).removesuffix('.0')} ({b['max']})", fx(b["mda_particles"], 0), sig(b["mda_L"]), f"{b['n_below']} of 57"]

def labels(V):
    L = V["_lab"]; line = lambda n, f: [n] + [f(c) for c, _ in CASES]; s = lambda m: (lambda c: sig(L[c, m])); i = lambda m: (lambda c: f"{int(L[c, m]):,}")
    out = [["Result"] + [n for _, n in CASES], line("Samples with particle records", i("n_samples")), line("Particles", i("particles")), line("Mean concentration, microplastics L^{-1}", s("mean_L"))]
    out += [line(f"Mean, {r}, microplastics L^{{-1}}", s(f"mean_{r}")) for r in RIV.values()]
    return out + [line("Mean, Carmel on 7 December 2023, microplastics L^{-1}", s("carmel_dec7_mean_L")), line("Samples below the MDA", i("n_below_mda")),
                  line("Flux, November to May, constant concentration (billion particles)", lambda c: bil(L[c, "flux_Total"])), line("Flux, November to May, interpolated concentration (billion particles)", lambda c: bil(L[c, "flux_interpolated_Total"]))], [3160, 1500, 1500, 1800, 1400], {}
