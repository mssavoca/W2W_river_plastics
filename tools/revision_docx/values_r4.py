"""Numbers that are new in R4, read from the exports. Text refers to them as <<name>>."""
import csv, re
import values_r3
from values import sig

def table(path):
    with open("data_output/manuscript/" + path, encoding="utf-8-sig", newline="") as f: return list(csv.DictReader(f))

def g(x): return f"{x:g}"

def build():
    V = values_r3.build(); P = table("labguru/river_sample_processing.csv")
    hours = sorted(float(r["digestion_hours"]) for r in P if r["digestion_hours"]); V |= {"k_lo": g(round(hours[0])), "k_hi": g(round(hours[-1] / 24))}
    temps = sorted({float(m) for r in P for m in re.findall(r"\d+(?:\.\d+)?", r["temperature"])}); V |= {"t_lo": g(temps[0]), "t_hi": g(temps[-1])}; assert 15 < temps[0] and temps[-1] < 40
    dens = {float(re.search(r"\d+\.\d+", r["density"]).group()) for r in P if re.search(r"\d+\.\d+", r["density"])}; assert len(dens) == 1, dens; V["rho"] = g(dens.pop())
    koh = {r["koh_concentration"] for r in P if r["koh_concentration"]}; assert all("20" in k or float(k) == .2 for k in koh), koh
    D = [r for r in table("labguru/depth_labels.csv") if r["export"] == "June" and r["intake_cm"] and r["field_blank"] == "FALSE"]; bad = sorted({r["container"] for r in D if r["any_conflict"] == "TRUE"}); assert bad == ["22", "38", "50"], bad
    for k in ("surface", "subsurface"):
        d = sorted(float(r["intake_cm"]) for r in D if r["container"] not in bad and r["filed_depth"] == k); V |= {f"d_{k}": f"{g(d[0])}-{g(d[-1])}"}
    # Large particles after merging the two parts of one Carmel sample: the regenerated export must agree with the audit.
    Q = next(r for r in table("revision1/qaqc_large_particles.csv") if r["block"] == "group summary" and r["sample_type"] == "river water"); C = next(r for r in table("matt_update/large_si_table.csv") if r["reading"] == "corrected")
    assert Q["n_units"] == C["n"] and abs(float(Q["mean_count"]) - float(C["mean"])) < 1e-9 and Q["total_particles"] == "236" and (Q["median_count"], Q["p25_count"], Q["p75_count"], Q["max_count"]) == ("3", "1", "5", "23")
    V |= {"lg_n": Q["n_units"], "lg_mean": f"{float(Q['mean_count']):.1f}"}
    W = {r["sample_type"]: r for r in table("revision1/qaqc_large_particles.csv") if r["block"] == "river versus blanks"}
    V |= {"lg_pl": f"{float(W['lab blank']['wilcoxon_sample_p']):.2f}", "lg_pf": f"{float(W['field blank']['wilcoxon_sample_p']):.2f}", "lg_left": f"{float(W['pooled blanks']['mean_count_after_subtraction']):.1f}"}
    # June values appear in comments only.
    J = next(r for r in table("new_export/headline.csv") if r["export"] == "June"); PA = next(r for r in table("new_export/polymer_shares.csv") if r["export"] == "June" and "amid" in r["polymer"])
    V |= {"j_n": f"{int(J['particles']):,}", "j_mean": sig(J["mean_L"]), "j_pa": f"{100 * float(PA['scaled_share']):.0f}"}
    return V
