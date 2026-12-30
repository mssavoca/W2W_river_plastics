"""Recompute river manuscript statistics directly from the two raw RDS tables."""

import argparse
import json
from pathlib import Path
import subprocess
from tempfile import TemporaryDirectory

import numpy as np
import pandas as pd
from scipy import optimize, stats


ROOT = Path(__file__).resolve().parents[2]
ID = "Client_ID_MSSupdate"
ID_FIXES = {
    "CR020250611S": "CR020250611SS",
    "SRR20240205SS_2": "SRR20240205SS",
    "SRR20230303SD": "SRR20250303SD",
}
LOWER, UPPER, FIBER_LOWER = 115, 480, 200
VOLUME_L = 200
BOOTSTRAPS, SEED = 10_000, 20261229
BUOYANT = {"poly(propylene)", "poly(ethylene)"}


def raw_tables(folder):
    # R only serializes the inputs. All selection and computation happens here.
    subprocess.run(
        ["Rscript", "--vanilla", str(Path(__file__).with_name("export_raw.R")), str(folder)],
        cwd=ROOT, check=True,
    )
    return [
        pd.read_csv(folder / f"{name}.csv", keep_default_na=False, na_values=[""],
                    low_memory=False)
        for name in ("Part_dets_comb", "Part_dets_summ_final")
    ]


def select_samples(summary):
    counts = {"summary input": len(summary)}
    for column, value in [("sample_type", "river water"), ("sample_or_blank", "sample"),
                          ("material_simple", "plastic")]:
        summary = summary.loc[summary[column].eq(value)]
        counts[f"summary {value}"] = len(summary)
    summary = summary.loc[summary[ID].notna() & ~summary[ID].str.contains("Blank", na=False)].copy()
    counts["summary after excluding Blank IDs"] = len(summary)
    summary["sample_id"] = summary[ID].replace(ID_FIXES)
    groups = summary.groupby("sample_id")
    metadata = ["sample_location", "sample_depth_general"]
    if not groups[metadata].nunique(dropna=False).eq(1).all().all():
        raise ValueError("Conflicting river or depth labels within a corrected sample ID")
    samples = groups.agg(river=("sample_location", "first"),
                         depth=("sample_depth_general", "first"),
                         summary_count=("count", "sum"),
                         summary_scaled=("extrap_count", "sum"))
    if len(samples) != 57 or samples[["river", "depth"]].isna().any().any():
        raise ValueError("Expected 57 samples with river and depth metadata")
    samples["factor"] = samples.summary_scaled / samples.summary_count
    if not np.isfinite(samples.factor).all() or (samples.factor <= 0).any():
        raise ValueError("Invalid sample subsampling factor")
    dates = samples.index.to_series().str.extract(r"(\d{8})", expand=False)
    samples["date"] = pd.to_datetime(dates, format="%Y%m%d", errors="raise")
    if samples.date.isna().any():
        raise ValueError("A sample ID is missing its eight-digit collection date")
    samples["season"] = np.where(samples.date < "2024-08-01", "1", "2")
    counts["summary unique corrected sample IDs"] = len(samples)
    return samples, counts


def select_particles(particles, samples):
    counts = {"particle input": len(particles)}
    material = particles.material_class
    plastic = material.notna() & ~material.isin(["mineral", "organic matter"])
    particles = particles.loc[plastic]
    counts["particle plastic"] = len(particles)
    particles = particles.loc[particles.acc_analy_conf.eq("confident")]
    counts["particle confident plastic"] = len(particles)
    particles = particles.loc[particles.bad_spectra.eq(False)].copy()
    counts["particle confident plastic with good spectra"] = len(particles)
    particles["source_sample_id"] = particles.sample_id
    particles["sample_id"] = particles[ID].str.replace(r"_\d+$", "", regex=True).replace(ID_FIXES)
    particles = particles.loc[particles.sample_id.isin(samples.index)].copy()
    counts["particle linked to an eligible river sample"] = len(particles)
    particles = particles.join(samples[["river", "depth", "factor"]], on="sample_id")
    window = particles.loc[particles.max_length_um.between(LOWER, UPPER, inclusive="left")].copy()
    counts["particle in 115–480 µm window"] = len(window)
    if window.aspect_ratio.isna().any():
        raise ValueError("Missing aspect ratios in the size window")
    window["fiber"] = window.aspect_ratio.ge(3)
    counts["particle fragments in window"] = int((~window.fiber).sum())
    counts["particle fibers in window"] = int(window.fiber.sum())
    counts["particle fibers in 200–480 µm window"] = int(
        (window.fiber & window.max_length_um.ge(FIBER_LOWER)).sum()
    )
    return particles, window, counts


def bootstrap_mean(samples):
    rng = np.random.default_rng(SEED)
    simulated_sum = np.zeros(BOOTSTRAPS)
    simulated_n = np.zeros(BOOTSTRAPS, dtype=int)
    blocks = samples.groupby(["river", "date"]).concentration.agg(["sum", "size"])
    for _, river_blocks in blocks.groupby(level="river"):
        n_dates = len(river_blocks)
        draws = rng.integers(n_dates, size=(BOOTSTRAPS, n_dates))
        simulated_sum += river_blocks["sum"].to_numpy()[draws].sum(axis=1)
        simulated_n += river_blocks["size"].to_numpy()[draws].sum(axis=1)
    means = simulated_sum / simulated_n
    return dict(zip(["ci_low", "ci_high"], np.quantile(means, [0.025, 0.975]), strict=True))


def anova(samples):
    # log10 is undefined at zero. Retain zeros in the descriptive analysis.
    observed = samples.loc[samples.concentration.gt(0)]
    response = np.log10(observed.concentration.to_numpy())
    intercept = np.ones((len(observed), 1))
    factors = {term: pd.get_dummies(observed[term], drop_first=True, dtype=float).to_numpy()
               for term in ("river", "season", "depth")}

    def residuals(terms):
        design = np.column_stack([intercept, *(factors[term] for term in terms)])
        coefficients, _, rank, _ = np.linalg.lstsq(design, response, rcond=None)
        if rank != design.shape[1]:
            raise ValueError("Rank-deficient concentration model")
        errors = response - design @ coefficients
        return errors @ errors, len(response) - int(rank)

    full_rss, full_df = residuals(factors)
    null_rss, null_df = residuals([])
    tests = {}
    for term in ("overall", *factors):
        reduced_rss, reduced_df = (null_rss, null_df) if term == "overall" else residuals(
            [other for other in factors if other != term]
        )
        ss = reduced_rss - full_rss
        df = reduced_df - full_df
        f = (ss / df) / (full_rss / full_df)
        tests[term] = {"sum_sq": ss, "df": df, "f": f, "p": stats.f.sf(f, df, full_df)}
    tests["residuals"] = {"sum_sq": full_rss, "df": full_df}
    tests["overall"].update(n=len(response), r2=1 - full_rss / null_rss,
                            adjusted_r2=1 - (full_rss / full_df) / (null_rss / null_df))
    return tests


def tpl_mle(lengths, lower):
    # Normalize x = L/lower. The log normalizer is log(integral x**a dx).
    width = np.log(UPPER / lower)
    mean_log = np.log(lengths / lower).mean()

    def log_normalizer(exponent):
        z = (exponent + 1) * width
        if z == 0:
            return np.log(width)
        return np.log(width) + np.log(np.expm1(z) / z)

    fit = optimize.minimize_scalar(lambda a: log_normalizer(a) - a * mean_log,
                                   bracket=(-3, 0), method="brent")
    if not fit.success:
        raise ValueError(f"Power-law fit failed: {fit.message}")
    return {"a": float(fit.x), "n": len(lengths), "lower": lower, "upper": UPPER}


def length_fits(eligible, samples):
    fits = {}
    for river, group in [("All rivers", eligible), *eligible.groupby("river")]:
        fiber = group.aspect_ratio.ge(3)
        for shape, part, lower in [("all", group, LOWER), ("fragment", group.loc[~fiber], LOWER),
                                   ("fiber", group.loc[fiber], FIBER_LOWER)]:
            inside = part.loc[part.max_length_um.between(lower, UPPER, inclusive="left")]
            fit = tpl_mle(inside.max_length_um.to_numpy(), lower)
            fit["n_before_window"] = len(part)
            dates = inside.sample_id.map(samples.date)
            fit["n_river_dates"] = len(inside[["river"]].assign(date=dates).drop_duplicates())
            fits[f"{river} / {shape}"] = fit
    return fits


def compositions(window):
    # Each sample contributes equally to the second estimator. Absent polymers
    # contribute zero in positive-count samples. Empty compositions are undefined.
    by_sample = window.groupby(["sample_id", "material_class"]).size().unstack(fill_value=0)
    per_sample_share = by_sample.div(by_sample.sum(axis=1), axis=0).mean()
    by_polymer = window.groupby("material_class").factor.agg(n="size", scaled_n="sum")
    by_polymer["raw_share"] = by_polymer.n / by_polymer.n.sum()
    by_polymer["scaled_share"] = by_polymer.scaled_n / by_polymer.scaled_n.sum()
    by_polymer["mean_sample_share"] = per_sample_share
    buoyancy = {}
    for depth, group in window.groupby("depth"):
        buoyant = group.loc[group.material_class.isin(BUOYANT)]
        buoyancy[depth] = dict(n=len(group), buoyant_n=len(buoyant),
                               n_samples=group.sample_id.nunique(), scaled_n=group.factor.sum(),
                               scaled_buoyant_n=buoyant.factor.sum(), raw_share=len(buoyant) / len(group),
                               scaled_share=buoyant.factor.sum() / group.factor.sum())
    return by_polymer.to_dict(orient="index"), buoyancy


def recompute(particles, summary):
    samples, summary_counts = select_samples(summary)
    eligible, window, particle_counts = select_particles(particles, samples)
    samples["n"] = window.groupby("sample_id").size().reindex(samples.index, fill_value=0)
    samples["scaled_n"] = samples.n * samples.factor
    samples["concentration"] = samples.scaled_n / VOLUME_L
    samples["eligible_n"] = eligible.groupby("sample_id").size().reindex(samples.index, fill_value=0)
    concentration = {}
    groups = [("Overall", samples), *samples.groupby("river")]
    groups.extend((f"Season {season}", group) for season, group in samples.groupby("season"))
    for name, group in groups:
        values = group.concentration
        q25, median, q75 = values.quantile([0.25, 0.5, 0.75])
        concentration[name] = dict(
            n=len(group), n_dates=group.date.nunique(), n_river_dates=len(group.groupby(["river", "date"])),
            n_particles=int(group.n.sum()), scaled_n=group.scaled_n.sum(), volume_l=len(group) * VOLUME_L,
            mean=values.mean(), median=median, p25=q25, p75=q75, iqr=q75 - q25, sd=values.std(),
            n_above_1=int(values.gt(1).sum()), pct_above_1=100 * values.gt(1).mean(),
            n_zero=int(values.eq(0).sum()), min=values.min(), max=values.max(),
        )
    concentration["Overall"].update(bootstrap_mean(samples))
    fits = length_fits(eligible, samples)
    polymers, buoyancy = compositions(window)
    samples["date"] = samples.date.dt.strftime("%Y-%m-%d")
    return dict(waterfall={**summary_counts, **particle_counts}, concentration=concentration,
                anova=anova(samples),
                slopes=fits, polymers=polymers, buoyancy=buoyancy,
                samples=samples.to_dict(orient="index"))


def compare_exports(result):
    exports = ROOT / "data_output" / "manuscript"
    rows = []

    def add(quantity, python, r=None, tolerance=0.001):
        relative = None
        agrees = None
        if r is not None:
            if not np.isfinite([python, r]).all():
                raise ValueError(f"Non-finite comparison for {quantity}")
            relative = abs(python - r) / abs(r) if r else (0.0 if python == 0 else np.inf)
            agrees = relative <= tolerance
        rows.append((quantity, python, r, relative, agrees))

    def table(name):
        return pd.read_csv(exports / f"{name}.csv")

    def mapped(label, python, r, fields):
        for field, column in fields.items():
            add(f"{label} / {column}", python[field], r[column])

    concentration = table("concentration_summary").loc[lambda t: t.basis.eq("main")].set_index("group")
    for name, python in result["concentration"].items():
        r = concentration.loc[name]
        label = f"Concentration / {name}"
        mapped(label, python, r, dict(n="n_samples", n_particles="observed_particles",
                                      scaled_n="extrapolated_particles", volume_l="volume_L",
                                      mean="mean_L", median="median_L", p25="p25_L", p75="p75_L",
                                      iqr="iqr_L", pct_above_1="percent_above_1_L"))
        add(f"{label} / samples above 1 particle/L", python["n_above_1"],
            round(r.percent_above_1_L * r.n_samples / 100))
        if name == "Overall":
            for bound in ("low", "high"):
                add(f"{label} / mean 95% CI {bound} (particles/L)",
                    python[f"ci_{bound}"], r[f"mean_ci_{bound}_L"], tolerance=0.05)

    samples = table("sample_concentrations").loc[lambda t: t.basis.eq("main")].set_index(
        "id", verify_integrity=True
    )
    if set(samples.index) != set(result["samples"]):
        raise ValueError("Python and R have different sample IDs")
    for sample_id, python in result["samples"].items():
        r = samples.loc[sample_id]
        label = f"Sample / {sample_id}"
        mapped(label, python, r, dict(n="observed_particles", factor="aliquot_factor",
                                      scaled_n="extrapolated_particles", concentration="conc_L"))
        add(f"{label} / volume_L", VOLUME_L, r.volume_L)
        depth = "subsurface" if python["depth"] == "depth" else python["depth"]
        if (python["river"], depth, python["date"], f'Season {python["season"]}') != (
            r.river, r.depth, r.date, r.season
        ):
            raise ValueError(f"Sample metadata differ for {sample_id}")

    rescaling = table("rescaling_inputs").set_index("river")
    for name, r in rescaling.iterrows():
        python = result["concentration"]["Overall" if name == "All rivers" else name]
        mapped(f"Rescaling input / {name}", python, r,
               dict(n="n_samples", n_dates="n_dates", n_river_dates="n_river_dates",
                    n_particles="n_particles", n_zero="n_zero_samples", mean="mean_conc_L",
                    median="median_conc_L", sd="sd_conc_L", min="min_conc_L", max="max_conc_L"))

    model = table("anova").loc[lambda t: t.basis.eq("main")].set_index("term")
    for term, r in model.iterrows():
        mapped(f"ANOVA / {term}", result["anova"][term], r, dict(df="df", f="f", p="p"))
    overall = result["anova"]["overall"]
    mapped("ANOVA / overall", overall, model.loc["overall"], dict(n="n_model", r2="r2"))
    add("ANOVA / residual degrees of freedom", result["anova"]["residuals"]["df"],
        model.loc["overall", "df_residual"])
    for field in ("n_samples", "n_zero"):
        python_field = "n" if field == "n_samples" else field
        add(f"ANOVA / {field}", result["concentration"]["Overall"][python_field],
            model.loc["overall", field])

    slopes = table("slopes").loc[lambda t: t.metric.eq("length")].set_index(["river", "shape"])
    for (river, shape), r in slopes.iterrows():
        key = f"{river} / {shape}"
        mapped(f"Length PSD / {key}", result["slopes"][key], r,
               dict(a="slope", n="n_window", n_before_window="n", n_river_dates="n_dates",
                    lower="window_lo", upper="window_hi"))

    polymers = table("polymer_composition").loc[
        lambda t: t.basis.eq("main") & t.sample_type.eq("river water")
    ].set_index("polymer")
    if set(polymers.index) != set(result["polymers"]):
        raise ValueError("Python and R have different polymer labels in the main window")
    for polymer, python in result["polymers"].items():
        r = polymers.loc[polymer]
        label = f"Polymer / {polymer}"
        add(f"{label} / pooled count", python["n"], r.pooled_count)
        add(f"{label} / pooled percent (observed)", 100 * python["raw_share"], r.pooled_percent)
        add(f"{label} / mean sample percent", 100 * python["mean_sample_share"], r.mean_percent)
        add(f"{label} / pooled percent (subsampling-weighted)", 100 * python["scaled_share"])
        add(f"{label} / estimated particle count after subsampling correction", python["scaled_n"])

    buoyancy = table("buoyancy").set_index("depth")
    for name, r in buoyancy.iterrows():
        python = result["buoyancy"]["depth" if name == "subsurface" else name]
        label = f"Buoyant polymers / {name}"
        mapped(label, python, r, dict(n="n", buoyant_n="k", n_samples="n_samples", raw_share="prop"))
        add(f"{label} / subsampling-weighted proportion", python["scaled_share"])

    pooled = slopes.loc[("All rivers", "all")]
    waterfall_reference = {"summary unique corrected sample IDs": concentration.loc["Overall", "n_samples"],
                           "particle linked to an eligible river sample": pooled.n,
                           "particle in 115–480 µm window": pooled.n_window,
                           "particle fragments in window": slopes.loc[("All rivers", "fragment"), "n_window"],
                           "particle fibers in 200–480 µm window": slopes.loc[("All rivers", "fiber"), "n_window"]}
    for step, count in result["waterfall"].items():
        add(f"Filter waterfall / {step}", count, waterfall_reference.get(step))
    return pd.DataFrame(rows, columns=["quantity", "python_value", "r_value", "relative_difference", "agrees"])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--independent-json", type=Path,
                        help="Write Python-only values to this path and skip comparison")
    args = parser.parse_args()
    with TemporaryDirectory(prefix="w2w-independent-") as temporary:
        result = recompute(*raw_tables(Path(temporary)))
    if args.independent_json:
        args.independent_json.write_text(json.dumps(result, indent=2, ensure_ascii=False, allow_nan=False),
                                         encoding="utf-8")
        return
    comparison = compare_exports(result)
    output = ROOT / "data_output" / "manuscript" / "revision1" / "independent_check.csv"
    output.parent.mkdir(parents=True, exist_ok=True)
    comparison.to_csv(output, index=False)
    counts = comparison.agrees.value_counts(dropna=False)
    print(f"{output.relative_to(ROOT)}: {counts.get(True, 0)} agree, {counts.get(False, 0)} disagree, "
          f"{comparison.r_value.isna().sum()} have no R counterpart")


if __name__ == "__main__":
    main()
