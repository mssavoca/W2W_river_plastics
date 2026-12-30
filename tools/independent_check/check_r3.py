"""Recompute revision 3 values from raw particle, summary, and flow records.

Run from the repository root: py -3.14 tools/independent_check/check_r3.py
"""

import math
from pathlib import Path
from tempfile import TemporaryDirectory

import numpy as np
import pandas as pd

from check import raw_tables


ROOT = Path(__file__).resolve().parents[2]
R3 = ROOT / "data_output/manuscript/revision3"
RIVERS = ["San Lorenzo", "Pajaro", "Salinas", "Carmel"]
ID = "Client_ID_MSSupdate"
SAMPLE_L = 200
PACIFIC = "America/Los_Angeles"
STAGES = {"PreDS": 0, "Pst1DS": 1, "Pst2DS": 2, "Pst3DS": 3, "PstDS": 3}
POLYMERS = [
    "poly(propylene)",
    "polystyrenes (polyphenylethylenes, -methylstyrene)",
    "poly(ethylene)",
    "poly(acrylamide/amid)s",
    "poly(esters/ethers/diglycidylethers/terephthalates)s",
]
OUT = []


def same(name, py, r, tol=1e-3):
    if pd.isna(r):
        r, difference, agrees = None, None, None
    else:
        difference = abs(py - r) / abs(r) if r else (0.0 if py == r else math.inf)
        agrees = difference <= tol
    OUT.append(dict(quantity=name, python_value=py, r_value=r,
                    relative_difference=difference, tolerance=tol, agrees=agrees))


def fix(ids):
    return ids.str.replace(r"_\d+$", "", regex=True).replace({
        "SRR20230303SD": "SRR20250303SD",
        "SRR20240205SS_2": "SRR20240205SS",
    })


def load_particles_and_samples():
    with TemporaryDirectory() as folder:
        particles, summary = raw_tables(Path(folder))
    plastic = summary[summary.material_simple.eq("plastic")]
    river_summary = plastic[
        plastic.sample_type.eq("river water") & plastic.sample_or_blank.eq("sample")
        & ~plastic[ID].str.contains("blank", case=False, na=False)
    ]
    samples = river_summary.groupby(fix(river_summary[ID])).agg(
        river=("sample_location", "first"), raw=("count", "sum"), ext=("extrap_count", "sum")
    )
    samples["factor"] = samples.ext / samples.raw
    dates = samples.index.str.extract(r"(\d{8})", expand=False)
    samples["date"] = pd.to_datetime(dates, format="%Y%m%d")
    samples["season"] = np.where(samples.date < "2024-08-01", 1, 2)
    if len(samples) != 57 or samples.date.isna().any() or not (
        np.isfinite(samples.factor) & samples.factor.gt(0) & samples.river.isin(RIVERS)
    ).all():
        raise ValueError("Expected 57 river samples with dates and valid subsampling factors")

    particles["id"] = fix(particles[ID])
    particles["counted"] = (
        particles.bad_spectra.astype(str).str.upper().eq("FALSE")
        & particles.acc_analy_conf.eq("confident")
        & ~particles.material_class.isin(["mineral", "organic matter"])
        & particles.max_length_um.between(115, 480, inclusive="left")
    )
    river = particles[
        particles.sample_type.eq("river water") & particles.id.isin(samples.index)
    ].copy()
    river["filter_number"] = river.sample_id.str.extract(r"^(MBMS_\d+)", expand=False)
    river["stage"] = river.sample_id.str.extract(r"(PreDS|Pst[123]?DS)", expand=False)
    return samples, river, particles, summary, plastic


def concentrations(samples, river):
    counts = river.loc[river.counted].groupby("id").size()
    result = samples.assign(weighted=counts.reindex(samples.index, fill_value=0) * samples.factor)
    return result.assign(conc_L=result.weighted / SAMPLE_L)


def mda(counts):
    return counts.mean() + 3 + 3.29 * counts.std(ddof=1) * math.sqrt(1 + 1 / len(counts))


def blank_sets(particles, summary, plastic, base):
    extra = {"PRU20241204_WaterBlank", "SLR20240122_WaterBlank", "SRR20240205_WaterBlank"}
    field = summary.sample_type.eq("field blank") & summary[ID].str.contains(
        "blank", case=False, na=False
    )
    names = pd.Index(sorted(set(summary.loc[field, ID]) | extra))
    with_records = names[names.isin(particles.id)]
    water = with_records[with_records.str.contains("water", case=False)]
    if (len(names), len(with_records), len(water)) != (22, 9, 6):
        raise ValueError("Expected 22 field blanks, nine with particle records and six of those water")

    particle_counts = particles.loc[particles.counted].groupby("id").size().reindex(
        with_records, fill_value=0
    )
    summary_counts = plastic.groupby(fix(plastic[ID]))["count"].sum().reindex(names, fill_value=0)
    mixed = summary_counts.copy()
    mixed.loc[with_records] = particle_counts
    sets = [
        ("particle_9", particle_counts, base.weighted),
        ("particle_water_6", particle_counts.loc[water], base.weighted),
        ("mixed_22", mixed, base.weighted),
        ("summary_9", summary_counts.loc[with_records], base.ext),
        ("summary_22", summary_counts, base.ext),
    ]
    rows = []
    for name, counts, river_counts in sets:
        limit = mda(counts)
        rows.append(dict(set=name, n=len(counts), mean=counts.mean(), sd=counts.std(ddof=1),
                         median=counts.median(), max=counts.max(), mda_particles=limit,
                         mda_L=limit / SAMPLE_L, n_below=int(river_counts.lt(limit).sum())))
    return pd.DataFrame(rows).set_index("set")


def load_flow():
    flow = {}
    for river in RIVERS:
        key = river.replace(" ", "")
        hourly = pd.read_csv(ROOT / f"data_input/usgs/hourly_{key}.csv")
        daily = pd.read_csv(ROOT / f"data_input/usgs/dv_{key}.csv", parse_dates=["date"])
        daily = daily.set_index("date").flow_cfs
        time = pd.to_datetime(hourly.hour, utc=True).dt.tz_convert(PACIFIC)
        day = time.dt.tz_localize(None).dt.normalize()
        for number, year in enumerate((2023, 2024), start=1):
            in_season = day.between(f"{year}-11-01", f"{year + 1}-05-31")
            q = hourly.loc[in_season, "flow_cfs"]
            backup = pd.Series(daily.reindex(day[in_season]).to_numpy(), index=q.index)
            q = q.where(q.ge(0)).fillna(backup)
            if q.empty or q.isna().any():
                raise ValueError(f"Missing flow after daily fill for {river}, season {number}")
            flow[river, number] = pd.DataFrame({
                "midpoint": time[in_season] + pd.Timedelta(minutes=30),
                "water_L": q * 0.3048 ** 3 * 3.6e6,
            })
    return flow


def constant_flux(conc, flow, season):
    means = conc[conc.season.eq(season)].groupby("river").conc_L.mean()
    return {river: means[river] * flow[river, season].water_L.sum() for river in RIVERS}


def interpolated_flux(conc, flow):
    total = 0.0
    date_means = conc[conc.season.eq(1)].groupby(["river", "date"]).conc_L.mean()
    origin = pd.Timestamp("2023-01-01", tz="UTC")
    for river in RIVERS:
        means = date_means.loc[river].sort_index()
        noon = (means.index + pd.Timedelta(hours=12)).tz_localize(PACIFIC)
        hours = flow[river, 1]
        hourly_conc = np.interp(
            (hours.midpoint - origin).dt.total_seconds(), (noon - origin).total_seconds(), means
        )
        total += (hourly_conc * hours.water_L).sum()
    return total


def latest_stage(scans, group):
    rank = scans.stage.map(STAGES)
    latest = rank.groupby(scans[group]).transform("max")
    return rank.eq(latest) | latest.isna()


def label_readings(samples, river, base, flow, limit):
    december = river.id.str.contains(r"20231207|20231218|20231220")
    filter_11 = december & river.filter_number.eq("MBMS_11")
    filter_16 = december & river.filter_number.eq("MBMS_16")
    by_number, other_way = river.copy(), river.copy()
    by_number.loc[filter_11, "id"] = "SRR20231207SD"
    by_number.loc[filter_16, "id"] = "PRR20231218SD"
    other_way.loc[filter_11, "id"] = "CRR20231207SD"
    other_way.loc[filter_16, "id"] = "PRR20231218SS"
    other_samples = samples.drop(index=["SRR20231207SD", "PRR20231218SD"])

    after = river.loc[december & river.stage.isin(["Pst1DS", "Pst2DS", "Pst3DS", "PstDS"]),
                      "filter_number"].dropna()
    early = december & river.stage.eq("PreDS") & river.filter_number.isin(after)
    no_early = by_number.loc[~early]
    dec_after = no_early.loc[december.reindex(no_early.index)]
    earlier_stages = dec_after.index[~latest_stage(dec_after, "filter_number")]
    last = no_early.drop(index=earlier_stages)

    cases = [
        ("used", river, base),
        ("by_number", by_number, concentrations(samples, by_number)),
        ("other_way", other_way, concentrations(other_samples, other_way)),
        ("by_number_no_early", no_early, concentrations(samples, no_early)),
        ("by_number_last", last, concentrations(samples, last)),
    ]
    rows = []
    for case, scans, conc in cases:
        means = conc.groupby("river").conc_L.mean()
        carmel_dec7 = conc.river.eq("Carmel") & conc.date.eq("2023-12-07")
        flux = constant_flux(conc, flow, 1)
        metrics = {
            "n_samples": len(conc),
            "particles": int(scans.counted.sum()),
            "mean_L": conc.conc_L.mean(),
            "median_L": conc.conc_L.median(),
            **{f"mean_{r}": means[r] for r in RIVERS},
            "carmel_dec7_mean_L": conc.loc[carmel_dec7, "conc_L"].mean(),
            "n_below_mda": int(conc.weighted.lt(limit).sum()),
            **{f"flux_{r}": flux[r] for r in RIVERS},
            "flux_Total": sum(flux.values()),
            "flux_interpolated_Total": interpolated_flux(conc, flow),
        }
        rows.extend((case, metric, value) for metric, value in metrics.items())
    return pd.DataFrame(rows, columns=["case", "metric", "estimate"]).set_index(["case", "metric"])


def polymer_shares(samples, river):
    cases = [
        ("all", river),
        ("no_preds", river[~river.stage.eq("PreDS")]),
        ("last_stage", river[latest_stage(river, "id")]),
    ]
    rows = []
    for case, scans in cases:
        counted = scans.loc[scans.counted]
        weights = counted.id.map(samples.factor)
        shares = weights.groupby(counted.material_class).sum() / weights.sum() * 100
        rows.extend((case, polymer, shares.get(polymer, 0.0)) for polymer in POLYMERS)
    return pd.DataFrame(rows, columns=["case", "polymer", "percent"]).set_index(["case", "polymer"])


def season_comparison(base, flow):
    values = []
    for season in (1, 2):
        water = pd.Series({r: flow[r, season].water_L.sum() for r in RIVERS})
        flux = pd.Series(constant_flux(base, flow, season))
        water["Total"], flux["Total"] = water.sum(), flux.sum()
        quantities = pd.DataFrame({"water_L": water, "particles": flux, "conc_L": flux / water})
        values.append(quantities.rename_axis(index="river", columns="metric").stack())
    result = pd.DataFrame({"season1": values[0], "season2": values[1]})
    return result.assign(ratio=result.season1 / result.season2)


def compare(filename, estimates):
    path = R3 / filename
    try:
        export = pd.read_csv(path)
    except FileNotFoundError:
        reference = {}
        print(f"Missing R export {filename}")
    else:
        if filename == "season_comparison.csv" and "river" not in export:
            # A metric-only season export identifies the across-river totals.
            export["river"] = "Total"
        reference = export.set_index(estimates.index.names, verify_integrity=True).stack().to_dict()

    exact = {"n_samples", "particles", "n_below_mda", "n", "max", "n_below"}
    for index, row in estimates.iterrows():
        keys = index if isinstance(index, tuple) else (index,)
        for column, value in row.items():
            name = " / ".join((path.stem, *keys, column))
            metric = keys[-1] if column == "estimate" else column
            same(name, value, reference.get((*keys, column)), 0.0 if metric in exact else 1e-3)


def main():
    samples, river, particles, summary, plastic = load_particles_and_samples()
    base = concentrations(samples, river)
    flow = load_flow()
    blanks = blank_sets(particles, summary, plastic, base)
    labels = label_readings(samples, river, base, flow, blanks.loc["particle_9", "mda_particles"])
    tables = [
        ("label_readings.csv", labels),
        ("blank_sets.csv", blanks),
        ("polymer_shares.csv", polymer_shares(samples, river)),
        ("season_comparison.csv", season_comparison(base, flow)),
    ]
    OUT.clear()
    for filename, estimates in tables:
        print(f"\n{filename}\n{estimates.to_string(float_format=lambda x: f'{x:.9g}')}")
        compare(filename, estimates)

    comparisons = pd.DataFrame(OUT)
    R3.mkdir(parents=True, exist_ok=True)
    comparisons.to_csv(R3 / "independent_check_r3.csv", index=False)
    checked = comparisons[comparisons.r_value.notna()]
    failed = checked[checked.agrees.eq(False)]
    print(f"\n{len(checked) - len(failed)}/{len(checked)} available R values agree. "
          f"{len(comparisons) - len(checked)} Python values have no R comparison.")
    if not failed.empty:
        print(failed.to_string(index=False))
    return int(not failed.empty)


if __name__ == "__main__":
    raise SystemExit(main())
