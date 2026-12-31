"""Audit the delivered LabGuru workbook from the repository root.

Run with py -3.14 -B -X utf8 tools/labguru/labguru_worksheet.py.
Requires openpyxl, Rscript (with the river pipeline and jsonlite), and pandoc.
Pass --print-csv to also print the full CSVs to stdout.
"""

import argparse
import csv
import datetime as dt
import json
import math
import re
import statistics
import subprocess
import sys
from collections import defaultdict
from pathlib import Path

from openpyxl import load_workbook


OUTPUT = Path("data_output/manuscript/labguru")
INPUT = Path("data_input/MBMS_LabGuruSampleWorksheet.xlsx")
ID_CORRECTIONS = Path("data_input/lab_raw/sample_id_corrections.csv")
BATCH_SHEETS = ("MBMS_01", "MBMS_02", "MBMS_03", "MBMS_06", "MBMS_07")
CONTAINER = re.compile(r"^MBMS_(?:\d{2}_07DEC23|06_\d+|07[AB]_\d+)(?=_|$)", re.I)
DECEMBER_PROCESS_ID = re.compile(r"^MBMS_(?:7|18|20)DEC23_(\d+)$")
CONTROL = re.compile(r"blank|blnk|_PB(?:_|$)|_AB$", re.I)
LFB = re.compile(r"(?:^|_)LFB\d", re.I)
FIELD_ID = re.compile(r"^[A-Z]{3}\d{8}(?:SS|SD)(?:_\d+\??)?$", re.I)
R_EXTRACT = r"""
source("R/river_data.R")
s <- read_river_samples()
p <- read_river_particles(s)
c <- sample_concentrations(p, s, c(lo=115, hi=480))
extract <- function(path) {
  d <- readRDS(path)
  d$in_window <- spectra_qc_pass(d) &
    !d$material_class %in% c("mineral", "organic matter") &
    in_limits(d$max_length_um, c(lo=115, hi=480))
  d |>
    group_by(sample_id, client_id, Client_ID_MSSupdate, sample_prop, sample_type) |>
    summarise(records=n(), plastic_records=sum(material_simple == "plastic", na.rm=TRUE),
              n_window=sum(in_window, na.rm=TRUE), .groups="drop")
}
cat(jsonlite::toJSON(list(
  pipeline=select(c, id, aliquot_factor, n_window, conc_L),
  sample_volume_L=SAMPLE_VOLUME_L,
  comb=extract("data_input/Part_dets_comb.rds"),
  final=extract("data_input/Part_dets_final.rds")
), digits=16, na="null", auto_unbox=TRUE))
"""


def run_stdout(args, source=None):
    return subprocess.run(args, input=source, capture_output=True, check=True,
                          encoding="utf-8").stdout


def join(values):
    return " | ".join(dict.fromkeys(str(x) for x in values if x is not None and x != ""))


def field_id(value):
    return re.sub(r"^\d+\s+", "", value.strip()) if isinstance(value, str) else ""


def analysis_id(value):
    value = re.sub(r"_\d+\??$", "", field_id(value))
    return {"SRR20230303SS": "SRR20250303SS",
            "SRR20230303SD": "SRR20250303SD"}.get(value, value)


def lookup_key(value):
    return str(value or "").strip().upper()


def container_key(value):
    match = CONTAINER.match(str(value or ""))
    return match[0].upper() if match else ""


def ref(cell):
    return f"{cell.parent.title}!{cell.coordinate}"


def evidence(cells):
    parts = []
    for c in cells:
        if c.value is not None:
            parts.append(f"{ref(c)} = {c.value}")
        if getattr(c, "comment", None):
            parts.append(f"{ref(c)} [comment] = {c.comment.text}")
    return "\n".join(parts)


def indexed(sheet, key_column):
    return [(row[key_column - 1], row) for row in sheet.iter_rows(min_row=2)
            if row[key_column - 1].value is not None]


def read_client_id_corrections():
    """Return raw client ID mappings and their source line numbers."""
    mapping = {}
    with ID_CORRECTIONS.open(encoding="utf-8", newline="") as handle:
        for row in csv.DictReader(handle):
            match = re.fullmatch(r"Util\.R:(\d+) \(client\)", row["source"])
            if match:
                mapping[row["lab_id"].strip()] = (row["corrected_id"], int(match[1]))
    return mapping


def number(value):
    match = re.fullmatch(r"\s*(\d+(?:\.\d+)?)\s*(?:ml|mL)?\s*", str(value), re.I)
    return float(match[1]) if match else None


def hours(start, end):
    if isinstance(start, dt.datetime) and isinstance(end, dt.datetime):
        return round((end - start).total_seconds() / 3600, 4)
    return None


def processing_row(row, key, batch, cached):
    sheet = row[0].parent
    i = row[0].row
    # Different tabs use different names and column positions for the same fields.
    columns = {
        "MBMS_01": "C D - - - - E F G H I J K R S T U L M N O Q - - - - AJ AK P",
        "MBMS_02": "C D - - - - E F G H I J K L M N O Q R S T V P - W - X Y U",
        "MBMS_03": "- C D E F G H I J K L M N O P Q R S T U V W X Y Z AA AB AC -",
        "MBMS_06": "D C E F G H I J K L M N O P Q R S T U V W X Y Z AA AB AC AD -",
        "MBMS_07": "D C F - - G H I J K L M N O P Q R S T U V W X Y Z AA AB AC -",
    }
    fields = (
        "lab_sample_volume sieve wet_sieve_solution wet_sieve_added soak_start wet_sieve_at "
        "digestion_solution koh_concentration koh_added temperature digestion_start digestion_end "
        "digestion_to_sample_ratio density density_solution ds_start ds_end filter_material "
        "filter_pore filter_diameter filtered_at filters sample_amount total_analyzed filter_ratio "
        "large_particle_ratio order notes filtration_time"
    ).split()
    assert len(fields) == len(columns[sheet.title].split())
    data = {
        name: cached[sheet.title][f"{column}{i}"].value if column != "-" else None
        for name, column in zip(fields, columns[sheet.title].split())
    }
    data.update(
        digestion_hours=hours(data["digestion_start"], data["digestion_end"]),
        ds_hours=hours(data["ds_start"], data["ds_end"]),
        soak_hours=hours(data["soak_start"], data["wet_sieve_at"]),
    )
    if sheet.title == "MBMS_01":
        for name, col in zip(
            ("post_ds_material", "post_ds_pore", "post_ds_diameter", "post_ds_filtered_at",
             "post_ds_filters", "second_ds_density", "second_ds_solution", "second_ds_start",
             "second_ds_end", "post_second_ds_material", "post_second_ds_pore",
             "post_second_ds_diameter", "post_second_ds_filtered_at", "post_second_ds_filters"),
            ("V", "W", "X", "Y", "Z", "AA", "AB", "AC", "AD", "AE", "AF", "AG", "AH", "AI"),
        ):
            data[name] = sheet[f"{col}{i}"].value
        data["second_ds_hours"] = hours(data["second_ds_start"], data["second_ds_end"])
    if sheet.title == "MBMS_07":
        data["sample_weight"] = sheet[f"E{i}"].value
    return {"lab_id": key, "batch": batch, "source_row": f"{sheet.title}!{i}",
            "grade": "ANSWERED", **data, "cell_evidence": evidence(row)}


def processing_index(book, cached, metadata, names):
    result = defaultdict(list)
    for sn in BATCH_SHEETS:
        id_column = 1 if sn in ("MBMS_01", "MBMS_02") else 2
        for cell, row in indexed(book[sn], id_column):
            key = lookup_key(cell.value)
            if sn == "MBMS_01":
                alias = names.get(key)
                if alias and container_key(alias[2].value):
                    key = container_key(alias[2].value)
                elif alias and container_key(alias[3].value):
                    key = container_key(alias[3].value)
                if match := DECEMBER_PROCESS_ID.fullmatch(lookup_key(cell.value)):
                    assert key == f"MBMS_{int(match[1]):02d}_07DEC23", cell.coordinate
            groups = [m[0].value for m in metadata[key] if m[0].value]
            if sn == "MBMS_06" and not groups:
                groups = ["MBMS_06A" if cell.row <= 25 else
                          "MBMS_06B" if cell.row <= 42 else "MBMS_06C"]
            result[key].append(processing_row(row, key, join(groups) or sn, cached))
    return result


def scan_index(input_rows, key_function):
    result = defaultdict(list)
    for row in input_rows:
        key = key_function(row["sample_id"])
        if key:
            result[key].append(row)
    return result


def scan_text(rows):
    return join(f'{r["sample_id"]} → {r["Client_ID_MSSupdate"]}'
                f' [raw client {r["client_id"]}, fraction {r["sample_prop"]}, '
                f'{r["records"]} records, {r["n_window"]} screened in window]' for r in rows)


def write_rows(filename, rows):
    fields = list(dict.fromkeys(field for row in rows for field in row))
    with (OUTPUT / filename).open("w", newline="", encoding="utf-8-sig") as out:
        writer = csv.DictWriter(out, fieldnames=fields)
        writer.writeheader()
        writer.writerows(rows)
    with (OUTPUT / filename).open(newline="", encoding="utf-8-sig") as source:
        assert sum(1 for _ in csv.DictReader(source)) == len(rows)
    print(f"{filename}: {len(rows)} rows")


def map_containers(process, metadata, names, multiplier, util, scans):
    keys = set(scans["comb"]) | set(scans["final"])
    keys |= {k for k in process.keys() | metadata.keys() | multiplier.keys() if container_key(k)}
    result = []
    for key in sorted(keys, key=lambda k: int(k.split("_")[1] if "_07DEC23" in k
                                             else k.rsplit("_", 1)[1])):
        md = metadata[key]
        names_rows = [r for r in names.values()
                      if key in {lookup_key(c.value) for c in r[:3]}]
        label = join(r[2].value for r in md)
        literal = field_id(label)
        matt, line = util.get(label.strip(), (None, None))
        stated = literal if FIELD_ID.fullmatch(literal) or re.match(r"^[A-Z]{3}\d{8}_", literal) else None
        expected = matt or stated
        row = dict(container=int(key.split("_")[1] if "_07DEC23" in key else key.rsplit("_", 1)[1]),
                   lab_id=key, batch=join(r[0].value for r in md),
                   worksheet_client_verbatim=label,
                   client_from_worksheet=stated, client_from_matt_crosswalk=matt,
                   matt_util_line=line, worksheet_cells=evidence(c for r in md for c in r[:4]),
                   grade="ANSWERED" if stated else "SUPPORTED" if matt else "NOT ANSWERED",
                   names_cells=evidence(c for r in names_rows for c in r if c.value is not None),
                   multiplier_cells=evidence(c for r in multiplier[key] for c in r[:3]),
                   processing_cells=join(p["cell_evidence"] for p in process[key]))
        if key == "MBMS_06_50":
            row["worksheet_label_issue"] = "Worksheet says Carmel at 56 cm. Matt maps to a Salinas surface ID."
        if key == "MBMS_06_38":
            row["worksheet_label_issue"] = "Worksheet depth is 9 cm. Matt maps to a subsurface ID."
        if key == "MBMS_06_22":
            row["worksheet_label_issue"] = "Worksheet depth is 130 cm. Matt maps to a surface ID."
        if key == "MBMS_06_48":
            row["worksheet_label_issue"] = "Matt's literal recode is tentative (_1?)."
        if key == "MBMS_06_07DEC23":
            row["worksheet_label_issue"] = "Processing row's SampleID ends in 6, but its numeric ClientID is 5."
        for version, by_key in scans.items():
            matches = by_key[key]
            observed = sorted({r["Client_ID_MSSupdate"] for r in matches if r["Client_ID_MSSupdate"]})
            row[f"{version}_client_ids"] = join(observed)
            row[f"{version}_scan_evidence"] = scan_text(matches)
            if not matches:
                comparison = "No scan records matched"
            elif not expected:
                comparison = "No worksheet-to-field ID established"
            elif set(observed) == {expected}:
                comparison = "Exact agreement"
            elif observed and {analysis_id(x) for x in observed} == {analysis_id(expected)}:
                comparison = "ID formatting, suffix or year difference"
            else:
                comparison = "Different field assignment"
            row[f"{version}_comparison"] = comparison
        result.append(row)
    return result


def fraction(key, processing, metadata, multiplier):
    volumes = []
    for row in processing[key]:
        total = number(row["sample_amount"])
        analyzed = number(row["total_analyzed"])
        if total and analyzed:
            volumes.append(analyzed / total)
    meta = [number(r[3].value) for r in metadata[key] if r[3].value is not None]
    mult = [number(r[2].value) for r in multiplier[key] if r[2].value is not None]
    ratios = [number(p["filter_ratio"]) for p in processing[key] if p["filter_ratio"] is not None]
    values = set(volumes + meta + mult)
    if len(values) != 1 or not all(v is not None and 0 < v <= 1 for v in values):
        return None, f"Volumes, Metadata or Multiplier missing or conflict ({join(sorted(map(str, values)))})"
    p = values.pop()
    if any(r is None or not math.isclose(r, p, rel_tol=1e-6) for r in ratios):
        return None, "FilterRatio conflicts with worksheet volume or percentage fields"
    return p, "Analyzed / decanted lab volume" if volumes else "Recorded SamplePercent"


def compare_factors(rdata, scans, processing, metadata, multiplier):
    by_id = defaultdict(list)
    for key, records in scans["comb"].items():
        for r in records:
            if r["sample_type"] == "river water":
                by_id[analysis_id(r["Client_ID_MSSupdate"])].append((key, r))
    results = []
    volume = rdata["sample_volume_L"]
    for entry in rdata["pipeline"]:
        sample = entry["id"]
        records = by_id[sample]
        keys = list(dict.fromkeys(key for key, _ in records))
        fs = {key: fraction(key, processing, metadata, multiplier) for key in keys}
        assert records and sum(r["n_window"] for _, r in records) == entry["n_window"], sample
        assert all(r["sample_prop"] and r["sample_prop"] > 0 for _, r in records), sample
        n = entry["n_window"]
        counts = {key: sum(r["n_window"] for k, r in records if k == key) for key in keys}
        per_scan = sum(r["n_window"] / r["sample_prop"] for _, r in records) / volume
        concentration = effect = factor = None
        if all(f[0] is not None for f in fs.values()):
            scaled = sum(counts[k] / fs[k][0] for k in keys)
            concentration = scaled / volume
            effect = concentration - entry["conc_L"]
            if n:
                factor = scaled / n
            elif len({f[0] for f in fs.values()}) == 1:
                factor = 1 / next(iter(fs.values()))[0]
        statuses = {
            "CRR20250313SD": "Old file assigns 120 to surface. Published subsurface uses 122 only.",
            "SLR20240122SS": "Containers 24 and 28 have different fractions. Weight each container's counts.",
            "SRR20250403SS": "Containers 136 and 138 have different fractions. Weight each container's counts.",
        }
        notes = statuses.get(sample, "")
        results.append(dict(
            **entry, grade="SUPPORTED" if effect is not None else "NOT ANSWERED",
            differs=abs(effect) > 1e-10 if effect is not None else None,
            worksheet_effective_factor=factor, worksheet_conc_L=concentration,
            change_per_L=effect, contribution_to_change_in_mean_L=(
                effect / len(rdata["pipeline"]) if effect is not None else None),
            comb_particle_fraction_conc_L=per_scan,
            worksheet_fractions=join(f"{k}: {fs[k][0]} ({fs[k][1]})" for k in keys),
            worksheet_inverse_factors=join(f"{k}: {1 / fs[k][0]:.12g}" for k in keys if fs[k][0]),
            screened_counts_by_container=join(f"{k}: {counts[k]}" for k in keys),
            comb_sample_props=join(f'{k}: {r["sample_prop"]}' for k, r in records),
            final_sample_props=join(f'{k}: {r["sample_prop"]}' for k in keys for r in scans["final"][k]),
            notes=notes,
            worksheet_evidence="\n".join(
                [evidence(c for k in keys for r in metadata[k] for c in r[:4]),
                 evidence(c for k in keys for r in multiplier[k] for c in r[:3])]
                + [p["cell_evidence"] for k in keys for p in processing[k]]),
        ))
    return results


def control_kind(key, label):
    if LFB.search(key):
        return "lab-fortified spike"
    if re.search(r"PRCDRL|_PB(?:_|$)", key):
        return "procedural (laboratory reagent blank)"
    if "AIR" in key or "AIR" in label or "ARBLNK" in key:
        return "laboratory air" if key.startswith("MIPPR_") else "field air"
    if re.search(r"WATER|4OZ", f"{key} {label}"):
        return "field water"
    if key.endswith("_AB"):
        return "possible air blank (suffix only)"
    return "field blank (medium unspecified)"


def controls(processing, metadata, multiplier, names, particles):
    blanks, spikes = [], []
    # Preserve unlinked scan stages as their own entries. These aliases are
    # stated on Names or differ only by the absent MBMS token.
    aliases = {
        "MIPPR_LFB02_23JUL24": "MIPPR_LFB02_18JUL24",
        "MIPPR_LFB3_12MAR24": "MIPPR_MBMS_LFB3_12MAR24",
        "MIPPR_LFB4_12MAR24": "MIPPR_MBMS_LFB4_12MAR24",
        "MBMS_7DEC23_7": "MBMS_07_07DEC23",
        "MIPPR_PB_07FEB25": "MIPPR_PB_7FEB25",
    }
    sources = defaultdict(lambda: dict(metadata=[], multiplier=[], names=[], processing=[]))
    for kind, index in (("metadata", metadata), ("multiplier", multiplier),
                        ("names", {k: [v] for k, v in names.items()}),
                        ("processing", processing)):
        for key, rows in index.items():
            if not rows:
                continue
            label = join(c.value for r in metadata.get(key, []) for c in r[2:3])
            if CONTROL.search(key) or CONTROL.search(label) or LFB.search(key):
                sources[aliases.get(key, key)][kind].extend(rows)
    for key, data in sorted(sources.items()):
        md, mult, nm, prep = (data[k] for k in ("metadata", "multiplier", "names", "processing"))
        label = join(r[2].value for r in md)
        kind = control_kind(key, label.upper())
        batches = join([r[0].value for r in md] + [p["batch"] for p in prep])
        if not batches:
            if "7FEB24" in key or "12MAR24" in key:
                batches = "MBMS_01 (by dated names)"
            elif key == "MIPPR_PB_06MAR25_RESID" or "LFB06_06MAR25" in key:
                batches = "MBMS_06C (by dated names and neighboring Multiplier rows)"
        matches = {
            version: [r for r in particles[version]
                      if any(lookup_key(r["sample_id"]) == k or
                             lookup_key(r["sample_id"]).startswith(k + "_")
                             for k in [key] + [a for a, target in aliases.items() if target == key])]
            for version in ("comb", "final")
        }
        selected = prep or [{}]
        for processing_row in selected:
            note = processing_row.get("notes")
            row = dict(
                **processing_row, control_id=key, type=kind, worksheet_client_label=label,
                worksheet_batch=batches,
                worksheet_grade="NOT ANSWERED" if key.endswith("_AB") else "ANSWERED",
                metadata_evidence=evidence(c for r in md for c in r[:4]),
                multiplier_evidence=evidence(c for r in mult for c in r[:3]),
                names_evidence=evidence(c for r in nm for c in r),
                processing_status=("Digestion timestamps recorded" if processing_row.get("digestion_start")
                                   else "Density timestamps recorded" if processing_row.get("ds_start")
                                   else "Sieve or partial entry" if processing_row.get("sieve")
                                   else "Listed only"),
                comb_scan_evidence=scan_text(matches["comb"]),
                final_scan_evidence=scan_text(matches["final"]),
            )
            for version, found in matches.items():
                row[f"{version}_window_records"] = sum(r["n_window"] for r in found) if found else None
                row[f"{version}_plastic_records_all_sizes"] = (
                    sum(r["plastic_records"] for r in found) if found else None)
                if key == "MIPPR_MBMS_PRCDRLBLNK_7FEB24":
                    for stage in ("PstKOH", "PstDS"):
                        at_stage = [r for r in found if stage.upper() in lookup_key(r["sample_id"])]
                        row[f"{version}_{stage}_window_records"] = (
                            sum(r["n_window"] for r in at_stage) if at_stage else None)
            if kind == "lab-fortified spike":
                row.update(
                    documented_particle_number_or_count=note if note and "PA66" in note else None,
                    polymer="PA66" if note and "PA66" in note else None,
                    stated_size="500 µm sieve fraction" if note and "PA66" in note else None,
                    particle_size_grade="NOT ANSWERED",
                    added_amount_grade=("SUPPORTED" if note == "20 PA66" else "NOT ANSWERED"),
                    recovery_percent=None, recovery_grade="NOT ANSWERED",
                )
                spikes.append(row)
            else:
                blanks.append(row)
    return blanks, spikes


def prose_sentences(path):
    lines = run_stdout(["pandoc", str(path), "-t", "plain", "--wrap=none"]).splitlines()
    return [(i, sentence) for i, line in enumerate(lines, 1)
            for sentence in re.split(r"(?<=[.!?])\s+(?=[A-Zµ])", line)]


def methods_audit(book):
    # Lead-ins identify individual sentences in pandoc's stdout. A missing
    # lead-in fails so this matrix cannot silently audit a different draft.
    specs = [
        ("main", "Each ISCO unit pumped", "Field volume", "NOT ANSWERED", "MBMS_01!C5:C14, MBMS_07!X26:Y32",
         "Recorded laboratory and decanted volumes are separate from field pump volumes."),
        ("main", "Field blanks (one per river", "Field blank collection", "SUPPLEMENT", "Metadata!C5,C51,C57:C58,C130; MBMS_07!AC32",
         "Identify the actual paired water blanks, including Salinas 3 April. Worksheet does not give the field collection frequency or protocol."),
        ("main", "Samples were preserved with", "Field storage", "SUPPLEMENT", "MBMS_06!M2,M26; MBMS_07!L2,L26,AC26",
         "Batch dates document a delay to digestion exceeding one year for some 2024 samples. This does not establish how long they remained in isopropanol. Refrigerated seawater storage during instrument downtime is explicit for CRR20250318SS."),
        ("main", "Samples underwent size separation", "Sieve size and sequence", "SUPPLEMENT", "MBMS_01!D5:D14,M5:M14,AK5:AK14; MBMS_06!C2:H38; MBMS_07!C2:G32; Notes!B10:B13",
         "December material was pre-filtered at 500 µm. Several containers were sieved at 20 µm after KOH. Later batches list 20 µm before digestion. The field 54 µm sieve is outside the worksheet record."),
        ("main", "For microplastics (> 20", "KOH and seawater filtration", "CONTRADICTS / SUPPLEMENTS", "MBMS_01!E5:J14,S5:S14; MBMS_06!I2:N38,Q2:Q38; MBMS_07!H2:M32,P2:P32",
         "Early seawater explicitly says Seawater Filtered to 5um. Other river entries say Seawater. Glass fiber, <1 µm and Belmont Pier are not substantiated. River rows list 20% KOH stock, 125 or 300 mL, with dates and batch temperatures in the processing CSV."),
        ("main", "The density of seawater (about", "Density and flotation", "CONTRADICTS SINGLE VALUE", "MBMS_01!R5:R14; MBMS_06!P2:P38; MBMS_07!O2:O32; MBMS_02!L2; MBMS_03!O15",
         "River rows explicitly enter 1.02 where populated. MBMS_02 lists 1.04 g/ml and MBMS_03 lists 1.045 for different matrices/controls. At equilibrium, particles denser than their solution tend to sink. Typical polyester/PET, PVC, PA66, PMMA, PC and solid PS exceed 1.02; solid PS near 1.04–1.05 can be close at 1.045. This is an inference about typical materials, not a recovery measurement."),
        ("main", "The decanted density fluid", "Filter and timing", "SUPPLEMENT", "MBMS_01!M5:N14,W5:X14,AF13:AI14; MBMS_06!T2:X38; MBMS_07!S2:W32,AC13,AC18",
         "Populated river membrane fields generally say stainless steel, 5 µm and 25 mm. Separate initial filters, split aliquots and impacted-filter transfer are documented."),
        ("main", "Initially, the entire sample", "Operational denominator", "QUALIFIES", "Notes!B12:B13; MBMS_06!AD2,Y5:AA5; MBMS_07!AC12:AC21",
         "A whole aliquot can mean the full decanted top layer was analyzed. The ratio does not scale back to the material left below the decant."),
        ("main", "Later, analysis was limited", "Aliquot selection", "SUPPLEMENT", "Notes!B13; MBMS_06!X26,X28; MBMS_07!X18:Z19,AC18",
         "Notes describe visual selection by sediment. Filter counts can represent multiple portions of one decant or transfer following filter impact."),
        ("main", "We multiplied each particle count", "Aliquot factor", "QUALIFIES", "MBMS_06!Y3:AA5; MBMS_07!X18:Z19,X30:Z31; Metadata!D117:D118,D128:D129",
         "Pipeline uses summary extrapolated count divided by raw count. Worksheet supports per-container scaling of the analyzed portion of the decant. See factor_comparison.csv for all 57 samples."),
        ("main", "Four samples from December 2023", "Early-stage scans", "QUALIFIES", "Metadata!C2:C9; MBMS_01!Q5:Q12,AK5:AK12",
         "Worksheet supports distinct Carmel container entries and paired procedures within 02, 04, 09 and 16. The new file assigns both scan stages of 16 to Pajaro subsurface."),
        ("main", "We could not establish whether", "Count overlap", "SUPPLEMENT", "MBMS_01!AK5:AK12,Y7,Y10; MBMS_06!AD59",
         "Evidence of reworking material does not give a particle-level count rule. Spike residual scanning is explicit elsewhere."),
        ("main", "Two samples were scanned after", "Repeat density separation", "SUPPLEMENT", "MBMS_01!AA7:AI14,Y7,Y10:Y11,Y13:Y14",
         "Five December river containers log a second separation start. This count is distinct from the number of samples with multiple dated scan stages. A third separation has no separate worksheet entry."),
        ("main", "In addition, two laboratory filter numbers", "Container labels", "QUALIFIES", "Metadata!B7:C9; MBMS_01!A10:B12",
         "Current combined file splits both labels. Worksheet and new file agree on Salinas subsurface for 11 and Pajaro subsurface for 16."),
        ("main", "One spike, one procedural blank", "Control frequency", "NOT ANSWERED", "MBMS_01!A2:A4,A15; Metadata!A67:B83,A121:B123,A144:B146",
         "Batch controls are documented. Processing of each listed air blank and a universal one-per-20 frequency are not established."),
        ("main", "Spikes consisted of", "Spike composition", "CONTRADICTS INCOMPLETE LIST", "MBMS_03!AC16:AC17; MBMS_06!AD59:AD60",
         "Worksheet explicitly adds a PA66 spike material to the evidence. The listed polyethylene, polyolefins, cellulose acetate and PVC dust are not tied to individual worksheet spikes."),
        ("main", "The amounts added were not", "Spike amounts and recovery", "QUALIFIES", "MBMS_03!AC16; MBMS_06!AD60",
         "20 PA66 is a possible added count. 12 PA66 is a count on the 500 µm screen. Complete added counts, sizes and recoveries remain unavailable."),
        ("main", "Blank filter paper was used", "Air blank processing", "SUPPLEMENT", "MBMS_03!AC5; MBMS_06!B42,B61; MBMS_07!B24,B49,B59",
         "One field air blank notes possible dissolved paper. Lab air controls are listed without processing detail."),
        ("main", "In the laboratory, a procedural blank scanned", "7 February 2024 blank identity", "QUALIFIES", "MBMS_01!A2,R2:U2; Metadata!B12; Multiplier!A107:A110",
         "One procedure entry and a shared alias support one blank with two scans, but the workbook does not link the post-KOH filter to that aliquot. The counts come from the combined particle file."),
        ("SI", "That blank and the one with 4", "7 February 2024 blank identity", "SUPPLEMENT", "MBMS_01!A2,R2:U2; Metadata!B12; Multiplier!A107:A110",
         "Workbook adds one seawater separation log for the shared blank label and no second unique blank ID. Retain uncertainty over independence."),
        ("SI", "The laboratory summary also lists 13", "Salinas field blank coverage", "UPDATE FOR NEW FILE", "Metadata!B130:D130; MBMS_07!A32:AC32",
         "Container 140 was processed. Part_dets_final contains particle records. The statement applies to the old analysis file."),
        ("SI", "The laboratory ran spikes of", "Spike composition", "CONTRADICTS INCOMPLETE LIST", "MBMS_03!AC16; MBMS_06!AD60",
         "Add PA66 as worksheet evidence. The worksheet does not assign the listed polymers to particular LFBs."),
        ("SI", "The records contain counts from five", "Spike evidence and recovery", "SUPPLEMENT", "MBMS_03!AC16:AC17; MBMS_06!AD59:AD60; MBMS_07!AC47",
         "Distinguish the possible 20 PA66 addition from 12 counted at 500 µm and separate QC residual filters. Recovery remains undetermined."),
        ("SI", "The seawater used for separation", "Density and flotation", "CONTRADICTS SINGLE VALUE", "MBMS_01!R5:R14; MBMS_06!P2:P38; MBMS_07!O2:O32; MBMS_03!O15",
         "Use 1.02 where recorded for rivers. Do not apply the 1.045 value for MBMS_03 to the river samples."),
        ("SI", "Four samples (Carmel surface", "Stage comparison pairing", "QUALIFIES", "Metadata!C2:C9; MBMS_01!AK5:AK12",
         "The worksheet and new export move 16's pre-separation scan from Pajaro surface to subsurface. Carmel paired scan labels need container-level treatment."),
        ("SI", "Polymers denser than the fluid", "Before/after contrast", "QUALIFIES", "Metadata!C2:C9; MBMS_01!AK5:AK12",
         "Reclassifying sample IDs or changing the density assumption would require recomputing the contrast. This audit keeps particle counts and labels fixed for the factor comparison."),
        ("SI", "We could not determine whether", "Count overlap", "SUPPLEMENT", "MBMS_01!Y7,Y10,AK5:AK12",
         "Filter soaking, scraping and rinsing support material carryover. Particle-by-particle overlap remains unknown."),
        ("SI", "Of the 65 numbers in the river", "Container labels", "UPDATE FOR NEW FILE", "Metadata!B7:C9; MBMS_01!A10:B12; Metadata!C117:C118",
         "Worksheet and new file agree on 11 and 16. New file assigns both 120 and 122 to Carmel subsurface, matching the worksheet labels but eliminating the old surface assignment."),
        ("SI", "The records do not show which assignment", "Container labels", "QUALIFIES", "Metadata!C7,C9; MBMS_01!B10,B12",
         "Source records now support one worksheet assignment for each container. Physical labels remain unverified."),
        ("SI", "If different numbers mean different material", "Carmel stages", "SUPPLEMENT", "Metadata!C2:C7; MBMS_01!AK5:AK10",
         "02 and 06 are logged as different Carmel surface containers. 04 is Carmel subsurface and 11 is Salinas subsurface. 04's post-separation filtration is logged but lacks a matched scan label."),
        ("SI", "Samples were digested in 20% KOH", "Digestion range", "SUPPLEMENT", "MBMS_01!F5:J14; MBMS_06!J2:N38; MBMS_07!I2:M32",
         "Add KOH volume, recorded temperatures, durations and missing fields by batch."),
        ("SI", "For three samples (San Lorenzo", "Subsampling differences", "SUPPLEMENT", "MBMS_06!Y3:AA5; MBMS_07!X18:Z19,X30:Z31",
         "Same three samples differ in the worksheet-based comparison with the published pipeline. See factor_comparison.csv for the numerical effect."),
        ("SI", "We took the subsampling factor", "Source and denominator", "QUALIFIES", "MBMS_06!Y3:AA5; MBMS_07!X18:Z19,X30:Z31; Notes!B12:B13",
         "The factor in read_river_samples is extrap_raw / count_raw; lab volume ratios describe the decant, not the 200 L field water volume."),
    ]
    sentences = {
        "main": prose_sentences(Path("docs/Savoca et al._W2W river plastics_main text_R3_clean.docx")),
        "SI": prose_sentences(Path("docs/Savoca et al._W2W river plastics_SI_R3_clean.docx")),
    }
    result = []
    for doc, start, topic, assessment, refs, note in specs:
        matching = [(i, s) for i, s in sentences[doc] if s.startswith(start)]
        assert len(matching) == 1, (doc, start, matching)
        i, quote = matching[0]
        cells = []
        for item in re.split(r"[;,]\s*", refs):
            if "!" in item:
                sn, address = item.split("!")
            else:
                address = item
            selected = book[sn][address]
            if ":" in address:
                cells.extend(c for row in selected for c in row)
            else:
                cells.append(selected)
        result.append(dict(document=doc, pandoc_line=i, topic=topic, draft_sentence=quote,
                           assessment=assessment, worksheet_cells=refs,
                           worksheet_text=evidence(cells), reading=note))
    for sn, addresses, reading in (
        ("MBMS_02", ("W1", "W12", "W13", "W16"), "FilterRatio mixes division directions. W12 is 300/150, while W16 is 150/300."),
        ("MBMS_03", ("X1", "Y1", "Z1", "Z2", "Z15", "AA1"), "FilterRatio mixes division directions. LargeParticleRatio is separate from the small-fraction FilterRatio."),
        ("MBMS_06", ("Y1", "Z1", "AA1", "AB1", "Y5", "Z5", "AA5", "AD5", "C60", "AB60"), "Use analyzed divided by decanted amount for the river small fraction. The 500 µm spike sieve row is separate."),
        ("MBMS_07", ("X1", "Y1", "Z1", "X18", "Y18", "Z18", "AC18"), "The 60 mL scanned across two filters comes from a 100 mL decant."),
        ("Metadata", ("D1", "D50", "D117", "D118", "D128", "D129"), "SamplePercent is a fraction on the 0–1 scale."),
        ("Multiplier", ("A1", "B1", "C1", "C145"), "Multiplier is a tab name. It repeats SamplePercent, the analyzed fraction, rather than displaying its reciprocal."),
    ):
        result.append(dict(topic="Subsampling fields", assessment="SUPPORTED",
                           worksheet_text=evidence(book[sn][address] for address in addresses),
                           reading=reading))
    for row in book["Notes"].iter_rows():
        if any(c.value is not None for c in row):
            result.append(dict(topic="Full Notes tab", assessment="ANSWERED",
                               worksheet_text=evidence(row)))
    for _, row in indexed(book["Names"], 2):
        if any(c.value is not None for c in row[2:]):
            result.append(dict(topic="Names discrepancies and edits", assessment="ANSWERED",
                               worksheet_text=evidence(row)))
    for sheet in book:
        layout = dict(
            hidden_rows=[i for i, d in sheet.row_dimensions.items() if d.hidden],
            hidden_columns=[(k, d.min, d.max) for k, d in sheet.column_dimensions.items() if d.hidden],
            merged=list(map(str, sheet.merged_cells.ranges)),
            state=sheet.sheet_state,
        )
        result.append(dict(topic=f"Worksheet layout: {sheet.title}", assessment="ANSWERED",
                           reading=json.dumps(layout),
                           worksheet_text=evidence(c for row in sheet.iter_rows() for c in row
                                                   if getattr(c, "comment", None))))
    return result


def main():
    sys.stdout.reconfigure(encoding="utf-8")
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--print-csv", action="store_true", help="print each full CSV after writing it")
    args = parser.parse_args()
    book = load_workbook(INPUT)
    cached = load_workbook(INPUT, data_only=True)
    assert tuple(book.sheetnames) == BATCH_SHEETS + ("Notes", "Multiplier", "Metadata", "Names")
    metadata, multiplier = defaultdict(list), defaultdict(list)
    for key, row in indexed(book["Metadata"], 2):
        metadata[lookup_key(key.value)].append(row)
    for key, row in indexed(book["Multiplier"], 1):
        multiplier[lookup_key(key.value)].append(row)
    names = {lookup_key(key.value): row for key, row in indexed(book["Names"], 2)}
    processing = processing_index(book, cached, metadata, names)
    rdata = json.loads(run_stdout(["Rscript", "-"], R_EXTRACT))
    scans = {v: scan_index(rdata[v], container_key) for v in ("comb", "final")}
    containers = map_containers(processing, metadata, names, multiplier, read_client_id_corrections(), scans)
    factors = compare_factors(rdata, scans, processing, metadata, multiplier)
    blanks, spikes = controls(processing, metadata, multiplier, names, rdata)
    check = methods_audit(book)
    processing_rows = [
        {"container": m["container"], "worksheet_client_verbatim": m["worksheet_client_verbatim"],
         "matt_client": m["client_from_matt_crosswalk"], "comb_client_ids": m["comb_client_ids"],
         "final_client_ids": m["final_client_ids"], **p}
        for m in containers for p in processing[m["lab_id"]]
        if not CONTROL.search(m["worksheet_client_verbatim"])
    ]
    for row in processing_rows:
        batch = row["batch"]
        row["batch_procedural_blanks"] = join(
            b["control_id"] for b in blanks if b["worksheet_batch"] == batch
            and b["type"].startswith("procedural"))
        row["batch_spikes"] = join(
            s["control_id"] for s in spikes if s["worksheet_batch"] == batch)
    assert len(factors) == 57
    assert {m["container"] for m in containers} == {2, 4, 6, 7, 9, 11, 14, 16, 18, 20, *range(22, 141, 2)}
    assert len(processing_rows) == 65
    assert all(f["worksheet_conc_L"] is not None for f in factors)
    old_mean = statistics.mean(f["conc_L"] for f in factors)
    new_mean = statistics.mean(f["worksheet_conc_L"] for f in factors)
    assert round(old_mean, 2) == 0.36
    OUTPUT.mkdir(parents=True, exist_ok=True)
    for name, rows in (
        ("container_map", containers), ("blanks", blanks), ("spikes", spikes),
        ("river_sample_processing", processing_rows), ("factor_comparison", factors),
        ("methods_check", check),
    ):
        filename = f"{name}.csv"
        write_rows(filename, rows)
        if args.print_csv:
            print((OUTPUT / filename).read_text(encoding="utf-8-sig"), end="")
    for row in factors:
        if row["differs"]:
            print(f'{row["id"]}: factor {row["aliquot_factor"]:.9f} → '
                  f'{row["worksheet_effective_factor"]:.9f}; '
                  f'{row["conc_L"]:.9f} → {row["worksheet_conc_L"]:.9f} particles/L')
    print(f"57-sample mean: {old_mean:.9f} → {new_mean:.9f} particles/L")


if __name__ == "__main__":
    main()
