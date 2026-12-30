# Revision plan: Savoca et al., decision letter of 29 December 2026

Source: `docs/Reviews/Decision_Letter_Savoca_et_al_Episodic_river_flow_and_microplastic_transport_to_Monterey_Bay.docx` (major revision).
Text revised: the "SC tracked" copies of the main text and SI in `docs/`, which are the copies the editor assessed.

This plan covers the revision itself. A response letter is out of scope.

**Status, 29 December 2026: analyses, main text and SI are finished. The items in Section 5 still need the authors or the laboratory.** Section 7 records what was found on the way.

**Update, later on 29 December: the current files are the `R1_v2` versions, made after comments on the R1 main text.** `REVISION_PLAN_SC_COMMENTS.md` lists each comment and change. Where that file differs from this one, it applies: the detection limit is now the SWB-MP1-rev1 MDA (item 5.2), results are also shown with field blanks subtracted, and the match cut-off sensitivity (5.4) and polyamide library check (5.5) are out of the paper until Win agrees (`email_to_Win_draft.md`).

**Update: the journal has since assessed R1_v2. `REVISION_PLAN_R2.md` gives the current status.**

## 1. Outputs

| Output | Path |
|---|---|
| Revised main text, tracked against the assessed text | `docs/Savoca et al._W2W river plastics_main text_R1_v2_tracked.docx` |
| Revised main text, clean | `docs/Savoca et al._W2W river plastics_main text_R1_v2_clean.docx` |
| Revised SI, tracked and clean | `docs/Savoca et al._W2W river plastics_SI_R1_v2_{tracked,clean}.docx` |
| New analyses | `R/flux_scenarios.R`, `R/psd_lattice.R`, `R/qaqc_revision.R`, `R/effect_sizes.R`, `R/blank_correction.R`, `R/psd_extrapolation.R` |
| New exports (every new number in the text) | `data_output/manuscript/revision1/*.csv` |
| Independent recomputation | `tools/independent_check/` |

The original Word files are not changed.

## 2. What the data on hand can and cannot settle

Checked before planning:

| Question | Finding | Consequence |
|---|---|---|
| Do the particle counts close? | Yes. 8,840 = 7,148 confident with correlation > 0.66 + 1,195 confident with correlation ≤ 0.66 + 497 rated "possible". The "about 1,200" was the middle group only. 7,202 = 7,148 + 54 particles from sample SRR20250303SD, recovered when its year typo was fixed. | Reconciliation table in SI |
| Polyamide or polyacrylamide? | The matched library spectra can be looked up in the public Open Specy library. 400 of 401 particles match nylon/polyamide spectra; none matches a polyacrylamide. | Label corrected to "polyamides", with evidence |
| Can storm periods start at the exceedance? | Yes. Full November–May hourly records were retrieved from USGS for all four gauges. | Periods redefined by rule |
| Are there spectra or hyperspectral maps? | No. Only the particle-level export is in the repository. | A re-run from raw spectra needs the Moore Institute |
| Are there spike amounts? | No. Lab-fortified blanks have counts but no nominal spike numbers. | Recoveries cannot be calculated here |
| Are there measurements below 115 µm at finer resolution? | No. | Option B of item 3.4 (sensitivity illustration only) |
| Were the 500–5000 µm particles confirmed by spectroscopy? | No record of it. | Data withdrawn from the main text |

## 3. Revisions, item by item

Status: **A** = resolved with analysis or text here; **B** = text made correct without the missing information, and the missing information still needed from a named person (Section 5).

### Priority 1

| # | Request | Action | Where | Status |
|---|---|---|---|---|
| 1.1 | Re-run and reconcile counts | Independent Python recomputation from the unfiltered particle export (separate code, no shared functions); reconciliation table from raw records through every filter to each reported n | SI table; Methods | A for particle records; B for raw spectra |
| 1.2 | Close OPEN items | Section 5 below; text written so that it is true whatever the answers are | Both | B |
| 1.3 | DOI archive | Archive metadata prepared (`.zenodo.json`); availability statement lists contents; DOI added when minted | Availability statement | B |
| 1.4 | Laboratory-summary data | **Remove** all SI results that depend on it (old Tables S1, S11, the 50–500 µm columns of S9, Figs. S7–S10) and the "similar flux" comparison. Only the subsampling factor still comes from that file, and the text says so | SI; Results | A |
| 2.1 | C–Q analysis | Mixed models of log concentration on specific discharge, hydrograph limb and time since first high flow, on dates pooled across rivers | Main text, SI figure and table | A |
| 2.2 | Flux envelope | Constant, rating-curve and supply-limited scenarios; Carmel with and without 7 December | Main text Table 2 | A |
| 2.3 | Storm definition | "First high-flow period": starts the first hour flow exceeds the 90th percentile of daily flow for > 12 h, ends when flow stays below it for ≥ 24 h. Rule set from discharge alone. 85th/95th percentile sensitivity. The word "storm period" is dropped for these windows | Methods, Results, Fig. 5 | A |
| 2.4 | Title | New title without a causal claim; "estimated export" wording | Title | A |
| 3.1 | Defensible interval | Log-normal model with within-river variance pooled across rivers; coverage checked by simulation; percentile bootstrap no longer quoted in the abstract | Abstract, Results | A |
| 3.2 | Uncertainty budget | Monte Carlo budget: concentration, blanks, subsampling, discharge, gauge-to-site; recovery shown separately as a scenario from a published interlaboratory study | SI table; Results | A (recovery B) |
| 3.3 | No annual implication | Share of November–May discharge stated beside the flux every time | Throughout | A |
| 4.1 | Estimator | Likelihood that respects the 25 µm pixel lattice; weights by subsampling factor; partial pooling among rivers. Estimator chosen on simulated error, not on the answer it gives | Methods, SI | A |
| 4.2 | Option B | 1–5000 µm value removed from abstract, synopsis and Conclusions as a finding; shown as a range | Throughout | A |
| 5.1 | Recoveries | State that size-resolved recoveries are not available and what published values imply | Methods, limitations | B |
| 5.2 | LOD/LOQ | Blank-based detection and quantification limits; samples flagged; mean with censored samples bounded; number of blanks behind each percentage | SI tables; Results | A |
| 5.3 | 500–5000 µm data | **Withdraw** from abstract, main text, Table 1 and Fig. 2; SI keeps counts beside blank counts, labelled unconfirmed | Throughout | A |
| 5.4 | Verification subsample | Draw a stratified random list for manual checking; report how results change with stricter correlation thresholds | SI; `verification_subsample.csv` | B |
| 5.5 | Polymer label | Corrected, with library evidence | Throughout | A |

### Priority 2

| # | Request | Action | Status |
|---|---|---|---|
| 6 | Null results | Ratios among rivers, seasons and depths with 95% CIs, minimum detectable ratios and equivalence bounds; buoyancy conclusion reworded to "no evidence of vertical sorting" | A |
| 7a | Density separation | Compare polymer make-up of scans made before and after density separation in the four samples that have both; state direction of bias in abstract | A |
| 7b | KOH digestion | Limitation with citation; temperature and duration requested | B |
| 7c | Protocol change | Test whole-sample against subsampled samples; headline values without scans made before density separation | A |
| 7d | Length step, fibers, sieve axis | State measurement step at the lower limit, and what sieving on the second dimension means for the upper limit and fibers | A |
| 8 | Novelty | Cite the CCLEAN pilot study, Haverson et al., Tanaka & Nihei and Murphy-Hagan et al.; claim limited to particle-resolved, multi-season µFTIR data; framing rebuilt around size dependence and sampling-date clustering | A |
| 9 | Flux scope | Size range, assumption, rivers, period, retention and gauge location beside each flux; "to coastal waters" removed; lagoon and floodplain retention discussed (the Meuse result is for plastic > 2.5 cm, which the letter does not mention) | A |

### Priority 3

| # | Request | Action |
|---|---|---|
| P3-1 | Lost Introduction text | The text is in the file, but citation fields share a run with body text and converters drop both. Fields moved to their own runs. PSD defined at first use |
| P3-2 | References | Waldschläger, Aban and White added or numbered; unused SI reference removed; all citations renumbered in order |
| P3-3 | Significant figures | Two significant figures for concentrations and fluxes and their intervals |
| P3-4 | Fig. 4 caption | States that the polyethylene difference was not significant |
| P3-5 | "Season 2" | Defined; table of sampling dates by river and season |
| P3-6 | Duplicate samples | Affects 500–5000 µm data only, now in SI and labelled |
| P3-7 | SI clean-up | Ghost tables, contents list, Fig. S1 typo and image, cross-references |
| P3-8 | Conflict of interest | Roles described from what the manuscript already documents; authors to confirm |

## 4. Orchestration

Codex does the analysis code, the independent recomputation and the final review. Claude plans, checks each result against the data, writes the text and builds the Word files. Each Codex job owns its own files, so the first five run at the same time.

| Job | Who | Owns | Done when |
|---|---|---|---|
| T0 Feasibility checks, gauge records, library lookup, literature | Claude | `data_input/usgs/hourly_*.csv` | Done |
| T1 Flux, C–Q, high-flow periods, uncertainty budget | Codex | `R/flux_scenarios.R` + test | Exports written, coverage simulated, tests pass |
| T2 Size-distribution estimator and rescaling sensitivity | Codex | `R/psd_lattice.R` + test | Simulation shows which estimator is stable; exports written |
| T3 Reconciliation, LOD/LOQ, protocol and density-separation tests, verification list | Codex | `R/qaqc_revision.R` + test | Counts close exactly; exports written |
| T4 Effect sizes, equivalence, sampling-date table, Fig. 2 | Codex | `R/effect_sizes.R` + test | Exports written, tests pass |
| T5 Independent recomputation in Python | Codex | `tools/independent_check/` | Agrees with R, or differences explained |
| G1 Check T1–T5 against raw data; decide wording | Claude | – | No unexplained number |
| T6 Word files | Claude | `docs/*_R1_*.docx` | Rejecting all changes reproduces the assessed text; validator passes; pages inspected |
| T7 Review of code, numbers in text against exports, and letter coverage | Planned for Codex (read-only); done by Claude, because Codex reached its usage limit | – | Findings fixed or listed |

Order: T0 → (T1, T2, T3, T4, T5 in parallel) → G1 → T6 → T7 → fixes.

Rules for every job: use `R/river_data.R` for data; never type a result into text by hand; no job edits another job's files; scripts finish in about a minute.

## 5. Information only the authors or the laboratory can supply

The revised text is correct without these, but the letter asks for them before resubmission. Each has a Word comment at the relevant sentence.

| # | Owner | Needed |
|---|---|---|
| 1 | Moore Institute | Other departures from SWB-MP1-rev1; KOH temperature and duration |
| 2 | Moore Institute | Confirm the subsampling factor (total / analyzed volume, 1–10) |
| 3 | Moore Institute | Spike amounts and sizes, so recoveries by size and polymer can be calculated |
| 4 | Moore Institute | How the summary counts were derived (now unused except for the subsampling factor) |
| 5 | Moore Institute | Spectra or hyperspectral maps for the archive and for a re-run |
| 6 | Hazel Vaquero | Confirm the 0.66 threshold, OpenSpecy 1.5.3 and R 4.4.2 |
| 7 | Hazel Vaquero | Manual check of the spectra in `verification_subsample.csv` |
| 8 | Matthew Savoca | Confirm the duplicate 500–5000 µm samples; any spectroscopy on those particles |
| 9 | Win Cowger | Review the size-distribution method and the extrapolation wording |
| 10 | Matthew Savoca | Intake depths for "surface" and "subsurface"; sampling times, if recorded; the field-blank schedule |
| 11 | Matthew Savoca, Moore Institute | Whether samples CRR20250313SS and SRR20250314SD belong in the data set |
| 12 | Moore Institute | Whether scans made before and after density separation cover the same material (four December 2023 samples) |
| 13 | All | Author roles for the conflict-of-interest statement; mint the archive DOI |

## 6. Decisions that change earlier project rules

The letter requires these; `AGENTS.md` is updated to match, marked as awaiting PI confirmation.

1. The 1–5000 µm concentration is a sensitivity illustration, not a headline result.
2. Rescaling uses partially pooled slopes and subsampling weights, not separate river slopes from raw counts.
3. The flux covers rule-based high-flow periods, not the earlier calendar windows.
4. The laboratory 50–500 µm summary and the 500–5000 µm counts are no longer used for results.

## 7. Status and findings

T0 to T6 are done. T1 to T5 were done by Codex. For T7, Claude recomputed the numbers typed into the text, went through the letter item by item, and recomputed the rating-curve and supply-limited fluxes with separate code (22.7 and 30.7 billion, the same as the R results). Codex later reviewed the v2 code, exports and text; its findings were fixed.

| Finding | Effect |
|---|---|
| Four December 2023 samples keep scans made both before and after density separation. If these cover the same material, the counts are doubled | Mean 0.36 or 0.32 per litre; flux 39 or 25 billion. Both are in the text |
| The spectral-match cut-off matters more than any other choice (not in the v2 paper) | Mean 0.36 at 0.66, and 0.28, 0.17 and 0.091 at 0.70, 0.75 and 0.80. Only a manual check can settle it |
| 43 of 57 samples are below the MDA from field blanks (v2); without the two most contaminated blanks, 19 are | Stated in Results and Table 1 |
| River samples hold no more 500–5000 µm particles than blanks do | Data withdrawn |
| One laboratory blank (28 July 2025) had 15 particles in the source file but 5 in the SI | Table S8 corrected; total 183, not 173 |
| Two samples have particle records but no plastic in the laboratory summary, so they are not among the 57 | Including them gives a mean of 0.35 |
| Sampling times are not in the data | Concentration–flow analysis uses daily flow; drawing hourly flows at random leaves the slope between -0.26 and -0.14 |
| Main-text reference 46 (Geyer et al.) and SI reference 7 were not cited in the text | Removed |

## 8. Before resubmission

1. Close the items in Section 5 (each has a Word comment in the tracked files).
2. Read the tracked files. The comments from the earlier round stay in the original files and were not copied.
3. Commit and push the code and exports, then deposit the release. `.zenodo.json` has the metadata but no licence, because the README licenses only the code.
4. The provenance documents in `docs/provenance/` still compare against the earlier text.
