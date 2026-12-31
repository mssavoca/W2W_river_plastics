# Revision 3: status against the decision on R2

**Superseded 2026-12-31 by [REVISION_PLAN_R4.md](REVISION_PLAN_R4.md).** R3 numbers rest on the January particle export.

Source: `Decision_Letter_on_Revision_R2_...docx` (minor revision, conditional). Status on 30 December 2026. The editor will consider acceptance without another full review if conditions 1–4 are closed; another round follows only if that changes the headline numbers or the polymer composition.

## Files

| Output | Path |
|---|---|
| Main text and SI, tracked against the R2 text the editor assessed, and clean | `docs/Savoca et al._W2W river plastics_{main text,SI}_R3_{tracked,clean}.docx` |
| Point-by-point response (draft; brackets to resolve) | `docs/Reviews/Response_to_R2_decision_DRAFT.docx` |
| Emails to Win and to the co-authors (drafts, not sent) | `docs/Reviews/email_to_Win_draft.md` |
| Exports behind the new numbers | `data_output/manuscript/revision3/` (`R/revision3.R`) |

## Conditions

| # | Condition | Status | What was done in R3 | Still needed, and from whom |
|---|---|---|---|---|
| 1 | Check 270 spectra; polyacrylamide share; label | **Open** | – | The check (Hazel); label (Win) |
| 2 | Scans and filter labels | **Open** | Effect calculated: Table S25, SI text on filter labels | Written answers (Moore Institute) |
| 3 | 13 missing field blanks | Done as the letter allows | "Nine of at least 22" stated throughout; MDA for five sets of blanks (Table S5) | Particle records, if they exist (Moore Institute) |
| 4 | DOI archive | **Open** | – | Spectra (Moore Institute); deposit (Scott) |
| 5 | Scope of the flux range; second season | Done | Abstract, synopsis, Results, Conclusions, Table 2 | – |
| 6 | Method record | **Partly open** | Three samples with differing subsampling factors named | KOH, SOP departures, spikes (Moore Institute); depths, blank schedule (Matt) |
| 7 | Two excluded samples; times of day | **Open** | – | Decision and field sheets (Matt, Moore Institute) |
| 8 | Conflict of interest, roles, funding | **Open** | – | Everyone |
| 9 | One basis for polymer shares | Done | Scaled for subsampling: abstract, Results, Table S24 | – |
| 10 | Empty table shells | Done | Tables edited in place | – |
| 11 | Table S10, other slopes | Done | Mention dropped | – |
| 12 | Table 2 totals | Done | Captions | – |
| 13 | Title | **Open** | – | Everyone |

## What the filter numbers show

- 65 filter numbers; only MBMS_11 and MBMS_16 are assigned to two samples each.
- The laboratory summary lists 287 particles for SRR20231207SD, more than the 193 plastic records assigned to it, so it probably counted all of MBMS_11 as Salinas subsurface. Not proof: the summary counts cannot be reproduced.
- Only MBMS_09 and MBMS_16 were scanned both before and after separation. The earlier Carmel scans (MBMS_02, MBMS_04) have other numbers than the later ones, so they may be different material that should be kept.
- Flux at constant concentration under other readings: 260–300 billion (paper: 280). The lowest scenario stays at 140.
- Samples with `_1` and `_2` parts are assumed to be one 200 L sample. If they were two, their concentrations would be too high. Asked in the co-author email; not in the paper.

## Choices to confirm (Scott)

1. Laboratory summary counts are now used for one thing besides the subsampling factor: testing the MDA and the labels. They are not used for any main result.
2. The email recommends including the two excluded samples unless something went wrong with them.
3. Polyamides are 0 of 213 particles before separation and 13 of 99 after it on the same two filters. This is in Win's email only (`separation_pairs.csv`). It bears on conditions 1 and 2, and on the sentence in the Results that contamination was probably not the main source of the polyamides.
4. Codex also questioned calling the values for dense polymers "lower bounds" (losses of light polymers would change shares too). Left as is: the editor has accepted that wording.

## When answers arrive

- **Labels:** correct them in the shared ingestion (`R/river_data.R`), then rerun every river script. `by_number` in `label_readings.csv` shows what to expect.
- **Scans, spectra check:** as in `REVISION_PLAN_R2.md`.
- **Word edits** are made in Word. `build_r3.py` starts from the R2 files and would lose them.

## Checks

- `tools/independent_check/check_r3.py` (written by Codex from a specification, without seeing the R code) agrees on 144 of 144 values.
- Rejecting all changes reproduces the R2 text; the Word validator passes for both tracked files.
- Codex reviewed the R3 text against the letter. Its points were adopted except as noted above. It has not reviewed the response or the emails.
