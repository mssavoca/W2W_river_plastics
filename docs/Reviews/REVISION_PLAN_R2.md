# Revision 2: status against the decision on R1

Source: `Decision_Letter_on_Revision_R1_...docx` (minor revision, conditional). Status on 29 December 2026.

**Superseded by `REVISION_PLAN_R3.md` for current status.**

## Files

| Output | Path |
|---|---|
| Main text and SI, tracked against the R1_v2 text the editor assessed, and clean | `docs/Savoca et al._W2W river plastics_{main text,SI}_R2_{tracked,clean}.docx` |
| Point-by-point response, with the statement on open items (draft; brackets to resolve) | `docs/Reviews/Response_to_R1_decision_DRAFT.docx` |
| Emails to Win and to the co-authors (drafts, not sent) | `docs/Reviews/email_to_Win_draft.md` |
| Sheet for the blind check of 270 spectra | `data_output/manuscript/revision2/verification_sheet.csv` (answers in `verification_key.csv`) |
| Exports behind every new number | `data_output/manuscript/revision2/` |

## Conditions

| # | Condition | Status | What was done | Still needed, and from whom |
|---|---|---|---|---|
| 1 | Check 270 spectra by hand | **Open** | Blind sheet and scoring code | The check (Hazel); the spectra (Moore Institute) |
| 2 | Frame data against the MDA | Done | Abstract, Table S23, `R/censored_concentration.R` | – |
| 3 | Scans before and after density separation | **Open** | Abstract leads with the range; Table S24 | Same or different material? (Moore Institute) |
| 4 | DOI archive | **Open** | `.zenodo.json` ready | Spectra (Moore Institute); deposit (Scott) |
| 5 | Comparable unit for flux | Done | November to May in every river, `R/flux_season.R`, Table 2, Fig. 5, Tables S18-S20 | – |
| 6 | Spike recovery | Done as the letter allows | 60-70% case kept; stated as a limitation | Spiked amounts, if they exist (Moore Institute) |
| 7 | Method record | **Partly open** | Likely contamination step; 13 blanks without records disclosed | KOH, SOP departures (Moore Institute); depths, blank schedule (Matt) |
| 8 | Polymer label; blanks and shares | Done, to confirm | Label defined; shares after blank subtraction | Label (Win) |
| 9 | Two excluded samples; times of day | **Open** | Effect reported (mean 0.35) | Decision (Matt, Moore Institute); field sheets (Matt) |
| 10 | Conflict of interest, roles, funding | **Open** | Comment in the text | Everyone |
| 11 | Empty table shells | Done | They were tracked deletions; clean files have none | – |
| 12 | Table S17 labels | Done | Labels were wrong, values were right | – |
| 13 | 1-5000 µm rows; blank date | Done | Range only in Table S10; 28 July 2025 | Check date and count (Matt) |
| 14 | Scenario families in the abstract | Done | Seven concentration assumptions; blanks and recovery separate | – |

## Choices to confirm (Scott)

1. The headline flux is a range (140-280 billion), and the title says "wet-season export".
2. The label "polyamides" stays, with the library's name and a caveat, until Win answers.
3. A polymer share changes "materially" if the corrected share falls outside the 95% interval reported now.
4. Two findings are in Win's email but **not** in the paper or the response: results depend strongly on the match cut-off, and polyamides are 1 of 523 particles before density separation but 44 of 398 after it in the same samples. If Win agrees they are real, the editor should be told, because they bear on conditions 1, 3 and 8.

## When answers arrive

- **Spectra check:** save the filled-in sheet under a new name, then `Rscript R/verification_score.R <sheet.csv>`.
- **Scans:** if they are the same material, make the version without them the main basis and rerun every river script. Without them, the flux range is 130-230 billion (`flux_season_without_early_scans.csv`).
- **Word edits** are made in Word. `build_r2.py` starts from the R1_v2 files and would lose them.

## Checks

- 16 river test files pass; `tools/independent_check/check_r2.py` agrees on 131 of 131 values.
- Rejecting all changes reproduces the R1_v2 text; the Word validator passes for both tracked files.
- Codex wrote the four new R scripts. Its final review did not run (usage limit), so the R2 text and response have had no review other than Claude's own.
