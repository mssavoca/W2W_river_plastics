# January versus June particle export

Both exports use the same 57 river samples, aliquot factors, 200 L per sample and spectral QC. Comparisons use 115 ≤ length < 480 µm unless stated otherwise.

| Independent check | January | June |
|---|---:|---:|
| Particles and mean (median), per L | 3,085 · 0.361 (0.155) | 1,358 · 0.168 (0.075) |
| Nov 2023–May 2024 flux, billion particles | 138.2–282.6 | 58.6–124.4 |
| MDA, per L (measured field blanks) | 0.402 (9) | 0.159 (22) |

All four pairs agree with the audit. June’s MDA was 0.170/L for the 19 IDs tagged as field blanks. Adding three known water blanks tagged as river water or beach sand gives 0.159/L. June’s MDA on January’s same nine IDs is 0.239/L.

**Scan accounting.** Across 250 shared scan labels (case ignored), records fell 70,332 → 49,536 and mineral/organic records 48,252 → 37,712. Another 30 and 98 scans appeared in one export only. For the 57 river samples, shared scans had 33,111 → 21,089 records. Holding each scan’s January qualifying-plastic fraction fixed attributes 874 of the 1,614 shared-scan losses to fewer records and 740 to lower qualifying fractions. With 25 µm position and length tolerances, the 1,727 total loss comprises 113 export-only, 1,511 net unmatched, 57 net plastic-to-mineral/organic candidates, 6 net QC and 40 net size-window changes. Dropping the length criterion gives 773 net class switches. Physical matches and reclassification remain uncertain.

Every finite positive length follows 25 µm pixel geometry. There are 1,675 January-only and 637 June-only library IDs. The 401 and 392 polyamide records have hexadecimal IDs with zero literal nylon/polyamide or acrylamide matches. Local Open Specy metadata resolves 400 and 391 records. Spectrum names contain nylon/polyamide on 244 and 255 records and acrylamide on zero. Metadata classifies 400 and 390 as polyamide and one June match as polyurethane. [Library IDs](library_names.csv)

**Inference.** Changes in geometry and library matches suggest reprocessing that changed segmentation and spectral identification. Registered images, segmentation masks, library versions, settings and per-object match logs could establish what changed.

| Correlation above | January count · mean/median per L · polyamide % | June count · mean/median per L · polyamide % |
|---|---:|---:|
| 0.66 | 3,085 · .361/.155 · 14.9 | 1,358 · .168/.075 · 21.3 |
| 0.70 | 2,479 · .284/.110 · 9.3 | 976 · .123/.050 · 17.0 |
| 0.75 | 1,549 · .167/.075 · 2.9 | 455 · .060/.030 · 2.9 |
| 0.80 | 836 · .091/.040 · 0.55 | 234 · .032/.020 · 0.13 |

Shares average samples with retained particles. June has both separation stages for CRR20231207SS, SRR20231207SS and PRR20231218SD. Paired-sample pre/post shares were 1/523 → 44/398 and 0/27 → 40/128. For MBMS_09 they were 0/106 → 4/23 and 0/11 → 2/16. For MBMS_16 they were 0/107 → 9/76 and 0/3 → 12/46. Excluding PreDS gives 0.315 and 0.169/L and first-season constant fluxes of 234.5 and 122.6 billion. June omits CRR20231207SD in this calculation (56 samples).

| Blank basis | January subtracted mean / MDA per L · below | June subtracted mean / MDA per L · below |
|---|---:|---:|
| All 22 field blanks | .324 / .277 · 41/57 | .149 / .159 · 42/57 |
| Seven water blanks | .290 / .457 · 43/57 | .128 / .273 · 49/57 |
| Lab procedural, stages separate | .260 / .915 · 50/57 | .158 / .063 · 27/57 |

January uses 13 summary counts for all 22 field blanks and one for water alone. Both means exceed the 22-blank MDA and fall below the water-only MDA. The procedural MDA was above the mean in January and below it in June. The 7 Feb 2024 blank went from 112 to 6 after KOH and 4 to 0 after separation.

**Size and comparisons.** June’s detection window is 135–385 µm (959 particles, 0.117/L). At the fixed window, pooled lattice slopes were −2.41 [−2.80, −2.15] and −2.47 [−3.02, −2.07]. The date-level tests still find no river slope differences. Concentration tests still find no river, season or depth differences (June p = .418, .537, .100). June’s largest river contrast was 2.74-fold [0.79, 9.52], with 80% power at about 5.8-fold. Polymer/shape PERMANOVA gives p = .637 → .044 (June with size, .083). Polypropylene stays first (38% both). Polyamides rise from fourth to second (15% → 27%).

**Flux and record checks.** Flux ranges vary concentration assumptions alone and describe 115–480 µm particles passing the gauges. Season 2’s extended range is 54.2–71.5 → 31.6–32.9 billion. Constant estimates were 56.9 → 32.9 billion over 188.2 billion L. Adding SRR20250314SD (four nonplastic records) gives 0.166/L versus 0.168/L. June has the Carmel subsurface label for scan MBMS_07A_120. Of 270 verification entries, 31 have June candidates within 25 µm in position and length, 22 are plastic and 17 retain their class. At ±50 µm in length, those counts are 118, 63 and 48.

**Abstract and conclusions.** June’s detected range changes the “most reliable” size-window claim and the lower bound for the recommendation on new measurements. Adopting the 22 measured June blanks reverses the headline mean-versus-MDA comparison (below → above) and replaces the mixed-count sensitivity. Most samples remain below the MDA. Reorder the headline polymers. With June, lower discharge more than accounts for the lower second-season constant flux: the flow-weighted concentration rises from 0.170 to 0.175/L, whereas in January it fell from 0.386 to 0.302/L. Concentration, slope and flow tests retain their conclusions. The Results claim of no river differences in particle types needs qualification.

**Intake depths.** The three worksheet columns agree for all 33 containers numbered 22–86, including three blanks with no depth. As filed, surface intakes span 8–130 cm in both exports, and subsurface spans 47–100 cm in January and 9–100 cm in June. Removing the three disputed containers gives 8–15 cm and 47–100 cm in both exports. Container 22 is filed as surface at 130 cm. Container 38 is filed as surface in January and subsurface in June at 9 cm. Container 50 says Carmel at 56 cm and is filed as Salinas surface in both. No further river or depth conflicts appear in this batch. R3 main-text Methods names the two strata without intake depths, and SI Table S2 lists sampling dates and notes when only one stratum was sampled. For the June sensitivity, reclassifying 22 keeps its 16 January 2024 date, and moving 38 joins it to same-day surface sample `CRR20240124SS`. No Carmel sample is recorded on 5 February, the filed date for 50. The 6 February Carmel subsurface sample `CRR20240206SD` already has its own container (54), so the sensitivity drops only the one eligible particle from 50 and keeps the Salinas sample. Applying all three changes gives 0.1683 particles/L overall, 0.1602 at the surface and 0.1761 below it, with paired-date depth P = 0.167, weighted date-mean river P = 0.444 and 58.51–124.26 billion particles past the gauges in the first season. The flux range varies concentration assumptions alone. [Worksheet joins](../labguru/depth_labels.csv) · [All cases](label_sensitivity.csv)
