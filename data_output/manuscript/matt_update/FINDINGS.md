# Matt Savoca particle update audit

1. **Files and records.** The pipeline uses `Part_dets_comb.rds` and `Part_dets_summ_final.rds`. Old, delivered, and raw have **77,335 × 32**, **55,862 × 35**, and **57,000 × 29** rows × columns, with 280, 348, and 352 scan labels. Old and new have 114 and 204 derived sample IDs. River rows fell 36,355 → 22,201, beach 32,353 → 25,916, and ocean 5,351 → 4,377. Median length rose 104.1 → 115.1 µm and true QC flags fell 11,817 → 6,772 (raw 6,829). All delivered rows match the raw values exactly. The 250 shared scan labels have identical `sample_prop` sets. The new classes add styrene-maleic and drop styrene-isoprene and polyphenylethers. Of 42,380 unique old/new scan-plus-particle-ID pairs, one shares all four coordinates. The spatial comparison found 89 exact coordinate pairs and 31,086 candidates within one pixel (25 µm), leaving 46,160 old and 24,687 new rows unpaired. The CSVs enumerate all field differences and unmatched records. Physical identity remains unresolved for the candidates and unpaired rows. (R/river_data.R:32–57, R/matt_update_audit.R:224–360, `old_new_scan_comparison.csv`.)

2. **Cleaning rules.** `Util.R` fills missing client IDs from scan names and simplifies classes. It drops **1,138 rows** from the improperly collected Carmel blank (874 PreDS, 264 PstDS), with no general stage, size, class, or QC filter. Both disputed labels come from raw client IDs. MBMS_11 now has 1,574 Salinas deep rows and MBMS_16 has 1,243 Pajaro deep rows, including six PreDS scans formerly called surface. Older code explicitly split these labels by scan. Its comment says to merge `_1/_2` into one ID. Current code merges selected pairs, repeats the surface 2023 → 2025 fix in the summary, and fixes the deep year only there. Its `SRR20240205SS_2?` rule misses the actual `_2`. The December 30 commits update blank names, but three water blanks remain classified as samples and the lab blank list includes fortified recoveries. The summary divides counts by the mean scanned fraction within sample and class. For 29 San Lorenzo surface polyamides, fractions 0.6 and 1 give 42.5 scaled particles versus 44.3 with row-wise inverse weighting. Filter identities and how scans should be combined still need lab confirmation. (Clone `Util.R:176–251,256–425,435–471`, `3c84097:Util.R:193–194,380–387`, `split_filter_labels.csv`.)

3. **Summary reproduction.** The rebuilt and stored October summaries both have 1,479 groups. After accounting for four blank-name aliases, every group count and scaling value agrees. Only labels and locations on five blanks differ, across 22 groups. Across the same 57 headline sample IDs, both summaries have exactly **3,777 unfiltered, all-length plastics**, and the legacy summary matches the older particle file at **8,903**, also sample for sample. The old QC counts above 100 µm happen to total 3,972 (1.05× the stored summary, only 3/57 exact). The new QC counts above 100 µm give 1,779. These data and the code support the unfiltered explanation. The email's separate summary attachment was unavailable for a direct comparison. (Clone `Util.R:307–310,436–471`, `summary_size_tests.csv`, `stored_final_summary_differences.csv`.)

   | Sample | Legacy → rebuilt plastics | Explanation |
   |---|---:|---|
   | CRR20231207SD | 729 → 3 | Old QC window had 226 PreDS + 53 post-separation. New six PreDS scans have 3 plastics at all lengths and zero in the window. |
   | SRR20231207SD | 193 → 287 | The old 193 came from one MBMS_11 scan. The new count sums all four (102 + 142 + 16 + 27). |
   | CRR20250313SS | 13 → absent | The raw client label on MBMS_07A_120 says SD, as does 122. The merged SD has 16 plastics, 8 per scan. Which depth 120 actually represents is unresolved. |
   | SRR20250314SD | 2 → 0 | Four records remain on MBMS_07A_126, all nonplastic. |

4. **Headline impact with pipeline QC.** The audit reproduced the old size limits, all headline checks, and all seven published flux point estimates. It used the same 57 sample IDs and 115 ≤ length < 480 µm for both inputs. Substituting the rebuilt summary also gives identical headline values. Counts decreased in 50 samples, rose in 3, and tied in 4. The flux range covers concentration assumptions alone. Contamination, MDA, and recovery are outside it. The second season constant estimate falls from 56.9 to 32.9 billion past the gauges over 188.2 billion L. The audit holds the manuscript window fixed. (R/river_data.R:44–76, R/flux_season.R:151–205, R/revision3.R:117–143, `publication_checks.csv`.)

5. **Keeping flagged spectra.** The table shows both variants because pipeline QC checks confidence as well as `bad_spectra`. Concentrations and MDA are per L. Flux is in billions past the gauges, November 2023–May 2024. Shares are scaled and listed in PP / PS / PE / polyamide order. Lab advice on the flags remains open. (R/mp_risk_utils.R:660–669, R/matt_update_audit.R:55–68, `shares.csv`, `mda.csv`.)

   | Input and QC | Samples / particles | Mean / median | MDA / below | Flux range (constant) | PP / PS / PE / PA % |
   |---|---:|---:|---:|---:|---:|
   | Old, pipeline | 57 / 3,085 | .361 / .155 | .402 / 43 | 138.2–282.6 (282.6) | 37.5 / 20.4 / 16.4 / 14.6 |
   | New, pipeline | 57 / 1,358 | .168 / .075 | .159 / 42 | 58.6–124.4 (124.4) | 38.3 / 11.9 / 14.0 / 27.3 |
   | Old, confident only | 57 / 3,458 | .404 / .167 | .423 / 42 | 154.9–316.8 (316.8) | 36.2 / 19.9 / 15.7 / 15.1 |
   | New, confident only | 57 / 1,594 | .193 / .080 | .178 / 42 | 66.7–148.3 (148.3) | 36.2 / 11.1 / 13.1 / 28.4 |
   | Old, unscreened | 57 / 3,581 | .417 / .175 | .441 / 41 | 160.6–328.6 (328.6) | 35.8 / 19.5 / 15.3 / 15.0 |
   | New, unscreened | 57 / 1,638 | .199 / .080 | .178 / 41 | 67.8–152.6 (152.6) | 35.4 / 11.7 / 12.9 / 28.1 |

6. **Field blanks.** All 13 previously summary-only blanks now have rows, listed individually in `field_blanks.csv` under `newly_measured`. With QC, the MDA is **0.159/L for all 22** (42 below), **0.223/L for Matt's 7 measured river blanks** (45 below), and **0.273/L for all 7 water blanks** (49 below). It is 0.369/L for Matt's 3 water blanks and 0.239/L for the original nine IDs on the new file. The excluded `CRR20231207_WaterBlank` was absent from the original nine. These sets use known blank IDs, including the three misclassified water blanks. Counts below give window / all lengths. (R/blank_correction.R:15–18, R/revision3.R:83–107, `revision3/blank_list.csv:1–23`, `mda.csv`.)

   | Matt's ID (updated spelling) | Total rows | Plastics with QC | Plastics without QC |
   |---|---:|---:|---:|
   | CRR20240124_WaterBlank | 138 | 28 / 54 | 30 / 58 |
   | CRR20240904_AirBlank | 14 | 3 / 4 | 3 / 4 |
   | SRR20240904_AirBlank | 16 | 3 / 8 | 3 / 8 |
   | SRR20240205_WaterBlank | 4 | 0 / 0 | 0 / 0 |
   | SRR20250403_blank | 660 | 8 / 25 | 9 / 27 |
   | SLR20240122SS_AirBlank | No records found | — | — |
   | SLR20240122_WaterBlank | 6 | 0 / 0 | 0 / 0 |
   | SLR20240903_AirBlank | 703 | 0 / 0 | 0 / 0 |

7. **Large particles.** The SI already corrects the Pajaro date and combines the three Salinas pairs (3+1, 5+1, 6+0). Merging Carmel (2+3) changes Table S7 river **n 56 → 55** and **mean 4.2 → 4.3**. Total 236, median 3 (1–5), and max 23 are identical. The workbook's 253 detections reconcile to all 67 summary rows by original ID. Local counts match all 66 corresponding rows. The local RDS omits the one-count `CRL20240529L` per `Util.R`. The SI also drops a zero duplicate. Spectroscopic confirmation remains undocumented. (R/river_concentrations.R:20–58, R/qaqc_revision.R:300–325, clone `Util.R:42–43,77–88`, workbook sheet 1 rows 24–27, 39–41, 64–67, `large_si_table.csv`.)

8. **Polyamides.** The quoted 29% all-size share is from the **new file**, while 13.0% unweighted (14.6% scaled) in the window is from the **old file**. In the same window the new file gives 28.9% unweighted (27.3% scaled). With QC, polyamide counts there change from 401 to 392, while other plastics fall from 2,684 to 966. Polyamides have lower median match correlations than other plastics in every populated new bin. The cause of the different lab classifications is unresolved. The table gives unweighted shares and median match correlation among polyamides / all plastics. (R/matt_update_audit.R:438–458, `polyamide_by_length.csv`.)

   | Length (µm) | New QC share % | QC median r | New unscreened share % | Unscreened median r |
   |---|---:|---:|---:|---:|
   | <50 | — | — | — | — |
   | 50–<75 | 22.6 | .706 / .730 | 23.3 | .696 / .721 |
   | 75–<100 | 28.0 | .706 / .726 | 27.1 | .698 / .714 |
   | 100–<115 | 26.3 | .699 / .725 | 25.1 | .694 / .714 |
   | 115–<200 | 26.9 | .705 / .726 | 28.2 | .695 / .716 |
   | 200–<480 | 31.8 | .701 / .722 | 32.0 | .694 / .708 |
   | ≥480 | 66.0 | .688 / .699 | 67.6 | .685 / .689 |
   | All sizes | 28.9 | .702 / .725 | 29.2 | .694 / .714 |
