# Email 1: to Win

**To:** Win
**Subject:** River plastics revision: methods questions for you before it goes to the other authors

Hi Win,

The journal has come back again on the river plastics paper: still a minor revision, on conditions. If we close the top four conditions, the editor will consider accepting it without another full review. Two of those need you: the check of the spectra and the polyamide label. The attached main text and SI (R3, tracked changes) deal with what I could do from the data we have. I need your judgment on the spectroscopy and size-distribution questions below. Questions 1, 2, 3 and 8 matter most. The match cut-off table (question 1), the library lookup and the before/after comparison (both in question 2) are **not** in the draft; I'm leaving them out until you've had a look.

Two headline results changed. The flux now covers November 2023 to May 2024 in every river and is given as a range, 140–280 billion particles (115–480 µm), because the editor found our "first high-flow period" arbitrary. The next wet season gave 57 billion, mostly because much less water passed. The abstract now also says that the mean (0.36 per L) is below the detection limit (0.40 per L).

**1. Match cut-off: should we show how results change with it?**

We keep "confident" matches with a correlation above 0.66. Raising the cut-off changes the results a lot (particles 115–480 µm long):

| Correlation above | Particles | Mean per L | Median per L | Polyamide, mean share per sample |
|---|---|---|---|---|
| 0.66 (used) | 3,085 | 0.36 | 0.16 | 15% |
| 0.70 | 2,479 | 0.28 | 0.11 | 9.3% |
| 0.75 | 1,549 | 0.17 | 0.075 | 2.9% |
| 0.80 | 836 | 0.091 | 0.040 | 0.55% |

- Is 0.66 the right cut-off for these data, and what should we cite for it?
- Are you comfortable with this table going in the SI? The first round of reviews asked how sensitive the results are to this choice.

**2. Are the "poly(acrylamide/amid)s" really polyamides?**

The editor won't accept the paper until we report how much of this class is polyacrylamide, or rule it out, and then either justify the name "polyamides" or go back to the library's name. The concern is that the class could include polyacrylamide, which is used as a soil conditioner. Here is what we did, and its limits:

- We took the name of the best-matching library spectrum stored with each particle (`max_cor_name`) and looked it up in the public Open Specy FTIR library metadata file (`ftir_meta.rds`).
- We did **not** use the OpenSpecy package to rematch any spectra, and nobody looked at the spectra themselves.
- Of 401 particles in the class, 400 point to nylon or other polyamide spectra, none to polyacrylamide, and one name isn't in the current library.
- Across all 3,085 particles, 92.5% of the names were found. For 98.9% of those, the library class agrees with ours.
- Many of the polyamide matches are weak: the median correlation is 0.70, and 92% are 0.75 or lower. I wonder whether some are proteins (wool, silk, skin).

Something else makes me doubt these matches. Four samples from December 2023 were scanned both before and after density separation:

| Scans (115–480 µm) | Particles | Polyamides |
|---|---|---|
| Before separation, four samples | 523 | 1 (0.2%) |
| After separation, same four samples | 398 | 44 (11%) |
| All other samples | 2,164 | 356 (16%) |

The lab's filter numbers make this clearer. Only two filters (MBMS_09 and MBMS_16) were scanned at both stages, so they're the fairest comparison:

| Same two filters (115–480 µm) | Particles | Polyamides |
|---|---|---|
| Before separation | 213 | 0 |
| After separation | 99 | 13 (13%) |

Floating particles in seawater can't add polyamide. Either something was picked up during separation, the two sets of scans cover different material, or the spectra match differently after that step. Polyamides are rare in the blanks, which argues against simple contamination, but only one blank is labeled as post-separation.

The draft calls the class "polyamides," gives the library's name, and says we haven't confirmed by hand that it contains no polyacrylamide.

- Is that label right, or should we go back to "poly(acrylamide/amid)s"?
- Is the lookup a fair check, and may we include it as the justification? If not, what would you do instead?
- What do you think explains the jump after density separation? Should it go in the paper? If it's real, I think we should tell the editor.
- The Results say that contamination was probably not the main source of the polyamides, because they're rare in blanks. Given this jump, are you still comfortable with that sentence?

**3. How far can we extrapolate the size distribution?**

The 1–5000 µm mean runs from 280 to 4,800 per L when only the lower fitting limit moves from 100 to 200 µm. With separate slopes for fragments and fibers, it runs from 2,600 to 220,000. I couldn't find a choice that makes it stable.

We also tested the method on studies that did count smaller particles: the Dutch river µFTIR data and the distributions in Segur et al. We fitted only above about 100 µm and predicted the rest.

| Predicted down to | Studies | Predicted ÷ measured, median (range) | Within twofold |
|---|---|---|---|
| 50–70 µm | 7 | 1.2 (0.70–2.9) | 6 of 7 |
| 20–30 µm | 7 | 2.1 (0.25–15) | 0 of 7 |
| 5 µm | 2 | 21 (12–34) | 0 of 2 |

Single Dutch samples did worse: only 9 of 26 were within twofold at 50 µm. The draft therefore treats 50–5000 µm (1.2–4.2 per L across all choices) as the widest reasonable range and gives no single 1–5000 µm value. This replaces the 20–5000 µm I suggested earlier.

- Do you agree with stopping at 50 µm?

**4. Size limits (115–480 µm).** We used the Segur et al. procedure, with some departures: all rivers, depths and shapes pooled; 5 µm bins; raw particle counts; and a 200 µm lower limit for fibers. Table S9 lists each one. Do any of them worry you?

**5. Slope fit and particle lengths.** Every length in the data equals 25 µm × (distance between pixel centers + 1), so 387 particles share a length of 115 µm. The slopes now come from a likelihood that allows only the lengths the pixel grid can produce (an interval likelihood). When we rescale concentrations, each river's slope is pulled partway toward the average of the four (partial pooling), because we have only 7 or 8 dates per river. The editor lists your review of the size limits, the slope fit and the extrapolation wording as an open item, so I need a yes or your changes on questions 3, 4 and 5.

- Is that how OpenSpecy calculates length?
- Do the fit and the partial pooling seem sound to you?

**6. Blanks and detection limits.** The draft uses the MDA equation in SWB-MP1-rev1, Section 9.2.1.2. The method specifies lab reagent blanks and separate limits for each size fraction.

| Blanks | MDA per L | Samples below |
|---|---|---|
| Nine field blanks (used) | 0.40 | 43 of 57 |
| Field blanks, without the two highest | 0.077 | 19 of 57 |
| All 22 field blanks, with lab summary counts for the 13 we have no particle records for | 0.28 | 41 of 57 |
| All 22 field blanks, lab summary counts only | 0.35 | 38 of 57 |
| Six field water blanks | 0.49 | 44 of 57 |
| Six lab blanks | 0.92 | 50 of 57 |
| Lab blanks, without the highest | 0.059 | 15 of 57 |

- The highest lab blank (112 particles, 7 February 2024, after KOH) drives the lab value. Of those, 101 are polyethylene. Was that batch flagged? Another blank with the same date, scanned after density separation, has 4. Are they one blank at two steps, or two blanks?
- Would you base the MDA on field or lab blanks, and on water blanks only or on air blanks too? The abstract leans on this number, and our mean is below 0.40 but above 0.28.
- At the editor's request we also treated samples below the MDA as censored. The mean lies between 0.27 and 0.57 per L, and the median can only be called "below 0.40." Does that seem fair, given that two blanks with 45 particles each set the limit?
- The method doesn't allow blank correction, so our main results are uncorrected. Because contamination matters here, we also show them with field blanks subtracted (mean 0.30 instead of 0.36 per L). Are you comfortable with that?

**7. Spikes.** We have counts from five spiked scans but not the amounts added, so we can't report recoveries. Do you have the number, size and polymer of the particles that went in? Without them, the paper calls recovery an unquantified limitation and shows what 60–70% recovery would mean for the flux (400–470 billion instead of 280 billion).

**8. Manual check of 270 spectra.** The editor won't accept the paper without this. I'm asking Hazel to do it from a sheet that hides the software's answer: 15 particles from each of 18 groups (six polymer groups, three size classes).

- Is 45 particles per polymer group enough for you?
- The editor will send the paper through another round if the check changes the headline numbers or the polymer composition. I suggest treating a share as changed if the corrected value falls outside the 95% interval we report now. Is that reasonable?
- Can we deposit the spectra for these particles, or better, all the spectral maps? The editor asks for the spectra in the archive.

In the attached SI, the size-limit steps are in Table S9, the extrapolation tests in Fig. S5 and Table S14, the MDA in Table S5, the censored results in Table S23, the results with and without the earlier scans in Table S24, and the filter labels in Table S25.

Thanks so much,
Scott

---

# Email 2: to the co-authors

**To:** Matt, Pam, Rebecca, Angela, Hazel, Win
**Subject:** River plastics paper: what changed, and what I need from each of you

Hi all,

The river plastics paper came back again as a minor revision, on conditions. The good news is that the editor will consider accepting the next version without another full review if we close the top four conditions: the hand check of spectra, the scan and label questions, the missing blanks, and the public archive. I've done what I could from the data we have, and the revised main text and SI are attached with tracked changes (R3). Everything left needs your records or your agreement. Most questions are also comments at the matching sentence in the Word files.

**What changed**

- **Flux.** It now covers November 2023 to May 2024 in every river, and we lead with a range: 140–280 billion particles (115–480 µm) past the gauges. The next wet season gave 57 billion, mostly because about a quarter as much water passed. The earlier 39 billion covered only the first high-flow period in each river, so the two aren't comparable.
- **Detection limit.** The abstract now says that our mean (0.36 per L) is below the detection limit for a single sample (0.40 per L), and that 43 of 57 samples are too. That limit rests on nine of at least 22 field blanks, and the paper now says so.
- **Polymer shares.** The abstract now gives them after scaling for subsampling, like the rest of the paper: polyethylene is 16% (was 18%) and polyamides 15% (was 13%).
- **Title.** "High-flow export" is now "wet-season export."
- **What still holds.** We detected no differences among rivers, seasons or depths, and polypropylene is still the most common polymer.

**Everyone**

1. Is the new title OK with you?
2. Is the Conflict of Interest statement right? Please send me one line on your role in the design, the analysis and the interpretation.
3. Who funded your time or your part of the work? The draft names funders only for Moore Institute staff.

**Angela and the Moore Institute**

The editor wants your answers to questions 1–6 in writing, to submit with the paper. The first three matter most.

1. **Filter numbers.** Is each MBMS number one container, holding material from one sample? Two numbers are assigned to two samples each:
   - **MBMS_11** (7 December 2023) is Salinas subsurface for one half-filter and Carmel subsurface for the other three. Your summary lists 287 plastic particles for the Salinas sample, but the half-filter assigned to it has only 193 plastic records. Was all of MBMS_11 Salinas subsurface?
   - **MBMS_16** is Pajaro surface (18 December) before density separation and Pajaro subsurface after it. Was all of it Pajaro subsurface?
2. **Scans before and after density separation.** Did the two sets of scans cover different material, so the counts add up, or the same material, so we're counting twice? We now add them. (GitHub issue #12)
   - **MBMS_09 and MBMS_16** are the only numbers scanned at both stages.
   - **Carmel, 7 December 2023:** the earlier scans are MBMS_02 (surface) and MBMS_04 (subsurface), and the later ones are MBMS_06 and MBMS_11. Are these different containers?
   - **Repeated separations:** MBMS_06 was scanned after the first and third separation, and MBMS_20 after the second and third. Do those counts add up?
   - Without any of the scans made before separation, the flux range would be 130–230 billion instead of 140–280, and the mean 0.32 instead of 0.36 per L.
3. **Samples ending in _1 and _2.** Some samples, such as CRR20231207SS, appear as two parts. Are they two containers from one 200 L sample, or two separate 200 L samples? We assume one sample. If they were two, we'd be overstating the concentration.
4. **Summary counts.** For CRR20231207SD, your summary lists 3 plastic particles, but the particle file has 226 before separation and 53 after (115–480 µm). Did the summary leave out the earlier scans on purpose? How were the summary counts made, and were they blank-corrected? (Issues #7 and #8)
5. **Missing blanks.** Thirteen field blanks are in the summary but not in the particle file. Can you send the particle records? The one that matters most is SRR20250403_blank (Salinas, 3 April 2025), with 27 plastic particles. If they no longer exist, please tell me that too, because the paper has to say so. (Issue #14)
6. **The 7 February 2024 lab blanks.** One has 112 particles after KOH, mostly polyethylene, and one has 4 after density separation. Is that one blank at two steps, or two blanks? Do you know what happened? The draft says most contamination probably came from handling and reagents, not air. Do you agree?
7. **Spikes.** What number, size and polymer went into the five spiked scans? (Issue #17)
8. **Methods.** What were the KOH temperature and duration? Did you depart from SWB-MP1-rev1 anywhere else?
9. **Subsampling factor.** We use total volume divided by analyzed volume. Is that right? (Issue #11)
10. **Spectra.** The editor requires them in the public archive. Can you share them, and how large are they?

**Hazel**

1. **Manual check of 270 spectra.** This is the first condition on the editor's list, and the paper can't be accepted without it. The attached sheet (`verification_sheet.csv`) lists the scan, particle number, position and length, but not the software's answer, so that you can judge each one fresh.
   - In `verified_class`, please write PP, PE, PS, polyamide, polyester, other, nonplastic or uncertain. "Polyacrylamide" and "protein" also work. Please use "polyacrylamide" wherever you can tell it apart from polyamide, because the editor asks for that number.
   - Put your initials in `analyst` and leave `verified_ok` blank.
   - Please don't open `verification_key.csv` in the repository until you've finished.
   - How long do you think it will take?
2. Can you confirm the 0.66 correlation cut-off, OpenSpecy 1.5.3 and R 4.4.2?

**Matt**

1. **"Stagnant."** The text says some of the rivers' lower reaches were stagnant before the first storms. Is that accurate?
2. **Intake depths.** What depths were "surface" and "subsurface"?
3. **Field blanks.** What was the schedule? The text says one per river per year, but nine have particle records and only three carry a river-campaign ID.
4. **Sampling times.** Do the field sheets have the time of day? Flow could change up to 8.6-fold within a sampling date, so times would improve the comparison of concentration with flow.
5. **500–5000 µm samples.** Is each pair of duplicate records one sample? Were any of these particles checked by spectroscopy?
6. **Hopkins blank, 28 July 2025.** The table said 29 July, but the sample ID says 28 July. It now has 15 particles, where an earlier version had 5. Can you check the bench sheet?

**Matt and Angela: two samples to decide on.** CRR20250313SS and SRR20250314SD have particle records, but the lab summary lists no plastic for them, so they aren't among our 57. Do they belong in the paper? Unless something went wrong with them, I'd include them, because leaving out samples for having little or no plastic pushes the mean up. With them, the mean goes from 0.36 to 0.35 per L.

**Before we resubmit,** we also need a public archive with a DOI, holding the particle records, blanks and spikes, flow data, code and raw spectra. I'll set that up once the spectra question is settled.

Thanks, everyone,
Scott
