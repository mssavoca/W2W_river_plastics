# Email 1: reply to all co-authors (send first)

**To:** Matt, Hazel, Angela, Win, Pam, Rebecca
**Subject:** Re: River plastics paper: our numbers will change, and what I still need

Hi all,

Matt, thank you. Your reply and the lab worksheet settled a lot of the questions in my email of 28 December. They also turned up a problem that affects everyone.

I've attached the latest main text and SI (R4). The tracked changes show only my last round of edits, and the comments mark what I still need.

**Our main numbers came from an older lab export.** The numbers I sent on 28 December, and the ones in the attached draft, use a particle file from January 2026. Matt's file comes from the lab's June 2026 export, which has fewer particles in the same scans. With the same 57 samples, size range (115–480 µm) and spectral screening, the results are about half:

| | Attached draft (January export) | June export |
|---|---|---|
| Particles | 3,085 | 1,358 |
| Mean per L | 0.36 | 0.17 |
| Particles past the gauges, November 2023–May 2024 | 140–280 billion | 59–124 billion |
| Detection limit per L | 0.40 (9 field blanks) | 0.16 (all 22 field blanks) |
| Samples below that limit | 43 of 57 | 42 of 57 |
| Polypropylene / polyamides / polyethylene / polystyrene | 38 / 15 / 16 / 20% | 38 / 27 / 14 / 12% |

We still detect no differences in concentration among rivers, seasons or depths, and polypropylene is still the most common polymer. Polyamides move from fourth to second.

I'll switch the paper to the June export as soon as the Moore Institute confirms it's the final one. The analysis is already set up for it. **Please don't spend time on the numbers in the attached draft yet.** Comments on the text are welcome. Once the numbers are final, the paper goes through OEHHA management review, and then we can submit.

**What else has changed since 28 December**

- **Flux.** It now covers November 2023 to May 2024 in every river, instead of one storm period per river (the 31 billion I mentioned). We give a range, because the result depends on what we assume about concentration between sampling dates.
- **Title.** It no longer says that episodic flow “drives” transport, because we can't show that. It now ends “estimated wet-season export in four seasonal rivers draining to Monterey Bay, California.”
- **Extrapolation to 1–5000 µm.** We no longer give a single value, because it's too uncertain.
- **Detection limit.** The abstract now compares our mean with the detection limit from field blanks.

**Already answered, thanks to Matt and the worksheet**

- **Summary counts.** For all 57 river samples, the counts in our repository match the June export exactly. They cover all particle lengths, with no spectral screening.
- **Blanks.** All 13 field blanks that were missing from my particle file have records in the June export. The two lab blanks I asked about also match your summary (8 January 2025 has 3 and 13 March 2025 has 15).
- **Filter labels.** The worksheet and the June export both put all of MBMS_11 in Salinas subsurface and all of MBMS_16 in Pajaro subsurface.
- **Subsampling.** The worksheet supports the factor we use. Three samples differ slightly, but the mean doesn't change at two decimals.
- **Large particles.** CRR20240506LS_2 is now combined with CRR20240506LS, and the Pajaro date is 8 February 2024.

**Hazel, Angela and the Moore Institute**

Please answer in writing, so we have a record if reviewers ask. Everything else waits on question 1.

1. **Which export is final?** Is it `full_particle_data_06182026.csv`? What changed after the January version: how particles are outlined, the spectral library, the settings? One example is the 7 February 2024 lab blank after KOH, which went from 112 particles to 6 (115–480 µm). Is the blank with the same date, scanned after density separation, the same one at a later step?
2. **Should we leave out records marked `bad_spectra`?** Matt's counts include them. The paper leaves them out and keeps only confident matches with a correlation above 0.66. Including everything would raise the June mean from 0.17 to 0.20 per L. Can you also confirm OpenSpecy 1.5.3 and R 4.4.2 for the June export? And was the signal-times-noise threshold 0.01, as the text says, or 0.1, as Fig. S1c shows?
3. **Scans before density separation.** The worksheet says these filters were "soaked, scraped with forceps and rinsed" and then kept for analysis. Do those scans show only what stayed on the filter, so the counts add to the later ones? Or do they show the whole sample, so we'd be counting twice? It makes little difference now (0.168 per L with them, 0.169 without), but reviewers are likely to ask.
   - MBMS_02 and MBMS_04 were also filtered after separation, but I can't find those scans. Do they exist?
   - Please also confirm that all of MBMS_11 is Salinas subsurface (7 December 2023) and all of MBMS_16 is Pajaro subsurface (18 December 2023).
4. **Spikes.** How many particles went into each spike, and of what size and polymer? The worksheet only says "20 PA66" for one and "12 PA66 counted" for another. Without this we can't report recovery.
5. **Methods.** Please correct anything that's wrong:
   - The draft says the seawater was filtered to under 1 µm. The worksheet says 5 µm for December 2023.
   - River samples were digested in 20% KOH for 2 to 61 days at 20.5–25 °C, then separated at 1.02 g/mL. The worksheet has no temperature for the December 2023 samples or batch MBMS_07B, and no density for batch MBMS_06B. Do you have those?
   - Was anything else different from SWB-MP1-rev1?
6. **Salinas blank, 3 April 2025 (container 140).** The note says "iredescent material covering slide. May have to reprep." Was it redone, and can we use it?
7. **Spectra.** I'd like the ones behind the June export to go in the public archive with the data. Can you share them, and how large are they?
8. **Public data.** The raw particle file and the lab worksheet are now in our public GitHub repository. I removed the Google Drive link from the worksheet. Please tell me right away if anything in them shouldn't be public. Is a CC BY-NC license OK with you? Matt has agreed to it.

**Hazel: one bigger request.** Nobody has checked the polymer identifications by eye, and reviewers will ask, above all about the polyamides. Could you check a random set of about 250 spectra? I'll send a sheet once question 1 is settled, and it won't show the software's answer. How long do you think that would take?

**Matt**

1. **Sample labels.** The depths written on the containers don't match three of the labels in your file. None of them changes the mean, but which is right?
   - **Container 22** says Carmel at 130 cm, but it's filed as surface (CRR20240116SS).
   - **Container 38** says Carmel at 9 cm, but it's filed as subsurface (CRR20240124SD).
   - **Container 50** says Carmel at 56 cm, but it's filed as Salinas surface (SRR20240205SS_2).
2. **CRR20250313SS.** The lab labeled both containers from that day (120 and 122) as subsurface. Was a surface sample taken?
3. **Intake depths.** Leaving out those three containers, the labels give 8–15 cm for surface and 47–100 cm for subsurface. Can I put that in the Methods for all samples?
4. **Samples in two parts.** You said CRR20240506LS_2 was a second filter from the same sample. Is that also true of the 50–500 µm samples ending in _1 and _2, so that both parts come from one 200 L sample?
5. **Field blanks.** The text said one per river per year. I've corrected it from your list, which has none for the Pajaro site. Is your list complete for the river sites? It doesn't include SR20240904_WaterBlank, which has one of the highest counts. Was that taken at the Salinas site? I also can't find records for SLR20240122SS_AirBlank. Was it analyzed?
6. **Hopkins blank, 28 July 2025.** Your workbook has 5 particles in the summary but 15 in the detailed list. Which is right?
7. **Large particles.** Were any of the 500–5000 µm particles checked by spectroscopy?
8. **Field notes.** Do you have the time of day for each sample? And were some of the lower reaches really stagnant before the first storms, as the text says?

Two answers for you:

- **Polyamides.** I had this wrong. The drop from 29% to 13% wasn't caused by the size range. The 29% came from the June export and the 13% from the January one. In the June export, polyamides are 29% of the particles counted, both across all sizes and within 115–480 µm (27% after scaling for subsampling).
- **Storm windows.** We no longer need to choose a start date. The flux now covers all of November 2023 to May 2024 in every river.

I'd also include SRR20250314SD, which has particle records but no plastic, as a true zero. That lowers the June mean only slightly (0.168 to 0.166 per L). Tell me if something went wrong with that sample.

**One repository from now on.** The raw lab data and the cleaning steps from Matt's W2W_MBNMS repository are now in the main one, W2W_river_plastics, and nothing depends on the old one. Please make any changes in the main one. Matt, could you then archive the old one so we don't end up with two versions?

**Everyone**

1. Is the new title OK with you?
2. Is the Conflict of Interest statement right? Please send me one line on your role in the design, analysis and interpretation.
3. Who funded your time or your part of the work? The draft names funders only for Moore Institute staff.

I'm emailing Win separately about the spectroscopy and size-distribution questions.

Thanks, everyone,
Scott

---

# Email 2: to Win

**To:** Win
**Subject:** River plastics: spectroscopy and size-distribution questions

Hi Win,

This goes with my email to the whole group. Matt's file showed that the numbers I sent on 28 December came from the January lab export. The June export gives about half as many particles. The numbers below are from the June export, for particles 115–480 µm long. Questions 1 and 2 matter most, and those results aren't in the attached draft yet. Question 3 replaces the three questions I asked you on 28 December.

**1. Which match cut-off should we use?**

We keep "confident" matches with a correlation above 0.66 and drop anything marked `bad_spectra`. You said 0.66 is your calibrated threshold, but that you'd normally publish with 0.7. The choice matters a lot:

| Correlation above | Particles | Mean per L | Median per L | Polyamide, mean share per sample |
|---|---|---|---|---|
| 0.66 (used) | 1,358 | 0.17 | 0.075 | 21% |
| 0.70 | 976 | 0.12 | 0.050 | 17% |
| 0.75 | 455 | 0.060 | 0.030 | 2.9% |
| 0.80 | 234 | 0.032 | 0.020 | 0.1% |

- Should we stay with 0.66, and what can we cite for it?
- May we put this table in the SI? Reviewers will ask how sensitive the results are to this choice.

**2. Are the "poly(acrylamide/amid)s" really polyamides?**

This matters more now, because they're the second most common polymer (27%). Reviewers will ask how much of the class could be polyacrylamide, which is used as a soil conditioner.

- **Library lookup.** We looked up the best-matching library spectrum for each of the 392 particles in the public Open Specy metadata. It lists 390 as polyamide, one as polyurethane, and one wasn't found. None were polyacrylamide. Nobody has looked at the spectra themselves.
- **Weak matches.** The median correlation is about 0.70, and nearly all of these particles drop out by 0.75. Could some be proteins, such as wool, silk or skin?
- **Before and after density separation.** In the two containers scanned at both stages (MBMS_09 and MBMS_16), polyamides were 0 of 14 particles before and 14 of 62 after. That's few particles, but the January export showed the same pattern.

My questions:

- Is "polyamides" the right label, or should we go back to the library's name?
- Is the lookup a fair check, and may we include it?
- What do you think explains the increase after separation? If it's real, I think the paper should say so.
- The Results say contamination probably wasn't the main source of the polyamides. Are you still comfortable with that?

**3. Size range and slope fit.** I need a yes or your changes on each of these.

- **Size limits.** These are the smallest and largest lengths we count reliably, from the Segur et al. procedure. It gave 115–480 µm on the January export. On the June one it gives 135–385 µm, which would leave 959 particles and a mean of 0.12 per L. I think we should follow the procedure and use the new limits. Do you agree?
- **Slope.** We use a likelihood that allows only the lengths the pixel grid can produce, and pull each river's slope toward the average of the four (partial pooling). With the June data the slopes are so similar that all four end up at the average, about −2.5. The pooled slope barely changed from January. Does this seem sound?
- **Particle length.** Every length equals 25 µm × (distance between pixel centers + 1). Is that how OpenSpecy calculates it?
- **Extrapolation.** I suggested reporting 20–5000 µm, but I'd now stop at 50 µm and give no single 1–5000 µm value. When we tested the method on studies that did count smaller particles, predictions for the smaller particles were within twofold in 6 of 7 studies down to 50–70 µm, and in none of 7 down to 20–30 µm. Do you agree?

**4. Which blanks should set the detection limit?** We use the MDA equation in SWB-MP1-rev1, and the choice of blanks decides whether our mean (0.168 per L) is above or below it:

| Blanks | MDA per L | Samples below |
|---|---|---|
| All 22 field blanks | 0.16 | 42 of 57 |
| Seven field water blanks only | 0.27 | 49 of 57 |
| 13 lab procedural blank records | 0.063 | 27 of 57 |

I'd use all 22 field blanks. The method specifies lab reagent blanks, so would you accept that? Our main results stay uncorrected, as your accreditation requires, but we also show the mean with field blanks subtracted (0.15 per L). Is that OK?

**5. Check of spectra by eye.** I'm asking Hazel to do this once the lab confirms the final export. My plan is up to 15 particles from each of 18 groups (six polymer groups, three size classes). The June export has too few in some groups, so the total would be 230–250.

- Is up to 45 particles per polymer group enough?
- I'd treat a polymer's share as changed if the corrected value falls outside our 95% interval. Is that reasonable?

Thanks so much,
Scott
