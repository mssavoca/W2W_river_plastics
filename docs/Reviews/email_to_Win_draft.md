**To:** Win
**Subject:** River plastics revision: methods questions for you before it goes to the other authors

Hi Win,

I'm revising the river plastics paper for the journal and need your judgment on a few spectroscopy and size-distribution questions. Questions 1 to 3 matter most. The first two analyses below are **not** in the draft; I took them out until you've had a look.

**1. Match cut-off: should we show how results change with it?**

We keep "confident" matches with a correlation above 0.66. Raising the cut-off changes the results a lot (particles 115–480 µm long):

| Correlation above | Particles | Mean per L | Median per L | Polyamide, mean share per sample |
|---|---|---|---|---|
| 0.66 (used) | 3,085 | 0.36 | 0.16 | 15% |
| 0.70 | 2,479 | 0.28 | 0.11 | 9.3% |
| 0.75 | 1,549 | 0.17 | 0.075 | 2.9% |
| 0.80 | 836 | 0.091 | 0.040 | 0.55% |

- Is 0.66 the right cut-off for these data, and what should we cite for it?
- Are you comfortable with this table going in the SI? The reviewers asked how sensitive the results are to this choice.

**2. Are the "poly(acrylamide/amid)s" really polyamides?**

The reviewers asked whether this class is nylon or polyacrylamide (used as a soil conditioner). Here is what we did, and its limits:

- We took the name of the best-matching library spectrum stored with each particle (`max_cor_name`) and looked it up in the public Open Specy FTIR library metadata file (`ftir_meta.rds`).
- We did **not** use the OpenSpecy package to rematch any spectra, and nobody looked at the spectra themselves.
- Of 401 particles in the class, 400 point to nylon or other polyamide spectra, none to polyacrylamide, and one name isn't in the current library.
- Across all 3,085 particles, 92.5% of the names were found. For 98.9% of those, the library class agrees with ours.
- Many of the polyamide matches are weak: the median correlation is 0.70, and 92% are 0.75 or lower. I wonder whether some are proteins (wool, silk, skin).

The draft now simply calls the class "polyamides."

- Is that label right?
- Is the lookup a fair check, and may we include it? If not, what would you do instead?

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

**5. Slope fit and particle lengths.** Every length in the data equals 25 µm × (distance between pixel centers + 1), so 387 particles share a length of 115 µm. The slopes now come from a likelihood that allows only the lengths the pixel grid can produce. Is that how OpenSpecy calculates length, and does the fit seem sound to you?

**6. Blanks and detection limits.** The draft uses the MDA equation in SWB-MP1-rev1, Section 9.2.1.2. The method specifies lab reagent blanks and separate limits for each size fraction.

| Blanks | MDA per L | Samples below |
|---|---|---|
| Nine field blanks (used) | 0.40 | 43 of 57 |
| Field blanks, without the two highest | 0.077 | 19 of 57 |
| Six lab blanks | 0.92 | 50 of 57 |
| Lab blanks, without the highest | 0.059 | 15 of 57 |

- The highest lab blank (112 particles, 7 February 2024, after KOH) drives the lab value. Was that batch flagged?
- Would you base the MDA on field or lab blanks?
- The method doesn't allow blank correction, so our main results are uncorrected. Because contamination matters here, we also show them with field blanks subtracted (mean 0.30 instead of 0.36 per L). Are you comfortable with that?

**7. Spikes.** We have counts from five spiked scans but not the amounts added, so we can't report recoveries. Do you have the number, size and polymer of the particles that went in?

The size-limit steps are in Table S9 of the attached SI, and the extrapolation tests are in Fig. S5 and Table S14.

Thanks so much,
Scott
