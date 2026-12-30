# Changes made for the comments in `..._main text_R1_tracked_SC.docx`

29 December 2026. New files: `docs/Savoca et al._W2W river plastics_{main text,SI}_R1_v2_{tracked,clean}.docx`. The R1 files, including the commented copy, are unchanged. Tracked changes in v2 are marked against the text the editor assessed, not against R1.

| Comment | Change | Where |
|---|---|---|
| 5. Blank subtraction needs addressing | Main results recalculated with field blanks subtracted: mean 0.30 (0.14–0.47) instead of 0.36 L⁻¹, slope, polymer shares, flux 32 instead of 39 billion. Uncorrected values remain the main ones, because SWB-MP1-rev1 does not permit blank correction | Abstract, Methods, Results, Tables 1, 2, S6, S15; `R/blank_correction.R` |
| 31. McNeish data unpublished | "there are few published data"; comment kept | Introduction |
| 34. "episodic" deleted without reason | Original wording restored | Introduction |
| 52. "Few studies" needs a citation | Sentence narrowed to repeated sampling in seasonal or intermittent rivers; three studies cited | Introduction |
| 54. Independence sentence unclear | Rewritten in plain words | Introduction |
| 56, 72. 115 µm appears before it is derived | Removed from the research questions and the sieve description | Introduction, Methods |
| 60, 66, 69, 74. Questions for Matt and the authors | Comments kept | Methods |
| 78, 82, 86. Questions for the Moore Institute | Comments kept | Methods |
| 83. Results in the Methods | Whole-sample against subsampled comparison moved | Results |
| 91, 93. Spike amounts | One comment asks the Moore Institute to confirm | Methods |
| 97. Is the LOD done as in SWB-MP1-rev1? | No, it was not. Replaced by the method's minimum detectable amount (MDA, Section 9.2.1.2): mean + 3 + 3.29 SD √(1 + 1/n). Two departures are stated: field blanks, and one size range | Methods, Results, Tables 1, S5 |
| 121. Describe the size-limit algorithm and judgment calls | New table of each step, our version, and why | Table S9 |
| 126. Cite the SI figure | Fig. S2 cited | Methods |
| 132. Tests of pooling skipped | Tests described before partial pooling, with their limits | Methods, SI |
| 122, 144, 146. Reviews by Win and Hazel | Comments kept | Methods |
| 168. Real size range or limits? | Both given: 115–480 µm are the limits selected; all quality-screened particles were 50 µm to 11.9 mm long | Results |
| 182. Do blank results hold inside the size limits? | Yes: they are counted within 115–480 µm, and the text now says so | Results, SI |
| 186. Remove the match cut-off analysis; tell Win | Removed from both files; in the email draft | `email_to_Win_draft.md` |
| 191, 192. Remove the polyamide library check; tell Win | Removed from both files; method and limits explained in the email draft | `email_to_Win_draft.md` |
| 225. Is there a robust way to reach 1 µm? | No. Four slope choices and 21 lower limits (100–200 µm) leave a 780-fold range for 1–5000 µm, but 3.4-fold for 50–5000 µm. Tested against studies that counted small particles: 50–70 µm within twofold in 6 of 7 studies, 5 µm too high by 12 and 34 times | Methods, Results, Fig. S5, Tables S13, S14; `R/psd_extrapolation.R` |
| 255. Fig. 6 lines hard to see | One panel per river, colored by shape, lines drawn over binned points | Fig. 6 |
| 897, 903. Roles, DOI | Comments kept | End matter |

Without a comment: the paragraph on 500–5000 µm particles went back to its original wording, plus one sentence that points to the SI counts.

## Checks

- Codex reviewed the code, exports and text (read-only). Its findings were fixed: the extrapolation test now scores only sizes below the fitted range and leaves out particles measured by another method; intervals use the same date draws for every shape.
- Rejecting all changes reproduces the assessed text; the Word validator passes for all four files.
- All six revision test files pass. The independent Python check agrees on 580 of 582 values; the other two are the date-level interval, which the paper uses, against an older sample-level one.
- `tools/independent_check/export_raw.R` lost rows in a UTF-8 session because of one Latin-1 column. Fixed. No result changed.

## Still to decide

1. Base the MDA on field blanks (as now) or laboratory blanks (as the method specifies).
2. Whether the added sentence on 500–5000 µm particles stays.
3. Win's answers on the cut-off analysis, the polyamide check, and the 50 µm limit.
