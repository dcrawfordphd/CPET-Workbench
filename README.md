# CPET Workbench

**Developed by Derek A. Crawford, PhD · Version 1.0**

The CPET Workbench turns the breath-by-breath export from a metabolic cart into a complete cardiopulmonary exercise test (CPET) report. You upload one file, and the page finds the start of exercise, the peak values and the ventilatory thresholds, along with the measures used to interpret a test. Nothing needs to be typed in.

There are two versions of the site.

| Site | Address | What you get |
|---|---|---|
| **CPET Workbench** | [https://dcrawfordphd.github.io/CPET-Workbench/](https://dcrawfordphd.github.io/CPET-Workbench/) | The CPET report, with results, figures and normative comparisons |
| **CPET Assessment Workbench** | [https://dcrawfordphd.github.io/CPET-Workbench/interpret.html](https://dcrawfordphd.github.io/CPET-Workbench/interpret.html) | The same report, titled the CPET Interpretation and Prescription Report, with an added Interpretation tab |

Use the CPET Workbench for the results alone, and the CPET Assessment Workbench when you also want an interpretation and a starting exercise prescription.

### Staged versions for teaching

Four more pages run the same analysis but show only some of the report's tabs. Each week adds tabs, so students meet each part of the analysis as the course reaches it.

| Page | Address | Tabs shown |
|---|---|---|
| **Week 2: Performance lens** | [week2.html](https://dcrawfordphd.github.io/CPET-Workbench/week2.html) | Fitness, Thresholds, Training zones, Data & methods |
| **Week 3: Cardiovascular lens** | [week3.html](https://dcrawfordphd.github.io/CPET-Workbench/week3.html) | Week 2 tabs plus Cardiovascular |
| **Week 4: Ventilatory lens** | [week4.html](https://dcrawfordphd.github.io/CPET-Workbench/week4.html) | Week 3 tabs plus Ventilatory |
| **Week 5: Metabolic lens** | [week5.html](https://dcrawfordphd.github.io/CPET-Workbench/week5.html) | Week 4 tabs plus Metabolic (RER) and Fat oxidation |

The Fatmax zone appears on the training-zones figure and table only in the Week 5 version, when fat oxidation is taught. The At a glance tab, which summarizes every part of the test, appears only in the full CPET Workbench. The settings that control this are `TABS_SHOWN` and `STAGE_LABEL` in `engine.R`, and `build_index.R` builds the four pages.

---

## How to use it

1. Open the site in Chrome, Edge, Firefox or Safari on a laptop or desktop computer. Phones and tablets are not supported.
2. Wait for the status line to read **Ready. Choose your cart file.** The first visit takes about a minute while the page downloads R and its packages. Later visits are faster.
3. Click the upload box, or drag your file onto it.
4. Wait while the analysis runs, usually about a minute. The progress bar shows each step.
5. Read the report in the page. Each section of the report has its own tab across the top.
6. Click **Download report (HTML)** to keep a copy, or **Print or save as PDF** to make a PDF. A downloaded HTML report opens in any browser, works offline and keeps its tabs.

To analyze another file, choose it in the upload box. You do not need to reload the page.

### Your data stays on your computer

The analysis runs inside your browser through webR, a version of R that runs in web pages. Your file is never sent to a server, GitHub or anyone else. The only downloads are R and its packages, which the page fetches when it starts. If you close the page without downloading the report, the report is gone, and you would need to upload the file again.

---

## Data requirements

### The file

- **The breath-by-breath export straight from the cart.** Use the CSV file the cart wrote, unedited. Do not open it and re-save it in Excel first, because Excel changes the header rows that the page reads.
- **File types.** CSV (`.csv`) or text (`.txt`) files work best. Excel files (`.xlsx`, `.xls`) can be read, but the participant details in the header are usually lost (see below).
- **One test per file.** The file should run from the start of the standing baseline to the end of recovery.

### The test

- **A treadmill test with 3-minute stages**, such as the Bruce protocol. The site assumes this protocol. Ramp protocols and cycle tests need the analysis rerun in R with different settings, so check with whoever supervises your testing first.
- **A standing baseline at the start of the file.** The page finds the start of exercise as the point where VO2 rises and stays above the first 30 seconds of the file. At least 30 seconds of quiet standing before the belt starts makes this reliable. If no start can be found, the page assumes 90 seconds of baseline.
- **A maximal or near-maximal effort.** Peak values, percentile rankings, chronotropic measures and the interpretation all assume the test ended at volitional exhaustion. A submaximal test still produces a report. The report shows the usual indicators of a maximal effort (peak RER, percent of age-predicted maximal heart rate and a plateau in VO2) so you can judge the effort.

### Columns the page uses

Column names are matched without regard to capital letters, spaces or units, and common names from other carts are recognized.

| Need | Columns | Without them |
|---|---|---|
| **Required** | Time, VO2, VCO2, VE | The analysis stops with an error |
| Strongly recommended | HR | No heart rate zones, O2 pulse, chronotropic measures or training prescription |
| Recommended | RER, RR (breathing frequency), Vt (tidal volume), PetO2, PetCO2 | Fewer threshold markers and fewer ventilatory measures |
| Optional | VO2/kg | Computed from body mass when missing |

### Participant details in the file header

The page reads these details from the lines above the data in the cart's export.

| Detail | Used for |
|---|---|
| Age | Percentile rankings, predicted maximal heart rate, predicted O2 pulse, predicted FEV1 |
| Sex | Percentile rankings, normative tables, predicted O2 pulse, predicted FEV1 |
| Height (cm or in) | Predicted FEV1, and from it the estimated MVV and breathing reserve |
| Body mass (kg or lb) | Relative VO2 (mL/kg/min) and METs |
| Test date and name | The report heading |

If a detail is missing, the measures that depend on it are shown as "–" and the rest of the report is unaffected. Make sure these details are entered in the cart software before the test.

### Values the page estimates

- **Lung function.** The page does not ask for measured spirometry. FEV1 is predicted from age, sex and height (GLI Global equations), and MVV is estimated as FEV1 × 35. Treat breathing reserve as an estimate.
- **Resting heart rate.** This is taken as the median heart rate during the standing baseline, so heart rate reserve is based on a standing value.

---

## What the analysis does

All of the following steps are automatic.

1. **Cleans the data.** Outlying breaths are removed. Heart rate values of zero, dropouts from a chest strap that lost contact, and spikes are removed. The Data & methods tab shows what was removed.
2. **Finds the start and end of exercise** from the VO2 signal.
3. **Computes peak values** from the highest 30-second rolling average.
4. **Finds the ventilatory thresholds.**
   - *VT1 (gas exchange threshold)* from the V-slope, the ventilatory equivalent for O2 (VE/VO2) and the end-tidal O2 pressure (PetO2).
   - *VT2 (respiratory compensation point)* from the ventilatory equivalent for CO2 (VE/VCO2), the end-tidal CO2 pressure (PetCO2) and VE against VCO2.
   - A threshold is accepted only when at least two markers agree, and it is checked against the expected pattern, such as an isocapnic buffering period between the two thresholds.
   - If VT1 cannot be identified, the report says so and uses a two-zone training model split at VT2.
5. **Computes the interpretive measures.** These include FRIEND percentiles, breathing reserve, the VE/VCO2 slope, O2 pulse and its pattern, chronotropic response, the point where RER crosses 1.0, time above VT2, fat and carbohydrate oxidation, Fatmax and the training zones.

The thresholds are a starting point for your own reading. Always look at the threshold panels and decide whether you agree with them. Be ready to defend or revise them.

---

## What is in the report

| Tab | Contents |
|---|---|
| At a glance | Key results and test details on one page |
| Fitness | Peak VO2 (absolute, relative, METs) and FRIEND percentile ranking |
| Thresholds | VT1 and VT2, the marker panels used to find them, and their timing, VO2 and heart rate |
| Cardiovascular | Heart rate response, chronotropic criteria, O2 pulse and its pattern |
| Ventilatory | Breathing reserve, VE/MVV, the VE/VCO2 slope, breathing pattern and tidal volume |
| Metabolic (RER) | RER over the test, the point where RER crosses 1.0, and its distance from VT2 |
| Fat oxidation | Fat and carbohydrate oxidation, the crossover point and Fatmax |
| Training zones | Heart rate zones from the thresholds (the three-domain model, or two zones when VT1 is not found), plus the Fatmax zone |
| Interpretation | *CPET Assessment Workbench only* (see below) |
| Weekly plan | *CPET Assessment Workbench only.* Choose a week to see each day's session: lifts, loads, free-exercise pieces, recoveries and easy days |
| Data & methods | Data cleaning, settings, the methods used and references |

### How the prescription is built

The guide at [https://dcrawfordphd.github.io/CPET-Workbench/logic.html](https://dcrawfordphd.github.io/CPET-Workbench/logic.html) walks through every rule the Workbench uses to turn a test into the prescription and the 12-week program, with a worked example. It is linked at the bottom of both sites and from the "How this prescription is built" button in every Assessment Workbench report.

### The Interpretation tab (CPET Assessment Workbench)

The Assessment Workbench adds a rule-based interpretation of the results.

- **Summary of fitness status** and a review of each system, with each measure rated as a Strength, Typical, an Area to improve, Check, or Data limitation.
- **Areas to improve**, with the evidence behind each.
- **A starting exercise prescription** with heart rate and RPE targets built from the person's own thresholds.
- **A 12-week program built from the test.** The fitness band sets the training days (3 to 5 a week, two of them interval weight training, as O'Shea recommended), and the test's needs decide what each day holds.
  - **Interval weight training from week 1.** Each session pairs a lower-body and an upper-body barbell lift, one push and one pull (Romanian deadlift with bench press, or back squat with bent-over row, alternating). Each lift is its own block (after O'Shea, 1987): every set goes straight into a short piece of free exercise (O'Shea's term; run, row, bike or ski), recovery walking lasts until heart rate falls to the top of the person's Fatmax zone, the second lift's block follows after 3 minutes of easy walking, and an accessory circuit, each round ending with 2 minutes of free exercise, finishes the session.
  - **Three session types.** Base sessions stay below VT1 (weeks 1 to 4 for everyone). Endurance sessions sit between VT1 and VT2 (pieces of 2 to 3 minutes). Lactic sessions go above VT2 (20 to 45 seconds with at least three times as much easy recovery).
  - **Easy aerobic days** in the Fatmax zone, starting at 15 to 20 minutes and building to 30 to 40.
  - Weeks 4, 8 and 12 are lighter, no interval weight training session runs longer than about 50 minutes, one barbell is enough, and the program ends with a retest.
- **Recommended readings** chosen for the person's profile, each with a working DOI link.

The interpretation follows fixed rules applied to the measured values. It is a structured first draft for learning, not a clinical judgment. Read it critically, check it against the figures, and be ready to explain where you agree or disagree.

---

## Troubleshooting

| Problem | What to do |
|---|---|
| "R could not start" | Check the internet connection and reload. Campus or work networks sometimes block the sites that supply R (`webr.r-wasm.org`, `cran.r-universe.dev`, `repo.r-wasm.org`). Try another network or browser. |
| "VO2, VCO2 and VE were not all found" | The file was probably re-saved in Excel or is not the breath-by-breath export. Export the file again from the cart and upload it unedited. |
| Percentiles, METs or breathing reserve show "–" | Age, sex, height or body mass was missing from the file header. Enter them in the cart software and export again. |
| No heart rate zones | The file has no heart rate column, or heart rate was lost for most of the test. |
| A threshold looks wrong | Look at the threshold panels. The automatic choice can miss in noisy data. Thresholds can be set by hand by running the analysis in R (`engine.R`, section 0). |
| The page stays on "Loading" | The first load can take up to two minutes on a slow connection. If it takes longer, reload the page. |

---

## The Workbench indices

Two measures in the report are interpretive heuristics developed for the CPET Workbench. They are not established clinical standards, and neither has a normative range.

- **Separation of RER 1.0 from VT2.** RER reaching 1.0 well before VT2 is read as evidence of better lactate metabolism. RER reaching 1.0 only after VT2 is flagged as an area to improve.
- **Time above VT2.** The time spent above VT2 before the test ends is read as a surrogate of anaerobic capacity. A short time is flagged as an area to improve.

These flags shape the 12-week program. They decide which interval weight training day, endurance or lactic, comes more often.

---

## Intended use

The CPET Workbench is an education and training tool. It applies published methods and reference values to data from a metabolic cart. It is not a medical device, and its output is not a clinical diagnosis. Abnormal or unexpected findings in a real participant should be referred to a qualified clinician.

---

## About

The CPET Workbench was designed and developed by Derek A. Crawford, PhD. The analysis is written in R on the whippr package and runs in the browser through webR.

### How to cite

Crawford, D. A. (2026). *CPET Workbench* (Version 1.0) [Computer software]. https://dcrawfordphd.github.io/CPET-Workbench/

### License

- **Code** (`engine.R`, `build_index.R`, `index_template.html`, and the code in `index.html`, `interpret.html` and the `week` pages) is released under the MIT License. See `LICENSE`.
- **Interpretation text and rules** (the guide in `logic.html`, the wording of the reports, the rating rules, the Workbench indices, the exercise prescription and the 12-week program logic) are released under the Creative Commons Attribution-NonCommercial 4.0 International License (CC BY-NC 4.0). See `LICENSE-CONTENT.md`.

The whippr package, webR and the other R packages the site loads keep their own licenses.
