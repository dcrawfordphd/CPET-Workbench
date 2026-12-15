# CPET Workbench (KIN 4870, Human Performance Lab, UCM)

A web page that turns a breath-by-breath metabolic cart export into the full
UCM CPET report. Students open the page, choose their CSV file, and receive
the report in the browser, with buttons to download it as HTML or save it as
a PDF.

The analysis is the same R script used in the lab (`engine.R`, a copy of
`whippr_treadmill_report.R`). It runs inside the student's browser through
webR (R compiled to WebAssembly), so the data file never leaves the student's
computer and no server is needed.

## Files

| File | Purpose |
|---|---|
| `index.html` | The upload page for the CPET report, with a copy of the analysis script built in |
| `interpret.html` | The CPET Assessment Workbench: the same page, whose report (the CPET Interpretation and Prescription Report) adds an Interpretation tab with fitness status, a system review, areas to improve, a starting prescription, a 12-week program and recommended readings |
| `engine.R` | The analysis script (whippr 1.0.0) |
| `index_template.html`, `build_index.R` | Used to rebuild `index.html` after the script changes |
| `.nojekyll` | Tells GitHub Pages to serve the files as they are |

## Publish on GitHub Pages

1. Create a new public repository on GitHub (for example, `cpet-report`).
2. Upload `index.html`, `interpret.html`, `engine.R`, `README.md` and `.nojekyll` to the top
   level of the repository (Add file, Upload files, Commit).
3. Open Settings, then Pages. Under "Build and deployment", set Source to
   "Deploy from a branch", choose the `main` branch and the `/ (root)` folder,
   and save.
4. After a minute or two, the page is live at
   `https://<your-user-name>.github.io/cpet-report/`, and the interpretation
   version at `https://<your-user-name>.github.io/cpet-report/interpret.html`.
   Post whichever link fits the assignment.

## Opening the page without GitHub

`index.html` also works when opened straight from a folder on your computer
(double-click it). Browsers do not let a page opened that way read the
`engine.R` file beside it, so the page then uses the copy of the script built
into it. It still needs an internet connection to download R and the
packages.

## Updating the analysis

Edit the R script as usual, save it as `engine.R`, and upload it to the
repository in place of the old one. On GitHub Pages the page loads the newest
`engine.R` each time it opens. To update the built-in copy as well, run
`build_index.R` in this folder and upload the new `index.html` and `interpret.html`. Settings at the top of the script (stage length,
institution name, averaging window) apply to every student's report.

## What students should know

- Use a current version of Chrome, Edge, Firefox or Safari on a laptop or
  desktop computer.
- The first visit takes about a minute while R and the packages load. The
  analysis itself takes one to three minutes. Later visits load faster.
- Upload the cart's breath-by-breath export (CSV), unedited.
- Everything is automatic: the start of exercise, the thresholds and the
  training zones. When the gas exchange threshold cannot be identified, the
  report uses a two-zone model split at the respiratory compensation point.

## Requirements and limits

- The page downloads webR from `webr.r-wasm.org` and the R packages from
  `cran.r-universe.dev` (whippr 1.0.0) and `repo.r-wasm.org`. If a campus
  network blocks those sites, the page cannot start.
- The CSV must use the column names of the lab's cart export (TIME, VO2,
  VCO2, VE, HR, RER, RR, Vt, PetO2, PetCO2, VO2/kg).
- Running the script in RStudio gives the same report, plus PNG figures and
  CSV tables in a folder.
