# Highway to Hitler: replication in R

**Website:** https://kalubalu91.github.io/highway-to-hitler/ (Problem Set 4, the code is in `docs/`)

R replication of Voigtländer & Voth (2026), "Highway to Hitler", *AEJ: Applied Economics* 18(1), 120-159
(Empirical Methods, University of Zurich, Problem Set 3). The code reproduces Table 3 (Panel A, cols 1-4),
Table 5, Figures 5 and 7, and our extension (leave-one-district-out estimates of Table 3, col 4).

## Data

**Included:** `data/` holds the analysis dataset we built from the authors' raw data
(`H2H_analysis_R.csv`, `.dta` and `.rds`: 3,231 towns, the same file in three formats).
Scripts `02` to `05`, which produce every table and figure in our report, read only this file,
so they run without downloading anything else.

**Not included:** the authors' raw data and code. They are 2.9 GB and belong to the authors'
replication package, so they are not redistributed here. They are needed only to rebuild the
dataset from scratch (`R/01_build_dataset.R`) and for the highway lines of the website map
(`R/06_export_for_web.R`). To get them:

1. Download the authors' replication package from openICPSR (free login required): https://doi.org/10.3886/E209608V1
2. Unzip it and rename the folder that contains `code/` and `rawdata/` to `RepPackage`.
3. Put `RepPackage/` in the root of this repository, next to `R/`.

The scripts only read from `RepPackage/` and never modify it.

## Folder structure

```
RepPackage/                 authors' replication package (not included, download it, see above)
R/00_master.R               runs scripts 01-05 in order (the whole analysis from the raw data)
R/01_build_dataset.R        builds the analysis dataset from RepPackage/rawdata
R/02_table3_figure5.R       Table 3 (Panel A, cols 1-4) and Figure 5
R/03_table5_iv.R            Table 5 (IV regressions with least-cost paths, cols 1-7)
R/04_figure7.R              Figure 7 and the regressions behind it (Table A.4, cols 1, 3, 4)
R/05_extension_loo.R        extension: leave-one-district-out estimates of Table 3, col 4
R/06_export_for_web.R       exports town positions, highway sections and Figure 5 points for the website
data/H2H_analysis_R.*       analysis dataset (.rds, .dta, .csv), created by 01_build_dataset.R (included)
output/                     tables and figures produced by the scripts (included here)
docs/                       the website (HTML, CSS, JavaScript), published with GitHub Pages
```

## How to run

1. Install the packages once: `install.packages(c("readxl", "haven", "dplyr", "sf", "ggplot2", "sandwich", "lmtest", "AER"))`
2. Set the working directory to the root of this repository (all paths are relative to it).
3. Run `source("R/00_master.R")`. It runs `R/01_build_dataset.R`, `R/02_table3_figure5.R`,
   `R/03_table5_iv.R`, `R/04_figure7.R` and `R/05_extension_loo.R` in this order (about a minute).
   Each script can also be run on its own, after `01_build_dataset.R`.

**Without the authors' package:** skip step 3 and run `R/02_table3_figure5.R` to `R/05_extension_loo.R`
one by one (`source("R/02_table3_figure5.R")`, and so on). They use the dataset already in `data/`.

Tested with R 4.3.3, sf 1.0-15 (`03_table5_iv.R` also with R 4.6.1, AER 1.2-17).
The build takes under a minute.

## What the build does

It translates the authors' build code (`RepPackage/code/code-build/`) into R:
votes and census data (`1_Falter_Plebscite.do`), unemployment (`4_Unemployment.do`),
distances to highways and least-cost paths (`5b_calc_distances.R`, `5_Distances.do`)
and the analysis variables (`6_Replication_dataset.do`). The vehicle, radio and
Weimar-stability steps are skipped: they are only used in Tables 6-8 and do not
change the sample. Stata's fuzzy name match (`reclink`) is rebuilt with a bigram
similarity score (threshold 0.6), keeping the authors' list of hand-corrected matches.

## What the IV script does

`03_table5_iv.R` drops the 31 terminal cities of the least-cost paths and estimates
the reduced form (cols 1-2), the placebo for Mar-Nov 1933 (col 3), the first stage
(cols 4-5) and two-stage least squares with `AER::ivreg` (cols 6-7), all with HC1
robust standard errors. The first-stage F is the squared robust t-statistic of the
instrument; the weak-IV robust p-value is the Anderson-Rubin test, which with one
instrument equals the p-value of the reduced form. Outputs: `output/table5_iv.tex`,
`output/table5_vs_paper.csv` and `output/table5_key_numbers.csv` (IV vs OLS on the
same sample).

## What the Figure 7 script does

`04_figure7.R` uses the 256 towns with unemployment data and the baseline controls
only (no district FE), as in the paper. It runs the regressions of Supplemental
Appendix Table A.4 (cols 1, 3, 4) with HC1 robust standard errors and draws two
residual binscatters (25 equal-sized bins), with the same method as Figure 5.
Outputs: `output/figure7.pdf` / `.png` and `output/figure7_vs_paper.csv`.

## What the extension script does

`05_extension_loo.R` re-estimates Table 3, column 4 (all controls and district FE) 71 times,
each time dropping all towns of one district (`Regierungsbezirk`), with HC1 robust standard
errors. No simulation or random numbers are involved, so no seed is needed.
Outputs: `output/table_extension_loo.tex` (Table 3 of the report) and
`output/extension_loo_all.csv` (all 71 estimates).

## Checks against the paper

| | Ours | Paper |
|---|---|---|
| Towns in sample | 3,231 | 3,231 |
| Table 3, cols 1-4 (β, robust SE) | identical to 4 decimals | |
| Table 2 means (full sample) | identical | |
| Table 5, cols 1-7 (β, robust SE, N, adj. R²) | identical | |
| Table 5: first-stage F (cols 4-5) | 676.0; 478.6 | 676.0; 478.7 |
| Table 5: weak-IV robust p-value (cols 6-7) | <0.001; 0.004 | <0.001; 0.004 |
| Figure 7 / Table A.4 cols 1, 3, 4 (β, robust SE, N, adj. R²) | identical | |
| Towns within 20 km of construction | 1,067 | 1,068 |
| Towns with unemployment change (Fig. 7) | 256 | 256 (Table A.4); 253 (text) |

Known differences:
- **One town at the 20 km cutoff.** Jügesheim lies 20.0003 km from the nearest
  segment in our calculation, so it falls just outside 20 km. Small differences in
  the coordinate transformation (PROJ library version) probably put it just inside
  in the authors' run. Counting it inside reproduces the paper exactly (Table 2,
  Table 3 cols 5-6: 0.123 and 0.120). Results that use log distance are unaffected.
- **Figure 7 sample.** The authors' own code and their Table A.4 use 256 towns; the
  paper's main text says 253. Oberhausen (+18 pp change in unemployment) looks like
  a data error, but we keep it, as the authors do.
- **District fixed effects.** The paper says 77 districts; 71 of them have towns
  in the sample. Results are identical, so this is only a matter of description.
- **Terminal cities.** The paper's text says 27 terminal cities; the authors' code
  flags 31. We follow the code, which reproduces the paper's N (3,200).
- **Table 5, column 7.** Stata's `ivreghdfe` drops districts that contain a single
  town. We drop the one such district by hand, which gives the paper's N (3,181)
  and standard error (0.0281); the coefficient does not change. Columns 2, 3 and 5
  keep it, as the authors' `areg` does (R warns about it; this is expected).
- **First-stage F in column 5.** 478.6 vs 478.7: a rounding-level difference in
  how Stata computes the robust F. All other numbers in Table 5 are identical.

## Website (Problem Set 4)

The interactive website lives in `docs/` and is published with GitHub Pages
(Settings > Pages > Deploy from a branch > `main`, folder `/docs`). It is plain HTML, CSS and
JavaScript with no libraries, so it can also be opened locally by double-clicking `docs/index.html`.

- `index.html`, `style.css`: page text and layout.
- `app.js`: the interactive charts (Figure 5, Table 3, Table 5, Figure 7, the extension) and the replication table.
- `art.js`: the map of all towns and highway sections.
- `data.js`: coefficients copied from the CSV files in `output/` (Tables 3 and 5, Table A.4, the extension).
- `pts.js`, `towns.js`: Figure 5 points, town positions and vote changes, built from the files that
  `R/06_export_for_web.R` writes to `output/web/`.

