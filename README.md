# Early invasive airway and subsequent hypernatremia after acute stroke

R and SQL code for a landmark cohort study of adults with acute stroke (ischemic stroke,
intracerebral hemorrhage or subarachnoid hemorrhage) in MIMIC-IV 3.1 and eICU-CRD 2.0.
The exposure is an endotracheal or tracheostomy tube documented in the first 6 h after ICU
admission; the primary outcome is any laboratory sodium above 145 mmol/L after 6 h through 48 h
(or ICU discharge) among patients whose sodium stayed within 135-145 mmol/L through 6 h.
The two databases are analyzed separately.

## Data access
Both databases are distributed by PhysioNet to credentialed users who complete human-subjects
training and sign the data use agreement:
- MIMIC-IV 3.1: https://doi.org/10.13026/kpb9-mt58
- eICU-CRD 2.0: https://doi.org/10.13026/C2WM1R

No data are included in this repository. Keep the original compressed CSV files and file names.

## Requirements
R (tested with 4.6.1) and the packages DBI, duckdb, sandwich, mice, ggplot2, patchwork, ragg,
officer, flextable and jsonlite.

```r
install.packages(c("DBI", "duckdb", "sandwich", "mice", "ggplot2", "patchwork", "ragg",
                   "officer", "flextable", "jsonlite"))
```

## Run
```sh
Rscript run_all.R --mimic /path/to/mimic-iv-3.1 --eicu /path/to/eicu-crd-2.0 \
  --private /path/outside/repo/private --output results
```
Add `--reuse` to skip extraction when the private extracts already exist. Patient-level
extracts are written only to the private folder (file mode 0600); everything in `results/`
is aggregate.

## Files
- `run_all.R`: workflow entry point.
- `sql/`: cohort, exposure, laboratory, osmotic-therapy and covariate definitions
  (`mimic.sql`, `eicu.sql`, `features.sql`, `labs_*.sql`, `osmo_*.sql`, `final_*.sql`).
- `R/01_extract.R`: DuckDB views over the CSV files and extraction.
- `R/02_cohort.R`: 6-hour landmark cohort, exposure and outcomes.
- `R/03_models.R`: logistic, modified Poisson and linear models with robust variance
  (HC1 in MIMIC-IV; hospital-clustered with small-sample correction and t(G - 1) inference in
  eICU-CRD), standardized risks, multiple imputation, product-term models and E-values.
- `R/04_analysis.R`: primary analysis and continuation rule, secondary outcomes, confounding,
  detection and selection analyses, effect modification and baseline tables.
- `R/05_tables.R`, `R/06_figures.R`, `R/07_export.R`: tables, figures and aggregate exports.

## Outputs
`estimates.csv` (all models), `table1_mimic.csv`, `table1_eicu.csv`, `testing.csv`,
`subgroups.csv`, `summary.json`, `tables.docx`, `results.rds` (aggregate only) and
`figures/` (TIFF and PNG).

The estimates are observational associations and do not measure the effect of intubation.

## License
MIT (see LICENSE).
