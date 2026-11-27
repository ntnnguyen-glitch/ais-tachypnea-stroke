# Tachypnea with preserved oxygen saturation after acute ischemic stroke

Code for the study "Tachypnea during hours with preserved oxygen saturation and in-hospital mortality after acute ischemic stroke in two intensive care cohorts".

Adults with acute ischemic stroke who were alive in the ICU 12 hours after admission are studied in MIMIC-IV v3.1 (one center) and eICU-CRD v2.0 (multicenter). The two databases are analysed separately and never pooled.

## Data access

Both databases are available on PhysioNet to credentialed users who have completed the required training and signed the data use agreements:

- MIMIC-IV v3.1: https://doi.org/10.13026/kpb9-mt58
- eICU-CRD v2.0: https://doi.org/10.13026/C2WM1R

No patient-level data are included in this repository.

## Requirements

R 4.6.1 with the following packages (versions used for the published results):

| Package | Version |
|---|---|
| DBI | 1.3.0 |
| duckdb | 2.0.0 |
| sandwich | 3.1.3 |
| ggplot2 | 4.0.4 |
| patchwork | 1.3.2 |
| ragg | 1.5.2 |
| officer | 0.7.8 |
| flextable | 0.10.4 |
| jsonlite | 2.0.0 |
| mice | 3.19.0 |

```r
install.packages(c("DBI", "duckdb", "sandwich", "ggplot2", "patchwork", "ragg",
                   "officer", "flextable", "jsonlite", "mice"))
```

## Running the analysis

Download the official gzip-compressed CSV releases. The MIMIC-IV folder must contain the `hosp/` and `icu/` subfolders; the eICU-CRD folder must contain `patient.csv.gz` and the other tables directly.

```sh
Rscript run_all.R \
  --mimic /path/to/mimic-iv-3.1 \
  --eicu /path/to/eicu-crd-2.0 \
  --private /path/to/private-cache \
  --output results
```

Add `--reuse` to skip extraction when the private cache already holds the extracted files. Keep the private cache outside any shared or version-controlled folder, because it contains patient-level records.

## Workflow

| File | Content |
|---|---|
| `sql/mimic.sql`, `sql/eicu.sql` | Index ICU stays, hourly vital signs (hours 0-12), first motor GCS score, documented invasive airway, oxygen delivery devices (MIMIC-IV), limitation of treatment by hour 12, APACHE IV score (eICU-CRD) |
| `sql/features.sql` | Qualifying hours, exposure, early heart rate and systolic blood pressure, outcomes |
| `sql/history_mimic.sql`, `sql/history_eicu.sql` | Documented COPD, heart failure, atrial fibrillation or flutter, diabetes |
| `R/01_extract.R` | Runs the SQL in DuckDB on the CSV files and saves the extracted rows to the private cache |
| `R/02_cohort.R` | 12-hour landmark, four-hour minimum, exposure groups, outcome variables |
| `R/03_models.R` | Logistic and modified Poisson models, HC0 and hospital-clustered sandwich variance, standardized risks, E-values |
| `R/04_analysis.R` | Primary, secondary, confounding-control, shape, sensitivity (including multiple imputation of the motor GCS score) and interaction analyses; baseline table |
| `R/05_tables.R` | Tables 1 and 2 and Supplementary Tables A.2 and A.3 |
| `R/06_figures.R` | Figures 1 to 3 |
| `run_all.R` | Runs the full workflow |

## Outputs

- `estimates.csv`: one row per estimate, by database
- `results.rds`, `summary.json`: cohort flow, baseline summaries and results (aggregate only)
- `table1_mimic.csv`, `table1_eicu.csv`, `tables.docx`: tables
- `figures/`: Figure_1 to Figure_3 as TIFF, PNG and PDF

## Definitions

- Hourly values: median of all recorded values within each clock hour from ICU admission (hours 0 to 11), without interpolation. Plausible ranges: SpO2 50-100%, respiratory rate 4-65/min.
- Qualifying hour: hourly median SpO2 of at least 94% and a recorded respiratory rate. At least four qualifying hours are required.
- Exposure: share of qualifying hours with a median respiratory rate of at least 22/min, modelled per 25 percentage points; groups 0%, >0-25% and >25%.
- Landmark: alive and still in the ICU and hospital 12 hours after ICU admission.
- Primary outcome: death before hospital discharge after hour 12. Secondary outcomes: death in the index ICU stay; in-hospital death within 7 days of the landmark.
- Primary model: logistic regression adjusted for age, sex, first motor GCS score in hours 0-6 (missing indicator, value 6) and documented invasive airway in hours 0-12. MIMIC-IV uses HC0 standard errors; eICU-CRD uses hospital-clustered standard errors with small-sample correction and t(G - 1) inference.
- Continuation rule: further analyses are run only if the adjusted primary odds ratio is above 1 with two-sided P < 0.05 in both databases.

## License

MIT License. See `LICENSE`.
