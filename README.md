# RDC Multi-Site Retrospective Analysis

R code for a retrospective analysis of patients referred to **Rapid Diagnostic Centres (RDCs)** with non-site-specific (vague) cancer symptoms across four sites. The analysis describes and compares the sites, derives symptom phenotypes, models which factors are associated with a cancer diagnosis, and estimates risk by subgroup.

> **No data are included.** The source data are patient-level NHS data held under governance agreements. Only code is shared. Never commit extracts or the `output/` folder.

## Repository

```
.
├── rdc_analysis.R   # the full analysis, run top to bottom
├── README.md
└── .gitignore
```

## What the script does

| Section | Content |
|---------|---------|
| 0 | Setup, file paths, code dictionaries, helper functions |
| 1 | Loads the four site extracts and harmonises them into one patient-level cohort |
| 2 | Harmonises symptoms, comorbidities and RDC investigations into a common code scheme |
| 3 | Descriptive analysis: Table 1 by site, cancer vs non-cancer tests, symptom/test prevalence with PRR and OR, pathway timelines |
| 4 | Symptom **phenotype** definitions and phenotype × demographic / investigation tables |
| 5 | Logistic regression (Models A–H) and site-effect attenuation plot |
| 6 | Risk prediction: ROC/AUC, calibration, observed vs predicted risk heatmaps |

Tables (CSV) and figures (PNG) are written to `output/`.

## Key definitions

**Cohort.** Patients accepted to the RDC after triage. Final diagnosis status is harmonised to a common 1–7 scheme; patients who self-discharged (6) or whose investigations were ongoing (7) are excluded from outcome analyses.

**Outcomes.**
- *Cancer* (status 1) vs *non-cancer* (statuses 2–5).
- *Meaningful diagnosis* (cancer, or non-cancer referred to specialist care; statuses 1–2) vs *discharged to GP* (statuses 3–5).

**Symptom phenotypes** (binary; NA if no symptoms recorded):

| Phenotype | Definition |
|-----------|-----------|
| Constitutional | ≥2 of: unexplained weight loss, fatigue, malaise, loss of appetite |
| Laboratory | Anaemia **or** abnormal laboratory finding |
| Imaging | Abnormal radiology suggesting cancer |
| Pain | Progressive pain |
| Abdominal | Vague abdominal pain **or** bloating **or** nausea/vomiting |

**Regression models** (outcome: cancer vs non-cancer; reference: female, age <60, 1–2 symptoms, Kingston):

| Model | Covariates |
|-------|-----------|
| A | Site |
| B | + age, sex |
| C | + symptom count (1–2, 3–4, 5–6, 7+) |
| D | + constitutional, pain, abdominal phenotypes |
| E | + laboratory, imaging phenotypes |
| F | Individual symptoms + age, sex, symptom count (no site) |
| G | Phenotypes + age, sex, symptom count (no site) |
| H | As G, outcome = meaningful diagnosis |

Models A–E are fitted on the same complete-case sample so changes in the site odds ratios reflect the added covariates, not a changing sample.

**Prediction.** A clinical model (age, sex, five phenotypes) gives predicted risk. AUC and calibration are *apparent* (in-sample) performance only.

## Requirements

R ≥ 4.1 and:

```r
install.packages(c("tidyverse", "readxl", "janitor", "lubridate", "broom", "pROC"))
```

`tidyr` ≥ 1.3.0 is required (`separate_longer_delim`).

## Running

1. Obtain the extracts through the appropriate governance route.
2. Set the data folder and check the file names in `FILES` (section 0):
   ```r
   Sys.setenv(RDC_DATA_DIR = "path/to/your/data")
   ```
3. Run `rdc_analysis.R` in a fresh R session. Clear error messages list any expected column that is missing from an extract.

## Assumptions to check against your extracts

- Column names are matched after `janitor::clean_names()`; the script stops with a list of any that are missing.
- GSTT final diagnosis (`primary_dx_2`) is assumed to use the same 1–7 scheme as the other sites.
- NM and KG dates are read as month/day/year text; GSTT as year-month-day.
- NM manual corrections (rows 309, 1085, 1163) refer to row positions in the original file.
- Single-letter Chelwest ethnicity codes are treated as unknown until the data dictionary is confirmed.
- Plots use anonymised site labels (Site 1–4).

## Limitations

- Retrospective data: associations are not causal and site differences may reflect referral and recording practice as well as case-mix.
- Missing data are handled by complete-case analysis; missingness by site is written to `output/missingness_pct_by_site.csv`.
- Prediction performance is not externally or cross-validated.

## Data & privacy

- Do not commit data, `output/`, or tables containing small cell counts (see `.gitignore`).
- Heatmap cells with fewer than 10 patients are suppressed; check other outputs before sharing.

## Contact

*Add authors, funder, governance/ethics reference and licence.*
