# RDC Multi-Site Retrospective Analysis

R code for a retrospective analysis of patients referred to **Rapid Diagnostic Centres (RDCs)** with non-site-specific (vague) cancer symptoms at four sites. It derives symptom phenotypes, compares sites, models factors associated with a cancer diagnosis, and estimates predicted cancer risk by subgroup.

> **No data are included.** The source data are patient-level NHS data held under governance agreements. Only code is shared. Do not commit extracts or outputs (see `.gitignore`).

## Script

`rdc_analysis.R`: run top to bottom in one R session.

| Section | Content |
|---------|---------|
| 0 | Code dictionaries: recorded letter codes mapped to symptom, comorbidity and test labels |
| 1 | Loads the four site extracts; keeps patients accepted to the RDC |
| 2 | Cleans each site's table: ethnicity, symptoms, comorbidities and RDC tests |
| 3 | Combines the sites into one patient-level table |
| 4 | Descriptives by site (age, sex, ethnicity, symptom count, comorbidities, RDC tests), cancer vs non-cancer comparisons, pathway timelines, symptom prevalence (PRR / OR) |
| 5 | **Symptom phenotype definitions** and how common each phenotype is by subgroup |
| 6 | Logistic regression, Models A-H; site-effect plot |
| 7 | Risk prediction: AUC and predicted-risk heatmap |

## Definitions

**Symptom phenotypes** (a patient can have more than one):

| Phenotype | Definition |
|-----------|-----------|
| Constitutional | At least two of: unexplained weight loss, fatigue, malaise, loss of appetite |
| Laboratory | Anaemia **or** abnormal laboratory finding |
| Imaging | Abnormal radiology suggesting cancer |
| Pain | Progressive pain |
| Abdominal | Vague abdominal pain **or** bloating **or** nausea/vomiting |

**Outcomes**
- *Cancer vs non-cancer*: final diagnosis status 1 vs 2-5. Self-discharged (6) and ongoing investigations (7) are excluded.
- *Meaningful diagnosis vs discharged to GP*: status 1-2 (cancer, or non-cancer referred to specialist care) vs 3-5.

**Models** (reference: female, age <60, 1-2 symptoms, Kingston)

| Model | Covariates |
|-------|-----------|
| A | Site |
| B | A + age group, sex |
| C | B + symptom count |
| D | C + constitutional, pain, abdominal phenotypes |
| E | D + laboratory, imaging phenotypes |
| F | Age, sex, symptom count, individual symptoms (no site) |
| G | Age, sex, symptom count, five phenotypes (no site); used for risk prediction |
| H | As G, outcome = meaningful diagnosis vs discharged to GP |

Plots use anonymised site labels (Site 1-4); Site 4 (Kingston) is the reference.

## Requirements

R >= 4.1 and the packages `tidyverse`, `readxl`, `janitor`, `broom`, `pROC`.

## Running

Set `DATA_DIR` near the top of `rdc_analysis.R` to the folder holding the extracts, check the file names in the `FILES` list in section 1, and run the script top to bottom.

## Limitations

Retrospective data; associations are not causal. Predicted risk and AUC are apparent (in-sample) performance only, with no external validation.

## Contact

*Add authors, funder, governance/ethics reference and licence.*
