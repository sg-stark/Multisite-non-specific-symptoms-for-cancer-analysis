# =============================================================================
# RDC multi-site retrospective analysis
# =============================================================================
# Patients referred to Rapid Diagnostic Centres (RDCs) with non-site-specific
# symptoms, four sites: GSTT, North Middlesex (NM), Chelsea & Westminster (CW),
# Kingston (KG).
#
# Sections
#   0. Setup, configuration and helper functions
#   1. Load and harmonise the four site extracts into one cohort
#   2. Symptoms, comorbidities and RDC investigations (harmonised codes)
#   3. Descriptive analysis (site comparison, cancer vs non-cancer, timelines)
#   4. Symptom phenotype definitions and phenotype x demographic tables
#   5. Logistic regression (cancer; meaningful diagnosis) and site attenuation
#   6. Risk prediction (AUC, calibration, observed vs predicted risk heatmaps)
#
# DATA ARE NOT INCLUDED. Set RDC_DATA_DIR (or edit FILES below) to point at
# your local copies of the extracts. Outputs are written to ./output/, which
# must NOT be committed (see .gitignore).
#
# Requires R >= 4.1. Run top to bottom in a fresh session.
# =============================================================================


# 0. SETUP ====================================================================

suppressPackageStartupMessages({
  library(tidyverse)   # dplyr, tidyr, stringr, readr, ggplot2, purrr, tibble
  library(readxl)
  library(janitor)
  library(lubridate)
  library(broom)
  library(pROC)
})

DATA_DIR <- Sys.getenv("RDC_DATA_DIR", unset = "data")
OUT_DIR  <- "output"
dir.create(OUT_DIR, showWarnings = FALSE)

# Edit file names to match your extracts
FILES <- list(
  gstt = file.path(DATA_DIR, "GSTT_provider_code=1.xlsx"),
  nm   = file.path(DATA_DIR, "North_Middlesex_missing_clinical_data.csv"),
  cw   = file.path(DATA_DIR, "ChelWest_deidentified.xlsx"),
  kg   = file.path(DATA_DIR, "Kingston_pseudonymised.xlsx")
)

# Plots use anonymised site labels; KG is the reference site in all models
SITE_LABELS <- c(GSTT = "Site 1", NM = "Site 2", CW = "Site 3", KG = "Site 4")

# Cells with fewer patients than this are suppressed in heatmaps
MIN_CELL <- 10

# --- Code dictionaries (shared coding scheme used by NM, CW, KG and GSTT) -----
SX_LABELS <- c(
  a = "Unexplained weight loss", b = "Loss of appetite", c = "Fatigue",
  d = "Nausea and vomiting", e = "Malaise", f = "Bloating",
  g = "Vague abdominal pain", h = "Progressive pain", i = "GP gut feeling",
  j = "Unexplained breathlessness", k = "Unexplained thromboembolism",
  l = "Abnormal laboratory finding", m = "Abnormal radiology suggesting cancer",
  n = "Anaemia", o = "Jaundice", `888` = "Other"
)
TEST_LABELS <- c(
  a = "Referred straight to MDT", b = "Chest X-ray", c = "Urine dipstick",
  d = "FIT", e = "FBC", f = "Other blood tests", g = "CT chest",
  h = "CT abdomen", i = "CT pelvis", j = "CT full body", k = "CT colon",
  l = "PET-CT", m = "Ultrasound", n = "Endoscopy", o = "Colonoscopy",
  p = "Biopsy", q = "ECG", r = "CT CAP", s = "MRI", `888` = "Other"
)
SX_VALID   <- c(letters[1:15], "888", "999")           # 999 = unknown
CM_VALID   <- c("0", letters[1:12], "888", "999")      # 0 = no comorbidity
TEST_VALID <- c("0", letters[1:19], "888", "999")      # 0 = none

# GSTT stores multi-select fields as one 0/1 column per option
GSTT_SX_MAP   <- setNames(c(letters[1:15], "888", "999"), c(1:15, 888, 999))
# GSTT code 999 is treated as "other" (888), as in the original analysis
GSTT_TEST_MAP <- setNames(c("0", letters[1:19], "20", "888"), c(0:20, 999))
GSTT_COMORB   <- c(
  hypertension = "a", cardiovascular = "b", diabetes = "c",
  cerebrovascular = "d", copd = "e", arthritis = "f",
  physical_disability = "g", cancer = "h", mental_illness = "i",
  cognitive_impairment = "j", despression = "k",   # [sic] column name in extract
  obesity = "l"
)
GSTT_ETHNICITY <- c(
  "white english/welsh/scottish", "white irish", "white gypsy",
  "any other white", "white & black caribbean", "white & black african",
  "white & asian", "other mixed", "indian", "pakistani", "bangladeshi",
  "chinese", "any other asian", "black african", "black caribbean",
  "any other black", "arab", "any other ethnic group"
)

# --- Helper functions ---------------------------------------------------------

# Leading integer of a value such as "1 = accepted to RDC" or 1 -> 1
leading_digit <- function(x) {
  suppressWarnings(as.numeric(str_extract(as.character(x), "^\\d+")))
}

# Parse dates whether stored as Date/POSIXct or as text
parse_date_any <- function(x, orders = c("mdY HMS", "mdY HM", "mdY")) {
  if (inherits(x, c("Date", "POSIXt"))) return(as.Date(x))
  as.Date(parse_date_time(as.character(x), orders = orders, quiet = TRUE))
}

recode_sex <- function(x) {
  x <- str_to_lower(str_trim(as.character(x)))
  case_when(
    x %in% c("1", "male", "m")   ~ "male",
    x %in% c("2", "female", "f") ~ "female",
    TRUE                         ~ NA_character_
  )
}

# Aggregate free-text / labelled ethnicity into White, Black, Asian, Mixed,
# Other. Placeholder values and single-letter codes are set to NA (the CW
# single-letter codes are undefined in the extract; map them here if the
# data dictionary is confirmed).
aggregate_ethnicity <- function(x) {
  x <- str_to_lower(str_trim(as.character(x)))
  case_when(
    is.na(x) | x %in% c("", "#n/a", "0", "99", "not stated",
                        "other - not known", "other - not stated") |
      str_detect(x, "^[a-z]$")                                   ~ NA_character_,
    str_detect(x, "mixed|white (and|&) (black|asian)")           ~ "Mixed",
    str_detect(x, "black|african|caribbean|carribean|somali")    ~ "Black",
    str_detect(x, "asian|indian|pakistani|bangladeshi|chinese|azerbaijan") ~ "Asian",
    str_detect(x, "white|british|irish|cyprus|kosovan|serbia|albanian|poland|polish|greek|greece|italian|bulgaria") ~ "White",
    TRUE                                                         ~ "Other"
  )
}

need_cols <- function(df, cols, site) {
  miss <- setdiff(cols, names(df))
  if (length(miss)) {
    stop(site, ": expected column(s) not found: ",
         paste(miss, collapse = ", "), call. = FALSE)
  }
}

# Split a ';'-separated multi-select field into one row per patient x code.
# Only the leading code token is kept ("e= malaise" -> "e", "888 = other" -> "888").
extract_codes <- function(df, fields, valid) {
  df |>
    select(site, id, all_of(fields)) |>
    pivot_longer(all_of(fields), values_to = "raw") |>
    select(site, id, raw) |>
    separate_longer_delim(raw, delim = ";") |>
    mutate(code = str_to_lower(str_extract(str_trim(raw), "^[A-Za-z0-9]+"))) |>
    filter(code %in% valid) |>
    distinct(site, id, code)
}

# GSTT: one 0/1 column per option -> long (site, id, code)
gstt_codes <- function(df, prefix, map) {
  cols <- intersect(paste0(prefix, names(map)), names(df))
  df |>
    select(site, id, all_of(cols)) |>
    pivot_longer(all_of(cols), names_to = "col", values_to = "present") |>
    filter(present %in% 1) |>
    transmute(site, id, code = unname(map[str_remove(col, fixed(prefix))])) |>
    filter(!is.na(code)) |>
    distinct()
}

# Per-patient count of distinct codes. Patients whose only entry is 999
# (unknown), or with no entry, are "not recorded" and are dropped (-> NA).
count_codes <- function(long, ignore) {
  long |>
    group_by(site, id) |>
    summarise(recorded = any(code != "999"),
              n = n_distinct(code[!code %in% ignore]), .groups = "drop") |>
    filter(recorded) |>
    select(site, id, n)
}

# Wide 0/1 indicator columns, one per code
to_wide <- function(long, prefix, drop = "999") {
  long |>
    filter(!code %in% drop) |>
    distinct() |>
    mutate(v = 1L) |>
    pivot_wider(names_from = code, values_from = v,
                values_fill = 0L, names_prefix = prefix)
}

ensure_cols <- function(df, cols) {
  for (k in setdiff(cols, names(df))) df[[k]] <- 0L
  df
}

save_csv <- function(x, name) write_csv(x, file.path(OUT_DIR, paste0(name, ".csv")))

save_plot <- function(p, name, w = 7, h = 5) {
  ggsave(file.path(OUT_DIR, paste0(name, ".png")), p, width = w, height = h, dpi = 300)
}

# Association p-value: chi-squared, or Fisher when any expected count < 5
assoc_p <- function(x, y) {
  tab <- table(x, y)
  if (min(dim(tab)) < 2) return(NA_real_)
  exp_min <- min(suppressWarnings(chisq.test(tab))$expected)
  if (exp_min < 5) fisher.test(tab, simulate.p.value = TRUE, B = 1e5)$p.value
  else chisq.test(tab)$p.value
}

# Odds ratios with Wald 95% CIs from a glm
or_table <- function(model) {
  tidy(model) |>
    filter(term != "(Intercept)") |>
    mutate(OR = exp(estimate),
           ci_low = exp(estimate - 1.96 * std.error),
           ci_high = exp(estimate + 1.96 * std.error),
           p_label = if_else(p.value < 0.001, "<0.001", as.character(round(p.value, 3)))) |>
    select(term, OR, ci_low, ci_high, p.value, p_label)
}

TERM_LABELS <- c(
  "age_cat>=60" = "Age >=60 years", "sexmale" = "Male sex",
  "symptom_count_cat3-4" = "3-4 symptoms", "symptom_count_cat5-6" = "5-6 symptoms",
  "symptom_count_cat7+" = "7+ symptoms",
  "constitutional_phenotype" = "Constitutional phenotype",
  "lab_phenotype" = "Laboratory phenotype", "imaging_phenotype" = "Imaging phenotype",
  "pain_phenotype" = "Pain phenotype", "abdominal_phenotype" = "Abdominal phenotype"
)

forest_plot <- function(or_df, drop_7plus = TRUE) {
  d <- or_df |> mutate(term = recode(term, !!!TERM_LABELS))
  if (drop_7plus) d <- filter(d, term != "7+ symptoms")   # sparse category
  ggplot(d, aes(reorder(term, OR), OR)) +
    geom_point(size = 3, colour = "#1f78b4") +
    geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.15, colour = "#1f78b4") +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
    scale_y_log10() + coord_flip() + theme_bw(base_size = 12) +
    labs(x = NULL, y = "Adjusted odds ratio (log scale)")
}


# 1. LOAD AND HARMONISE =======================================================
# Each site uses different column names and codings. Everything is converted to
# one row per patient with: site, id, age, sex, ethnicity_agg, ps (0-4),
# final_status (1-7), n_consultations and three pathway dates.
#
# final_status (same scheme at all sites):
#   1 cancer | 2 non-cancer, specialist referral | 3 non-cancer, back to GP with
#   action | 4 back to GP, nothing further | 5 watchful waiting |
#   6 self-discharged | 7 investigations ongoing

## 1a. North Middlesex ---------------------------------------------------------
nm_raw <- read_csv(FILES$nm, show_col_types = FALSE, name_repair = "unique_quiet") |>
  rename(any_of(c(`Research ID` = "Research ID...1",
                  `Final Diagnosis status` = "Date of test (DD/MM/YYYY)...30"))) |>
  select(-any_of("Research ID...3")) |>
  clean_names() |>
  mutate(.row = row_number())

need_cols(nm_raw, c("research_id", "gender", "ethnicity", "result_of_referral",
                    "final_diagnosis_status",
                    "performance_status_for_adults_at_referral_to_the_rdc",
                    "symptoms_at_presentation_multiple_symptoms_selection_allowed",
                    "co_morbidities_multiple_co_morbidities_selection_allowed",
                    "number_of_consultations_before_referral",
                    "date_of_referral_to_rdc_dd_mm_yyyy", "date_of_triage_dd_mm_yyyy",
                    "cancer_faster_diagnosis_pathway_end_date_dd_mm_yyyy"), "NM")

# Age may be stored in more than one column (and as text): coalesce digits
age_cols <- str_subset(names(nm_raw), "^age(_\\d+)?$")
if (length(age_cols) == 0) stop("NM: no age column found", call. = FALSE)
nm_raw$age_num <- reduce(
  map(age_cols, \(k) as.numeric(str_extract(as.character(nm_raw[[k]]), "\\d+"))),
  coalesce
)

# Manual corrections specific to the NM extract (row positions in the raw file)
if (nrow(nm_raw) < 1163) warning("NM extract has fewer rows than expected; check manual corrections")
nm_raw <- nm_raw |> mutate(final_status = leading_digit(final_diagnosis_status))
nm_raw$final_status[nm_raw$.row == 1085] <- 3   # mis-coded in source
nm_raw$final_status[nm_raw$.row == 309]  <- 2   # mis-coded in source
nm_raw <- filter(nm_raw, .row != 1163)          # no NHS number recorded

nm_acc <- nm_raw |>
  filter(leading_digit(result_of_referral) == 1) |>      # accepted to RDC
  mutate(site = "NM", id = as.character(research_id))

## 1b. Chelsea & Westminster ---------------------------------------------------
cw_raw <- read_excel(FILES$cw, skip = 1) |> clean_names()
need_cols(cw_raw, c("trial_id", "age", "gender", "ethnicity", "result_of_referral",
                    "final_diagnosis_status",
                    "performance_status_for_adults_at_referral_to_the_rdc",
                    "symptoms_at_presentation_multiple_symptoms_selection_allowed",
                    "co_morbidities_multiple_co_morbidities_selection_allowed",
                    "number_of_consultations_before_referral",
                    "date_of_referral_to_rdc_dd_mm_yyyy", "date_of_triage_dd_mm_yyyy",
                    "cancer_faster_diagnosis_pathway_end_date_dd_mm_yyyy"), "CW")

cw_acc <- cw_raw |>
  filter(leading_digit(result_of_referral) == 1) |>
  mutate(site = "CW", id = as.character(trial_id),
         final_status = leading_digit(final_diagnosis_status))

## 1c. Kingston ------------------------------------------------------------------
kg_raw <- read_excel(FILES$kg) |> clean_names() |> filter(!is.na(pseudo_id))
need_cols(kg_raw, c("pseudo_id", "age_at_referral", "sex_description",
                    "ethnic_category_description", "result_of_referral",
                    "final_diagnosis_status",
                    "performance_status_for_adults_at_referral_to_the_rdc",
                    "symptoms_at_presentation_multiple_symptoms_selection_allowed",
                    "co_morbidities_multiple_co_morbidities_selection_allowed",
                    "number_of_consultations_before_referral",
                    "date_of_referral_to_rdc_dd_mm_yyyy", "date_of_triage_dd_mm_yyyy",
                    "cancer_faster_diagnosis_pathway_end_date_dd_mm_yyyy"), "KG")

kg_acc <- kg_raw |>
  filter(leading_digit(result_of_referral) == 1) |>
  mutate(site = "KG", id = as.character(pseudo_id),
         final_status = leading_digit(final_diagnosis_status))

## 1d. GSTT ----------------------------------------------------------------------
gstt_raw <- read_excel(FILES$gstt)
need_cols(gstt_raw, c("record_id", "provider_code", "triage1_outcome", "referral_age",
                      "sex", "ethnicity", "ethnic_other", "ps", "primary_dx_2",
                      "rdc_referral_date", "triage1_date", "diagnosis_fasterpathway_2",
                      names(GSTT_COMORB)), "GSTT")

gstt_acc <- gstt_raw |>
  filter(provider_code == 1, triage1_outcome == 1) |>      # accepted at triage
  mutate(site = "GSTT", id = as.character(record_id))

## 1e. Stack into one cohort ------------------------------------------------------
txt_orders <- c("mdY HMS", "mdY HM", "mdY")

cohort <- bind_rows(
  nm_acc |> transmute(
    site, id, age = age_num, sex = recode_sex(gender),
    ethnicity_agg = aggregate_ethnicity(ethnicity),
    ps = leading_digit(performance_status_for_adults_at_referral_to_the_rdc),
    final_status,
    n_consultations = leading_digit(number_of_consultations_before_referral),
    date_referral = parse_date_any(date_of_referral_to_rdc_dd_mm_yyyy, txt_orders),
    date_triage   = parse_date_any(date_of_triage_dd_mm_yyyy, txt_orders),
    date_end      = parse_date_any(cancer_faster_diagnosis_pathway_end_date_dd_mm_yyyy, txt_orders)),
  cw_acc |> transmute(
    site, id, age = as.numeric(age), sex = recode_sex(gender),
    ethnicity_agg = aggregate_ethnicity(ethnicity),
    ps = leading_digit(performance_status_for_adults_at_referral_to_the_rdc),
    final_status,
    n_consultations = leading_digit(number_of_consultations_before_referral),
    date_referral = parse_date_any(date_of_referral_to_rdc_dd_mm_yyyy, txt_orders),
    date_triage   = parse_date_any(date_of_triage_dd_mm_yyyy, txt_orders),
    date_end      = parse_date_any(cancer_faster_diagnosis_pathway_end_date_dd_mm_yyyy, txt_orders)),
  kg_acc |> transmute(
    site, id, age = as.numeric(age_at_referral), sex = recode_sex(sex_description),
    ethnicity_agg = aggregate_ethnicity(ethnic_category_description),
    ps = leading_digit(performance_status_for_adults_at_referral_to_the_rdc),
    final_status,
    n_consultations = leading_digit(number_of_consultations_before_referral),
    date_referral = parse_date_any(date_of_referral_to_rdc_dd_mm_yyyy, txt_orders),
    date_triage   = parse_date_any(date_of_triage_dd_mm_yyyy, txt_orders),
    date_end      = parse_date_any(cancer_faster_diagnosis_pathway_end_date_dd_mm_yyyy, txt_orders)),
  gstt_acc |> transmute(
    site, id, age = as.numeric(referral_age), sex = recode_sex(sex),
    ethnicity_agg = {
      lab  <- GSTT_ETHNICITY[as.integer(ethnicity)]
      free <- coalesce(lab == "any other ethnic group" & !is.na(ethnic_other) &
                         ethnic_other != "", FALSE)
      aggregate_ethnicity(if_else(free, as.character(ethnic_other), lab))
    },
    ps = as.numeric(ps) - 1,                 # GSTT codes PS 0-4 as 1-5
    final_status = as.numeric(primary_dx_2),
    n_consultations = NA_real_,              # not recorded at GSTT
    date_referral = parse_date_any(rdc_referral_date, "Ymd"),
    date_triage   = parse_date_any(triage1_date, "Ymd"),
    date_end      = parse_date_any(diagnosis_fasterpathway_2, "Ymd"))
) |>
  mutate(
    final_status = if_else(final_status %in% 1:7, final_status, NA_real_),
    age_cat = factor(if_else(age < 60, "<60", ">=60"), levels = c("<60", ">=60")),
    sex     = factor(sex, levels = c("female", "male")),
    ps_cat  = factor(if_else(ps <= 1, "0-1", "2-4"), levels = c("0-1", "2-4")),
    # Outcome 1: cancer vs non-cancer (excludes self-discharged / ongoing)
    outcome_cancer = factor(case_when(final_status == 1      ~ "cancer",
                                      final_status %in% 2:5  ~ "non-cancer"),
                            levels = c("non-cancer", "cancer")),
    # Outcome 2: meaningful diagnosis (cancer or specialist non-cancer) vs
    # discharged to GP
    outcome_meaningful = factor(case_when(final_status %in% 1:2 ~ "Meaningful diagnosis",
                                          final_status %in% 3:5 ~ "Discharged to GP"),
                                levels = c("Discharged to GP", "Meaningful diagnosis")),
    site = factor(site, levels = c("KG", "GSTT", "NM", "CW"))   # KG = reference
  )

# Sanity checks and cohort flow
dups <- cohort |> count(site, id) |> filter(n > 1)
if (nrow(dups)) warning(nrow(dups), " duplicated patient IDs within a site")

cohort_flow <- cohort |>
  group_by(site) |>
  summarise(accepted_to_rdc = n(),
            self_discharged = sum(final_status == 6, na.rm = TRUE),
            investigations_ongoing = sum(final_status == 7, na.rm = TRUE),
            status_missing = sum(is.na(final_status)),
            analysed = sum(!is.na(outcome_cancer)), .groups = "drop")
print(cohort_flow)
save_csv(cohort_flow, "cohort_flow")


# 2. SYMPTOMS, COMORBIDITIES, INVESTIGATIONS ==================================

text_fields <- c(
  "symptoms_at_presentation_multiple_symptoms_selection_allowed",
  "co_morbidities_multiple_co_morbidities_selection_allowed",
  paste0("series_", 1:5, "_tests_conducted_at_the_rdc_multiple_test_selection")
)
# CW and KG use differing capitalisation but clean_names() makes them identical
for (s in list(list(nm_acc, "NM"), list(cw_acc, "CW"), list(kg_acc, "KG"))) {
  need_cols(s[[1]], text_fields, s[[2]])
}
text_acc <- bind_rows(
  nm_acc |> select(site, id, all_of(text_fields)),
  cw_acc |> select(site, id, all_of(text_fields)),
  kg_acc |> select(site, id, all_of(text_fields))
) |> mutate(across(all_of(text_fields), as.character))

sx_long <- bind_rows(
  extract_codes(text_acc, text_fields[1], SX_VALID),
  gstt_codes(gstt_acc, "symptoms___", GSTT_SX_MAP)
)
test_long <- bind_rows(
  extract_codes(text_acc, text_fields[-(1:2)], TEST_VALID),
  gstt_codes(gstt_acc, "other_investigations___", GSTT_TEST_MAP)
)
cm_gstt <- gstt_acc |>
  select(site, id, all_of(names(GSTT_COMORB))) |>
  pivot_longer(-c(site, id), names_to = "var", values_to = "present") |>
  filter(present %in% 1) |>
  transmute(site, id, code = unname(GSTT_COMORB[var]))
# GSTT records comorbidities as explicit 0/1: no flags = recorded "none"
cm_gstt <- bind_rows(
  cm_gstt,
  gstt_acc |> distinct(site, id) |> anti_join(cm_gstt, by = c("site", "id")) |>
    mutate(code = "0")
)
cm_long <- bind_rows(extract_codes(text_acc, text_fields[2], CM_VALID), cm_gstt)

# Per-patient counts (NA = not recorded) and wide indicator columns
sx_n   <- count_codes(sx_long,   ignore = "999")          |> rename(symptom_count = n)
cm_n   <- count_codes(cm_long,   ignore = c("0", "999")) |> rename(comorbidity_count = n)
test_n <- count_codes(test_long, ignore = c("0", "999")) |> rename(rdc_test_count = n)

sx_cols   <- paste0("sx_",  c(letters[1:15], "888"))
test_cols <- paste0("tst_", c(letters[1:19], "888"))
sx_wide   <- to_wide(sx_long,   "sx_")  |> ensure_cols(sx_cols)
test_wide <- to_wide(test_long, "tst_") |> ensure_cols(test_cols)

analysis <- cohort |>
  left_join(sx_n,      by = c("site", "id")) |>
  left_join(cm_n,      by = c("site", "id")) |>
  left_join(test_n,    by = c("site", "id")) |>
  left_join(select(sx_wide, site, id, all_of(sx_cols)),     by = c("site", "id")) |>
  left_join(select(test_wide, site, id, all_of(test_cols)), by = c("site", "id")) |>
  mutate(
    symptom_count_cat = cut(symptom_count, c(0, 2, 4, 6, Inf),
                            labels = c("1-2", "3-4", "5-6", "7+")),
    comorbidity_cat = factor(if_else(comorbidity_count >= 2, ">=2", "0-1"),
                             levels = c("0-1", ">=2"))
  )

# Missingness of key fields by site (% not recorded)
missingness <- analysis |>
  group_by(site) |>
  summarise(across(c(age, sex, ethnicity_agg, ps, symptom_count, comorbidity_count,
                     rdc_test_count, n_consultations),
                   ~ round(100 * mean(is.na(.x)), 1)), .groups = "drop")
print(missingness)
save_csv(missingness, "missingness_pct_by_site")


# 3. DESCRIPTIVE ANALYSIS =====================================================

## 3a. Table 1 by site ----------------------------------------------------------
table1 <- bind_rows(analysis, mutate(analysis, site = factor("All"))) |>
  group_by(site) |>
  summarise(
    n = n(),
    age_median = median(age, na.rm = TRUE),
    age_q1 = quantile(age, 0.25, na.rm = TRUE),
    age_q3 = quantile(age, 0.75, na.rm = TRUE),
    pct_age_60plus = 100 * mean(age >= 60, na.rm = TRUE),
    pct_female = 100 * mean(sex == "female", na.rm = TRUE),
    pct_ps_2plus = 100 * mean(ps >= 2, na.rm = TRUE),
    pct_comorbidity_2plus = 100 * mean(comorbidity_count >= 2, na.rm = TRUE),
    symptoms_median = median(symptom_count, na.rm = TRUE),
    tests_median = median(rdc_test_count, na.rm = TRUE),
    consultations_median = median(n_consultations, na.rm = TRUE),
    n_analysed = sum(!is.na(outcome_cancer)),
    n_cancer = sum(outcome_cancer == "cancer", na.rm = TRUE),
    cancer_conversion_pct = 100 * n_cancer / n_analysed,
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 1)))
print(table1)
save_csv(table1, "table1_by_site")

# Ethnicity mix by site
eth_by_site <- analysis |>
  tabyl(ethnicity_agg, site) |> adorn_percentages("col") |> adorn_pct_formatting()
save_csv(eth_by_site, "ethnicity_by_site")

## 3b. Cancer vs non-cancer, and site differences --------------------------------
cat_vars <- c("age_cat", "sex", "ethnicity_agg", "ps_cat", "comorbidity_cat",
              "symptom_count_cat")
assoc_tests <- map_dfr(cat_vars, \(v) {
  d <- analysis |> filter(!is.na(.data[[v]]))
  tibble(variable = v,
         p_vs_cancer = assoc_p(d[[v]], d$outcome_cancer),
         p_vs_site   = assoc_p(d[[v]], d$site))
}) |> mutate(across(starts_with("p_"), ~ signif(.x, 3)))
print(assoc_tests)
save_csv(assoc_tests, "association_tests")

## 3c. Symptom and investigation prevalence by diagnosis (PRR, OR) ----------------
# Denominator = all analysed patients; patients with no symptom/test recorded
# count as "not having" it.
prevalence_by_outcome <- function(df, flag_cols, labels) {
  d <- df |>
    filter(!is.na(outcome_cancer)) |>
    mutate(across(all_of(flag_cols), ~ coalesce(.x, 0L)))
  n_c <- sum(d$outcome_cancer == "cancer")
  n_n <- sum(d$outcome_cancer == "non-cancer")
  map_dfr(flag_cols, \(v) {
    a  <- sum(d[[v]] == 1 & d$outcome_cancer == "cancer")
    b  <- sum(d[[v]] == 1 & d$outcome_cancer == "non-cancer")
    ft <- fisher.test(matrix(c(a, n_c - a, b, n_n - b), nrow = 2, byrow = TRUE))
    tibble(code = str_remove(v, "^(sx|tst)_"),
           n_cancer = a, pct_cancer = 100 * a / n_c,
           n_noncancer = b, pct_noncancer = 100 * b / n_n,
           PRR = (a / n_c) / (b / n_n),
           OR = unname(ft$estimate), ci_low = ft$conf.int[1],
           ci_high = ft$conf.int[2], p = ft$p.value)
  }) |>
    mutate(label = unname(labels[code]), p_adj_BH = p.adjust(p, "BH")) |>
    relocate(label) |>
    mutate(across(where(is.numeric), ~ signif(.x, 3)))
}
sx_prev   <- prevalence_by_outcome(analysis, sx_cols,   SX_LABELS)
test_prev <- prevalence_by_outcome(analysis, test_cols, TEST_LABELS)
save_csv(sx_prev,   "symptom_prevalence_by_diagnosis")
save_csv(test_prev, "test_prevalence_by_diagnosis")

p_sx_or <- sx_prev |>
  ggplot(aes(reorder(label, OR), OR)) +
  geom_point(colour = "#1f78b4", size = 2.5) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.15, colour = "#1f78b4") +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  scale_y_log10() + coord_flip() + theme_bw(base_size = 11) +
  labs(x = NULL, y = "Unadjusted odds ratio, cancer vs non-cancer (log scale)")
save_plot(p_sx_or, "symptom_odds_ratios", 7, 5.5)

## 3d. Symptom, test and comorbidity burden: cancer vs non-cancer -------------------
burden <- analysis |>
  filter(!is.na(outcome_cancer)) |>
  group_by(outcome_cancer) |>
  summarise(across(c(symptom_count, rdc_test_count, comorbidity_count),
                   list(mean = ~ mean(.x, na.rm = TRUE), median = ~ median(.x, na.rm = TRUE),
                        sd = ~ sd(.x, na.rm = TRUE)), .names = "{.col}_{.fn}"),
            .groups = "drop") |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))
burden_p <- map_dfr(c("symptom_count", "rdc_test_count", "comorbidity_count"), \(v) {
  d <- filter(analysis, !is.na(outcome_cancer), !is.na(.data[[v]]))
  tibble(variable = v, wilcoxon_p = signif(wilcox.test(d[[v]] ~ d$outcome_cancer)$p.value, 3))
})
print(burden); print(burden_p)
save_csv(burden, "burden_by_diagnosis"); save_csv(burden_p, "burden_wilcoxon")

## 3e. Pathway timelines -----------------------------------------------------------
timelines <- analysis |>
  mutate(days_referral_to_triage = as.numeric(date_triage - date_referral),
         days_triage_to_end      = as.numeric(date_end - date_triage))

interval_summary <- function(df, var) {
  bind_rows(df, mutate(df, site = factor("All"))) |>
    filter(!is.na(outcome_cancer), !is.na(.data[[var]])) |>
    group_by(site, outcome_cancer) |>
    summarise(n = n(), mean = mean(.data[[var]]), sd = sd(.data[[var]]),
              median = median(.data[[var]]), q1 = quantile(.data[[var]], 0.25),
              q3 = quantile(.data[[var]], 0.75),
              n_negative = sum(.data[[var]] < 0), .groups = "drop") |>
    mutate(interval = var, across(where(is.numeric), ~ round(.x, 1)))
}
timeline_summary <- bind_rows(interval_summary(timelines, "days_referral_to_triage"),
                              interval_summary(timelines, "days_triage_to_end"))
timeline_p <- map_dfr(c("days_referral_to_triage", "days_triage_to_end"), \(v) {
  d <- filter(timelines, !is.na(outcome_cancer), !is.na(.data[[v]]))
  tibble(interval = v, wilcoxon_p_cancer_vs_noncancer =
           signif(wilcox.test(d[[v]] ~ d$outcome_cancer)$p.value, 3))
})
print(timeline_summary); print(timeline_p)
save_csv(timeline_summary, "timeline_summary"); save_csv(timeline_p, "timeline_wilcoxon")


# 4. SYMPTOM PHENOTYPES =======================================================
# Binary phenotypes derived from the harmonised presenting-symptom indicators.
# Patients with no symptoms recorded have NA phenotypes (excluded from models).
#   Constitutional : >= 2 of weight loss, fatigue, malaise, loss of appetite
#   Laboratory     : anaemia OR abnormal laboratory finding
#   Imaging        : abnormal radiology suggesting cancer
#   Pain           : progressive pain
#   Abdominal      : vague abdominal pain OR bloating OR nausea/vomiting

analysis <- analysis |>
  mutate(
    constitutional_phenotype = as.integer((sx_a + sx_b + sx_c + sx_e) >= 2),
    lab_phenotype            = as.integer(sx_n == 1 | sx_l == 1),
    imaging_phenotype        = as.integer(sx_m == 1),
    pain_phenotype           = as.integer(sx_h == 1),
    abdominal_phenotype      = as.integer(sx_g == 1 | sx_f == 1 | sx_d == 1)
  )
pheno_vars <- c("constitutional_phenotype", "lab_phenotype", "imaging_phenotype",
                "pain_phenotype", "abdominal_phenotype")

# Phenotype prevalence overall, by site and by diagnosis
pheno_long <- analysis |>
  pivot_longer(all_of(pheno_vars), names_to = "phenotype", values_to = "present") |>
  filter(!is.na(present))

pheno_by <- function(v) {
  pheno_long |>
    filter(!is.na(.data[[v]])) |>
    group_by(phenotype, level = as.character(.data[[v]])) |>
    summarise(n = n(), n_present = sum(present),
              pct = round(100 * mean(present), 1), .groups = "drop") |>
    mutate(variable = v, .before = 1)
}
pheno_tables <- map_dfr(c("site", "outcome_cancer", "age_cat", "sex", "ethnicity_agg",
                          "comorbidity_cat", "ps_cat", "symptom_count_cat"), pheno_by)
save_csv(pheno_tables, "phenotype_by_demographics")

pheno_overall <- pheno_long |>
  group_by(phenotype) |>
  summarise(n_recorded = n(), n_present = sum(present),
            pct = round(100 * mean(present), 1), .groups = "drop")
print(pheno_overall)

# Phenotype x investigation: % of patients with each phenotype who had each test
pheno_tests <- analysis |>
  select(site, id, all_of(pheno_vars), all_of(test_cols)) |>
  pivot_longer(all_of(pheno_vars), names_to = "phenotype", values_to = "present") |>
  filter(present %in% 1) |>
  pivot_longer(all_of(test_cols), names_to = "test", values_to = "had_test") |>
  group_by(phenotype, test) |>
  summarise(n_patients = n_distinct(paste(site, id)),
            pct_with_test = round(100 * mean(coalesce(had_test, 0L)), 1), .groups = "drop") |>
  mutate(test = unname(TEST_LABELS[str_remove(test, "^tst_")]))
save_csv(pheno_tests, "tests_by_phenotype")


# 5. LOGISTIC REGRESSION ======================================================

analysis <- analysis |>
  mutate(symptom_count_cat = factor(symptom_count_cat, levels = c("1-2", "3-4", "5-6", "7+")))

# 5a. Cancer vs non-cancer. All site models use the SAME complete-case sample so
# that changes in site odds ratios reflect added covariates, not changing n.
model_vars <- c("outcome_cancer", "age_cat", "sex", "site", "symptom_count_cat", pheno_vars)
model_df <- analysis |>
  filter(!is.na(outcome_cancer)) |>
  drop_na(all_of(model_vars))
message("Regression sample: ", nrow(model_df), " of ",
        sum(!is.na(analysis$outcome_cancer)), " analysed patients (complete cases)")
print(count(model_df, site, outcome_cancer))

fit <- \(f, d = model_df) glm(f, data = d, family = binomial)

models <- list(
  A = fit(outcome_cancer ~ site),
  B = fit(outcome_cancer ~ site + age_cat + sex),
  C = fit(outcome_cancer ~ site + age_cat + sex + symptom_count_cat),
  D = fit(outcome_cancer ~ site + age_cat + sex + symptom_count_cat +
            constitutional_phenotype + pain_phenotype + abdominal_phenotype),
  E = fit(outcome_cancer ~ site + age_cat + sex + symptom_count_cat +
            constitutional_phenotype + lab_phenotype + imaging_phenotype +
            pain_phenotype + abdominal_phenotype)
)
# Patient-level models without site
models$F <- fit(outcome_cancer ~ age_cat + sex + symptom_count_cat + sx_a + sx_m +
                  sx_l + sx_h + sx_c + sx_n)
models$G <- fit(outcome_cancer ~ age_cat + sex + symptom_count_cat + constitutional_phenotype +
                  lab_phenotype + imaging_phenotype + pain_phenotype + abdominal_phenotype)

or_all <- imap_dfr(models, \(m, nm) mutate(or_table(m), model = nm, .before = 1))
save_csv(or_all, "regression_cancer_models_A_to_G")
print(or_table(models$G))

save_plot(forest_plot(or_table(models$G)), "forest_cancer_modelG", 7, 4.5)

# 5b. Site odds ratios across Models A-E (case-mix attenuation); ref = KG
model_names <- c(A = "Site", B = "+ Age/Sex", C = "+ Symptom\nburden",
                 D = "+ Symptom\nphenotypes", E = "+ Investigation\nphenotypes")
site_or <- imap_dfr(models[c("A", "B", "C", "D", "E")], \(m, nm) {
  or_table(m) |> filter(str_starts(term, "site")) |>
    mutate(model = factor(model_names[[nm]], levels = unname(model_names)),
           site_label = SITE_LABELS[str_remove(term, "^site")])
})
save_csv(site_or, "site_odds_ratios_by_model")

p_site <- ggplot(site_or, aes(model, OR, colour = site_label, group = site_label)) +
  geom_line(linewidth = 1.2) + geom_point(size = 3.5) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.08) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey40") +
  scale_y_log10() + theme_bw(base_size = 10) +
  theme(legend.position = "top", panel.grid.minor = element_blank()) +
  labs(x = NULL, y = "Odds ratio of cancer diagnosis", colour = "(ref = Site 4)")
save_plot(p_site, "site_attenuation", 7, 4.5)

# 5c. Meaningful diagnosis vs discharged to GP (same covariates as Model G)
meaningful_df <- analysis |>
  filter(!is.na(outcome_meaningful)) |>
  drop_na(age_cat, sex, symptom_count_cat, all_of(pheno_vars))
model_H <- glm(outcome_meaningful ~ age_cat + sex + symptom_count_cat +
                 constitutional_phenotype + lab_phenotype + imaging_phenotype +
                 pain_phenotype + abdominal_phenotype,
               data = meaningful_df, family = binomial)
save_csv(or_table(model_H), "regression_meaningful_diagnosis_modelH")
print(or_table(model_H))
save_plot(forest_plot(or_table(model_H)), "forest_meaningful_modelH", 7, 4.5)


# 6. RISK PREDICTION ==========================================================
# Clinical model: age, sex and the five phenotypes (no site, no symptom count).
# NOTE: AUC and calibration below are apparent (in-sample) performance only.
# Use cross-validation or an external site for validation before any claims.

clin_df <- model_df
model_clin <- glm(outcome_cancer ~ age_cat + sex + constitutional_phenotype +
                    lab_phenotype + imaging_phenotype + pain_phenotype +
                    abdominal_phenotype, data = clin_df, family = binomial)

clin_df <- clin_df |>
  mutate(predicted_risk = predict(model_clin, type = "response") * 100,
         cancer_binary = as.integer(outcome_cancer == "cancer"))

roc_obj <- roc(clin_df$cancer_binary, clin_df$predicted_risk, quiet = TRUE)
message(sprintf("Apparent AUC = %.3f (95%% CI %.3f-%.3f)",
                auc(roc_obj), ci.auc(roc_obj)[1], ci.auc(roc_obj)[3]))
save_plot(ggroc(roc_obj, colour = "#1f78b4", linewidth = 1) +
            geom_abline(intercept = 1, slope = 1, linetype = "dashed", colour = "grey50") +
            theme_minimal() + labs(title = sprintf("ROC curve (apparent AUC %.2f)", auc(roc_obj))),
          "roc_curve", 5, 5)

## 6a. Calibration by decile of predicted risk
calibration <- clin_df |>
  mutate(decile = ntile(predicted_risk, 10)) |>
  group_by(decile) |>
  summarise(n = n(), predicted = mean(predicted_risk),
            observed = 100 * mean(cancer_binary), .groups = "drop")
save_csv(calibration |> mutate(across(where(is.numeric), ~ round(.x, 2))), "calibration_deciles")
save_plot(
  ggplot(calibration, aes(predicted, observed)) +
    geom_abline(linetype = "dashed", colour = "grey50") +
    geom_point(size = 3, colour = "#1f78b4") + geom_line(colour = "#1f78b4") +
    theme_minimal() + labs(x = "Mean predicted risk (%)", y = "Observed cancer rate (%)"),
  "calibration_plot", 5, 5)

## 6b. Observed vs predicted risk by demographic group x phenotype
# Phenotype group is hierarchical: the first match in the order below is used.
pred_df <- clin_df |>
  mutate(
    demographic_group = str_c(str_to_title(as.character(sex)), " ", as.character(age_cat)),
    phenotype_group = case_when(
      imaging_phenotype == 1        ~ "Imaging abnormality",
      lab_phenotype == 1            ~ "Lab abnormality",
      pain_phenotype == 1           ~ "Pain phenotype",
      abdominal_phenotype == 1      ~ "Abdominal phenotype",
      constitutional_phenotype == 1 ~ "Constitutional phenotype",
      TRUE                          ~ "Other"
    )
  )

risk_summary <- pred_df |>
  group_by(demographic_group, phenotype_group) |>
  summarise(n = n(), cancers = sum(cancer_binary),
            observed_risk = round(100 * mean(cancer_binary), 1),
            predicted_risk = round(mean(predicted_risk), 1), .groups = "drop") |>
  arrange(desc(observed_risk))
save_csv(risk_summary, "risk_by_subgroup")

heatmap_plot <- function(d, fill_var, legend) {
  d <- d |>
    filter(phenotype_group != "Other") |>
    mutate(value = if_else(n >= MIN_CELL, .data[[fill_var]], NA_real_))
  ggplot(d, aes(demographic_group, phenotype_group, fill = value)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = round(value, 1),
                  colour = value > 0.6 * max(value, na.rm = TRUE)), size = 4) +
    scale_fill_gradient(low = "white", high = "darkred", na.value = "grey90") +
    scale_colour_manual(values = c("black", "white"), guide = "none") +
    labs(x = NULL, y = NULL, fill = legend,
         caption = paste0("Grey = fewer than ", MIN_CELL, " patients")) +
    theme_minimal()
}
save_plot(heatmap_plot(risk_summary, "observed_risk",  "Observed cancer risk (%)"),
          "heatmap_observed_risk", 7, 4.5)
save_plot(heatmap_plot(risk_summary, "predicted_risk", "Predicted cancer risk (%)"),
          "heatmap_predicted_risk", 7, 4.5)


# Reproducibility ------------------------------------------------------------------
writeLines(capture.output(sessionInfo()), file.path(OUT_DIR, "sessionInfo.txt"))
message("Done. Outputs written to ./", OUT_DIR, "/")
