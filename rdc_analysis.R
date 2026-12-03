# RDC multi-site retrospective analysis
# Patients referred to Rapid Diagnostic Centres (RDCs) with non-site-specific
# symptoms at four sites: GSTT, North Middlesex (NM), Chelsea & Westminster (CW)
# and Kingston (KG).
#
# Sections: 0 code dictionaries | 1 data and cohorts | 2 clean the site tables (ethnicity,
# symptoms, comorbidities, RDC tests) | 3 combine sites | 4 descriptives and site comparison |
# 5 symptom phenotypes | 6 regression | 7 risk prediction
#
# DATA ARE NOT INCLUDED. Set DATA_DIR below. Run top to bottom in one session.

library(dplyr)
library(tibble)
library(janitor)
library(readxl)
library(readr)
library(tidyr)
library(stringr)
library(tidyverse)
library(ggplot2)
library(broom)
library(pROC)

# Folder holding the site extracts (not included in this repository)
DATA_DIR <- "path/to/data"


#=============================================================================
# 0. CODE DICTIONARIES
# The sites record symptoms, comorbidities and tests as letter codes ('a = unexplained
# weight loss', 'e = malaise', ...). The leading code is matched to the labels used
# throughout this script (symptom__1, comorbidity__1, test__1 ...). 888 = other, 999 = unknown.
#=============================================================================

#symptoms: recorded code -> label used in this script
SX_CODES <- c(a = "symptom__1", b = "symptom__2", c = "symptom__3", d = "symptom__4",
              e = "symptom__5", f = "symptom__6", g = "symptom__7", h = "symptom__8",
              i = "symptom__9", j = "symptom__10", k = "symptom__11", l = "symptom__12",
              m = "symptom__13", n = "symptom__14", o = "symptom__15",
              "888" = "symptom__888", "999" = "symptom__999")

SX_LABELS <- c(
  symptom__1 = "Unexplained weight loss", symptom__2 = "Loss of appetite",
  symptom__3 = "Fatigue", symptom__4 = "Nausea and vomiting", symptom__5 = "Malaise",
  symptom__6 = "Bloating", symptom__7 = "Vague abdominal pain",
  symptom__8 = "Progressive pain", symptom__9 = "GP gut feeling",
  symptom__10 = "Unexplained breathlessness", symptom__11 = "Unexplained thromboembolism",
  symptom__12 = "Abnormal laboratory finding",
  symptom__13 = "Abnormal radiology suggesting cancer", symptom__14 = "Anaemia",
  symptom__15 = "Jaundice", symptom__888 = "Other", symptom__999 = "Unknown")

#comorbidities
CM_CODES <- c("0" = "comorbidity__0", a = "comorbidity__1", b = "comorbidity__2",
              c = "comorbidity__3", d = "comorbidity__4", e = "comorbidity__5",
              f = "comorbidity__6", g = "comorbidity__7", h = "comorbidity__8",
              i = "comorbidity__9", j = "comorbidity__10", k = "comorbidity__11",
              l = "comorbidity__12", "888" = "comorbidity__888", "999" = "comorbidity__999")

CM_LABELS <- c(
  comorbidity__0 = "No comorbidity", comorbidity__1 = "Hypertension",
  comorbidity__2 = "Cardiovascular disease", comorbidity__3 = "Diabetes",
  comorbidity__4 = "Cerebrovascular disease", comorbidity__5 = "COPD / chronic respiratory illness",
  comorbidity__6 = "Arthritis / musculoskeletal disease",
  comorbidity__7 = "Longstanding physical disability", comorbidity__8 = "Previous cancer",
  comorbidity__9 = "Long-standing mental illness", comorbidity__10 = "Cognitive impairment",
  comorbidity__11 = "Depression", comorbidity__12 = "Obesity",
  comorbidity__888 = "Other", comorbidity__999 = "Not known")

#tests conducted at the RDC (999 = unknown is left out)
TEST_CODES <- c("0" = "test__0", a = "test__1", b = "test__2", c = "test__3", d = "test__4",
                e = "test__5", f = "test__6", g = "test__7", h = "test__8", i = "test__9",
                j = "test__10", k = "test__11", l = "test__12", m = "test__13", n = "test__14",
                o = "test__15", p = "test__16", q = "test__17", r = "test__18", s = "test__19",
                "888" = "test__888")

TEST_LABELS <- c(
  test__0 = "None", test__1 = "Referred straight to MDT", test__2 = "Chest X-ray",
  test__3 = "Urine dipstick", test__4 = "FIT", test__5 = "FBC", test__6 = "Other blood tests",
  test__7 = "CT chest", test__8 = "CT abdomen", test__9 = "CT pelvis",
  test__10 = "CT full body", test__11 = "CT colon", test__12 = "PET-CT",
  test__13 = "Ultrasound", test__14 = "Endoscopy", test__15 = "Colonoscopy",
  test__16 = "Biopsy", test__17 = "ECG", test__18 = "CT CAP", test__19 = "MRI",
  test__888 = "Other")


#=============================================================================
# 1. DATA AND COHORTS
# Loads the four site extracts. At each site the *_filter table holds the patients accepted
# into the RDC after triage (northmid_filter, chelwest_filter, gstt_filter, Kingston_filtered);
# all later steps start from these tables.
# Final diagnosis status is coded 1-7 at every site:
#   1 cancer | 2 non-cancer dx, referred to secondary care | 3 non-cancer dx, back to GP
#   4 no dx, back to GP | 5 watchful waiting | 6 self-discharged | 7 investigations ongoing
# Cancer = 1; non-cancer = 2-5 (6 and 7 are excluded in section 3).
#=============================================================================

#files
FILES <- list(
  gstt = file.path(DATA_DIR, "GSTT_provider_code=1.xlsx"),
  nm   = file.path(DATA_DIR, "North_Middlesex_missing_clinical_data.csv"),
  cw   = file.path(DATA_DIR, "ChelWest_deidentified.xlsx"),
  kg   = file.path(DATA_DIR, "Kingston_pseudonymised.xlsx")
)

# Plots use anonymised site labels; KG is the reference site in all models
SITE_LABELS <- c(GSTT = "Site 1", NM = "Site 2", CW = "Site 3", KG = "Site 4")

#northmid: load and tidy the raw extract
north_mid <- read_csv(FILES$nm) %>%
  rename("Research ID" = "Research ID...1") %>%
  rename('Final Diagnosis status' = "Date of test (DD/MM/YYYY)...30") %>%
  select(-"Research ID...3") %>%
  mutate(
    Gender = case_when(
      Gender == 'male' ~ 'Male',
      Gender == 'Male' ~ 'Male',
      Gender == 'female' ~ 'Female',
      Gender == 'Female' ~ 'Female'
    )
  ) %>%
  filter(row_number() != 1163)   # record without an NHS number, excluded

# Two records with a miscoded final diagnosis status, corrected manually
north_mid[1085, "Final Diagnosis status"] <- "3 = Patient diagnosed with non-cancer condition and returned to GP with further action suggested"
north_mid[309, "Final Diagnosis status"] <- "2 = Patient diagnosed with non-cancer condition and referred to secondary care-led specialist services"

#age is stored as text; extract a numeric age
north_mid$AGE_clean <- as.numeric(stringr::str_extract(north_mid$age, "\\d+"))

#northmid_filter: patients accepted into the RDC, with cleaned column names
#(research_id, gender, age_clean, final_diagnosis_status ...), used in the rest of the script
northmid_filter <- north_mid %>%
  filter(`Result of referral` == '1 = accepted to RDC') %>%
  clean_names()

#chelwest: patients accepted into the RDC after triage
chelwest <- read_excel(FILES$cw, skip = 1)

chelwest_filter <- chelwest %>%
  filter(`Result of Referral` == 1)

#GSTT: provider code 1, then those accepted into the RDC after triage
gstt <- read_excel(FILES$gstt) %>% 
  filter(provider_code==1) 

gstt_filter<-gstt %>% 
  filter(triage1_outcome == 1)

#Kingston: patients accepted into the RDC after triage
Kingston<-read_excel(FILES$kg) %>%
  filter(!is.na(`Pseudo ID`))

Kingston_filtered<-Kingston %>%
  filter(`Result of referral`=="1 = accepted to RDC")


#=============================================================================
# 2. CLEAN THE SITE TABLES
# Works on each site's accepted patients (section 1) and produces, per site:
#   ethnic_group (cleaned ethnicity label, added to the *_filter tables),
#   combined_symptoms_X (all symptoms and the symptom count, one row per patient),
#   X_comorbidity_count (number of comorbidities, one row per patient),
# and across sites df_RDCtests / RDCtest_counts (RDC tests). The multi-select fields are split
# and relabelled with the dictionaries above.
#=============================================================================

##Ethnicity
# ethnic_group is added to each site's filter table. The sites record ethnicity differently
# (free text at NM and KG, letter codes at CW, numeric codes at GSTT), so each is cleaned
# separately; the broad groups (White, Black, Asian, Mixed, Other) are made in section 3.

#NorthMid: lower-case and tidy the labels
northmid_filter$ethnicity<-str_to_lower(northmid_filter$ethnicity)
northmid_filter<-northmid_filter %>%
  mutate(ethnic_group = case_when(
    str_detect(ethnicity,"(?i)white british")~'White British',
    str_detect(ethnicity,"(?i)white irish")~'White Irish',
    str_detect(ethnicity,"(?i)(turkish|turkey)")~'Turkish',
    str_detect(ethnicity, "(?i)(cyprus|kosovan|serbia|albanian|poland|polish|greek|greece|italian|any other white background|other white european|an other white background|other white background)")~ 'any other white background',
    str_detect(ethnicity,"(?i)indian")~'Indian',
    str_detect(ethnicity,"(?i)bangladeshi")~'Bangladeshi',
    str_detect(ethnicity,"(?i)Pakistani")~'Pakistani',
    str_detect(ethnicity,"(?i)chinese")~'Chinese',
    str_detect(ethnicity, "(?i)(azerbaijan|any other asian background|other asian)")~'other asian background',
    str_detect(ethnicity, "(?i)white and black african")~' White and Black African',
    str_detect(ethnicity, "(?i)black african")~'Black African',
    str_detect(ethnicity, "(?i)white and black caribbean")~' White and Black Caribbean',
    str_detect(ethnicity, "(?i)black carribean")~'Black Carribean',
    str_detect(ethnicity, "(?i)(somali|any other black)")~'Any other Black',
    str_detect(ethnicity, "(?i)(mixed|any other mixed)")~'any other mixed background',
    str_detect(ethnicity, "(?i)any other ethnic")~ 'any other ethnic group',
    TRUE~ ethnicity))

#Kingston
Kingston_filtered<-Kingston_filtered%>%
  mutate(ethnic_group = case_when(
    str_detect(Ethnic_Category_Description,"(?i)white british")~'White British',
    str_detect(Ethnic_Category_Description,"(?i)white irish")~'White Irish',
    str_detect(Ethnic_Category_Description,"(?i)(turkish|turkey)")~'Turkish',
    str_detect(Ethnic_Category_Description, "(?i)(cyprus|kosovan|serbia|albanian|poland|polish|greek|greece|italian|any other white background|other white european|an other white background|other white background)")~ 'any other white background',
    str_detect(Ethnic_Category_Description,"(?i)indian")~'Indian',
    str_detect(Ethnic_Category_Description,"(?i)bangladeshi")~'Bangladeshi',
    str_detect(Ethnic_Category_Description,"(?i)Pakistani")~'Pakistani',
    str_detect(Ethnic_Category_Description,"(?i)chinese")~'Chinese',
    str_detect(Ethnic_Category_Description, "(?i)(azerbaijan|any other asian background|other asian)")~'other asian background',
    str_detect(Ethnic_Category_Description, "(?i)white and black african")~' White and Black African',
    str_detect(Ethnic_Category_Description, "(?i)black african")~'Black African',
    str_detect(Ethnic_Category_Description, "(?i)white and black caribbean")~' White and Black Caribbean',
    str_detect(Ethnic_Category_Description, "(?i)black carribean")~'Black Carribean',
    str_detect(Ethnic_Category_Description, "(?i)(somali|any other black)")~'Any other Black',
    str_detect(Ethnic_Category_Description, "(?i)(mixed|any other mixed)")~'any other mixed background',
    str_detect(Ethnic_Category_Description, "(?i)any other ethnic")~ 'any other ethnic group',
    TRUE~ Ethnic_Category_Description))

#Chelwest (labels are used as recorded; the single-letter codes are not defined in the extract)
chelwest_filter$ethnic_group<-chelwest_filter$Ethnicity

#GSTT: numeric codes -> labels; 'any other ethnic group' is replaced by the free-text entry
gstt_filter$ethnic_group <- factor(
  gstt_filter$ethnicity,
  levels = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18),
  labels = c(
    "White English/Welsch/Scottish", "White irish", "White Gypsy", "Any other white",
    "White & Black carribean", "White & black African", "White & Asian", "other mixed",
    "Indian", "Pakistani", "Bangladeshi", "Chinese", "Any other asian",
    "Black African", "Black Carribean", "Any other Black", "Arab", "Any other ethnic group"
  )
)

gstt_filter$ethnic_group <- ifelse(
  gstt_filter$ethnic_group == "Any other ethnic group",
  gstt_filter$ethnic_other,
  as.character(gstt_filter$ethnic_group)
)


##Symptoms
# For each site, X_symptom has one row per patient x recorded symptom (the multi-select field
# is split on ';' and relabelled through SX_CODES). Patients whose only entry is missing or
# 'unknown' are listed in X_na_symptom and dropped. combined_symptoms_X then has one row per
# patient: all symptoms as a single string (Combined_Symptoms) and their number (Symptom_Count).

#NorthMid
NM_symptom <- northmid_filter %>%
  separate("symptoms_at_presentation_multiple_symptoms_selection_allowed",
           into = paste0("symptom_", 1:17),
           sep = ";",
           fill = "right") %>%
  mutate(across(starts_with("symptom_"), ~ str_to_lower(str_trim(.)))) %>%
  pivot_longer(
    cols = symptom_1:symptom_17,
    names_to = "symptoms",
    values_to = "symptom_category") %>%
  mutate(symptoms = unname(SX_CODES[str_extract(symptom_category, "^[a-z0-9]+")]))

#patients with no symptoms recorded
NM_na_symptom<-NM_symptom %>%
  group_by(research_id) %>% 
  summarise(na= all(is.na(symptoms)|symptoms=="symptom__999")) %>% 
  filter(na) 

#symptoms per patient
combined_symptoms_NM <- NM_symptom %>%
  filter(!research_id%in%NM_na_symptom$research_id) |> 
  filter(!is.na(symptoms)) %>% 
  group_by(research_id) %>%
  summarise(Combined_Symptoms = str_c(symptoms, collapse = "; ")) %>%
  ungroup() %>%
  mutate(Symptom_Count = str_count(Combined_Symptoms, "; ") + 1)

#Chelwest
CW_symptom <- chelwest_filter %>%
  separate(`Symptoms at presentation (multiple symptoms selection allowed)`,
           into = paste0("symptom_", 1:17),
           sep = ";",
           fill = "right") %>%
  mutate(across(starts_with("symptom_"), ~ str_to_lower(str_trim(.)))) %>%
  pivot_longer(
    cols = symptom_1:symptom_17,
    names_to = "symptoms",
    values_to = "symptom_category") %>%
  mutate(symptoms = unname(SX_CODES[str_extract(symptom_category, "^[a-z0-9]+")]))

#patients with no symptoms recorded
CW_na_symptom<-CW_symptom %>%
  group_by(`Trial Id`) %>% 
  summarise(na= all(is.na(symptoms)|symptoms=="symptom__999")) %>% 
  filter(na) 

#symptoms per patient
combined_symptoms_CW <- CW_symptom %>%
  filter(!`Trial Id`%in%CW_na_symptom$`Trial Id`) |> 
  filter(!is.na(symptoms)) %>% 
  group_by(`Trial Id`) %>%
  summarise(Combined_Symptoms = str_c(symptoms, collapse = "; ")) %>%
  ungroup() %>%
  mutate(Symptom_Count = str_count(Combined_Symptoms, "; ") + 1)

#GSTT (symptoms are already in separate 0/1 columns)
GSTT_symptom <- gstt_filter %>%
  pivot_longer(
    cols = symptoms___1:symptoms___999,
    names_to = "symptoms",
    values_to = "present"
  )

combined_symptoms_GSTT <- GSTT_symptom %>%
  filter(present==1) %>%  
  group_by(record_id) %>%
  summarise(Combined_Symptoms = str_c(symptoms, collapse = "; ")) %>%
  ungroup() %>%
  mutate(Symptom_Count = str_count(Combined_Symptoms, "; ") + 1) |> 
  rename_with(~str_replace(.,"symptoms___", "symptom_"), starts_with("symptoms___"))


#Kingston
KG_symptom <- Kingston_filtered %>%
  separate("Symptoms at presentation\r\n(multiple symptoms selection allowed)",
           into = paste0("symptom_", 1:17),
           sep = ";",
           fill = "right") %>%
  mutate(across(starts_with("symptom_"), ~ str_to_lower(str_trim(.)))) %>%
  pivot_longer(
    cols = symptom_1:symptom_17,
    names_to = "symptoms",
    values_to = "symptom_category") %>%
  mutate(symptoms = unname(SX_CODES[str_extract(symptom_category, "^[a-z0-9]+")]))

#patients with no symptoms recorded
KG_na_symptom<-KG_symptom %>%
  group_by(`Pseudo ID`) %>% 
  summarise(na= all(is.na(symptoms)|symptoms=="symptom__999")) %>% 
  filter(na) 

#symptoms per patient
combined_symptoms_KG <- KG_symptom %>%
  filter(!`Pseudo ID`%in%KG_na_symptom$`Pseudo ID`) |> 
  filter(!is.na(symptoms)) %>% 
  group_by(`Pseudo ID`) %>%
  summarise(Combined_Symptoms = str_c(symptoms, collapse = "; ")) %>%
  ungroup() %>%
  mutate(Symptom_Count = str_count(Combined_Symptoms, "; ") + 1)


##Comorbidities
# Same approach: X_comorbidity has one row per patient x comorbidity (relabelled through
# CM_CODES) and X_comorbidity_count has one row per patient with the number of distinct
# comorbidities.

#NorthMid
NM_comorbidity <- northmid_filter %>%
  separate(co_morbidities_multiple_co_morbidities_selection_allowed,
           into = paste0("comorbidity_", 1:15),
           sep = ";",
           fill = "right") %>%
  mutate(across(starts_with("comorbidity_"), ~ str_to_lower(str_trim(.)))) %>%
  pivot_longer(
    cols = comorbidity_1:comorbidity_15,
    names_to = "comorbidities",
    values_to = "comorbidity_category") %>%
  mutate(comorbidities = unname(CM_CODES[str_extract(comorbidity_category, "^[a-z0-9]+")]))

#number of comorbidities per patient (excluding 'no comorbidity' and 'not known')
NM_comorbidity_count <- NM_comorbidity %>%
  filter(!is.na(comorbidities)) %>%
  group_by(research_id) %>%
  summarise(comorbidity_count = n_distinct(comorbidities[!comorbidities %in% c("comorbidity__0", "comorbidity__999")]),
            .groups = "drop")

#Chelwest
CW_comorbidity <- chelwest_filter %>%
  separate(`Co-morbidities (multiple Co-morbidities selection allowed)`,
           into = paste0("comorbidity_", 1:15),
           sep = ";",
           fill = "right") %>%
  mutate(across(starts_with("comorbidity_"), ~ str_to_lower(str_trim(.)))) %>%
  pivot_longer(
    cols = comorbidity_1:comorbidity_15,
    names_to = "comorbidities",
    values_to = "comorbidity_category") %>%
  mutate(comorbidities = unname(CM_CODES[str_extract(comorbidity_category, "^[a-z0-9]+")]))

#number of comorbidities per patient (excluding 'no comorbidity' and 'not known')
CW_comorbidity_count <- CW_comorbidity %>%
  filter(!is.na(comorbidities)) %>%
  group_by(`Trial Id`) %>%
  summarise(comorbidity_count = n_distinct(comorbidities[!comorbidities %in% c("comorbidity__0", "comorbidity__999")]),
            .groups = "drop")

#Kingston
KG_comorbidity <- Kingston_filtered %>%
  separate("Co-morbidities\r\n(multiple Co-morbidities selection allowed)",
           into = paste0("comorbidity_", 1:15),
           sep = ";",
           fill = "right") %>%
  mutate(across(starts_with("comorbidity_"), ~ str_to_lower(str_trim(.)))) %>%
  pivot_longer(
    cols = comorbidity_1:comorbidity_15,
    names_to = "comorbidities",
    values_to = "comorbidity_category") %>%
  mutate(comorbidities = unname(CM_CODES[str_extract(comorbidity_category, "^[a-z0-9]+")]))

#number of comorbidities per patient (excluding 'no comorbidity' and 'not known')
KG_comorbidity_count <- KG_comorbidity %>%
  filter(!is.na(comorbidities)) %>%
  group_by(`Pseudo ID`) %>%
  summarise(comorbidity_count = n_distinct(comorbidities[!comorbidities %in% c("comorbidity__0", "comorbidity__999")]),
            .groups = "drop")

#GSTT (comorbidities are already in separate 0/1 columns)
GSTT_comorbidity <- gstt_filter %>%
  pivot_longer(
    cols = c(
      'hypertension',
      'copd',
      'cardiovascular',
      'diabetes',
      'cancer',
      'physical_disability',
      'cerebrovascular',
      'arthritis',
      'obesity',
      'cognitive_impairment',
      'despression',
      'mental_illness'
    ),
    names_to = "comorbidities",
    values_to = "present"
  )

GSTT_comorbidity_count <- GSTT_comorbidity %>%
  select(record_id, comorbidities, present) %>%
  group_by(record_id) %>%
  summarise(comorbidity_count = sum(present == 1, na.rm = TRUE), .groups = "drop")   # none = 0

##RDC tests
# Tests are recorded in up to five 'series' columns per patient, each holding several tests.
# df_NM, df_CW and df_KG keep only patient id, site and those five columns, so the three
# sites share one layout (id converted to character so the tables can be bound).

df_NM<- northmid_filter |> rename(
  series_1_tests= series_1_tests_conducted_at_the_rdc_multiple_test_selection,
  series_2_tests= series_2_tests_conducted_at_the_rdc_multiple_test_selection,
  series_3_tests=  series_3_tests_conducted_at_the_rdc_multiple_test_selection,
  series_4_tests = series_4_tests_conducted_at_the_rdc_multiple_test_selection,
  series_5_tests = series_5_tests_conducted_at_the_rdc_multiple_test_selection) |> 
  transmute(research_id= as.character(research_id), site = "NM",
         series_1_tests,
         series_2_tests,
         series_3_tests,
         series_4_tests,
         series_5_tests)

df_CW<- chelwest_filter |> transmute(
  research_id= as.character(`Trial Id`),
  series_1_tests= `Series 1: Tests Conducted at the RDC (multiple test selection)`,
  series_2_tests= `Series 2: Tests Conducted at the RDC (multiple test selection)`,
  series_3_tests=  `Series 3: Tests Conducted at the RDC (multiple test selection)`,
  series_4_tests =  `Series 4: Tests Conducted at the RDC (multiple test selection)`,
  series_5_tests = `Series 5: Tests Conducted at the RDC (multiple test selection)`) |> mutate(site = "CW") |> 
  select(research_id, site, 
         series_1_tests,
         series_2_tests,
         series_3_tests,
         series_4_tests,
         series_5_tests)

df_KG<- Kingston_filtered |> transmute(
  research_id=as.character(`Pseudo ID`),
  series_1_tests= `Series 1: Tests conducted at the RDC (multiple test selection)`,
  series_2_tests= `Series 2: Tests conducted at the RDC (multiple test selection)`,
  series_3_tests=  `Series 3: Tests conducted at the RDC (multiple test selection)`,
  series_4_tests =  `Series 4: Tests conducted at the RDC (multiple test selection)`,
  series_5_tests = `Series 5: Tests conducted at the RDC (multiple test selection)`) |> 
  mutate(site = "KG") |> 
  select(research_id, site, 
         series_1_tests,
         series_2_tests,
         series_3_tests,
         series_4_tests,
         series_5_tests)

# df1: NM, CW and KG stacked, then reshaped to one row per patient x test
# (series columns -> long, several tests split on ';', letter code -> test__N via TEST_CODES)
df1 <- bind_rows(df_NM, df_CW, df_KG) %>%
  pivot_longer(
    cols = c(series_1_tests, series_2_tests, series_3_tests, series_4_tests, series_5_tests),
    names_to = "tests",
    values_to = "test_category") %>%
  filter(!is.na(test_category)) %>%
  filter(!str_detect(test_category, "#N/A")) %>%
  separate_rows(test_category, sep = ";") %>%
  mutate(RDCtest_category = unname(TEST_CODES[str_extract(str_to_lower(str_trim(test_category)), "^[a-z0-9]+")])) %>%
  filter(!is.na(RDCtest_category)) %>%
  select(research_id, site, RDCtest_category)

#GSTT (tests are already in separate 0/1 columns; code 999 is treated as 'other')
df_GSTT<-gstt_filter |> 
  rename(research_id= record_id) |> 
  mutate(research_id= as.character(research_id), site = "GSTT") |> 
  select(other_investigations___0:other_investigations___999,
         research_id, site)

# df2: GSTT tests (one 0/1 column per test) reshaped to the same patient x test layout as df1;
# only tests marked present are kept, and 'unknown' (999) is merged into 'other' (888)
df2<-df_GSTT |> 
  pivot_longer( 
    cols=c(other_investigations___0:other_investigations___999),
    names_to = "tests",
    values_to = "present"
  ) |> 
  filter(present==1) |> 
  mutate(RDCtest_category = str_replace(tests, "other_investigations___", "test__"),
         RDCtest_category = recode(RDCtest_category, test__999 = "test__888")) |> 
  select(research_id, site, RDCtest_category)

# df_RDCtests: all four sites, one row per patient x test
df_RDCtests<-bind_rows(df1, df2)|> 
  rename(id = 'research_id') 

#number of tests per patient (excluding 'none')
RDCtest_counts <- df_RDCtests %>%
  filter(RDCtest_category != "test__0") %>%
  group_by(id, site) %>%
  summarise(RDCtest_count = n_distinct(RDCtest_category), .groups = "drop")

#percentage of patients having each test
df_RDCtests %>%
  distinct(id, site, RDCtest_category) %>%
  count(RDCtest_category) %>%
  mutate(test = TEST_LABELS[RDCtest_category],
         percent = round(100 * n / n_distinct(df_RDCtests$id), 1)) %>%
  arrange(desc(n))

#=============================================================================
# 3. COMBINE SITES
# Builds one patient-level table with the same columns for every site:
#   id, site, age group, sex, ethnic group, symptoms and symptom count, number of comorbidities,
#   number of RDC tests, diagnosis (cancer vs non-cancer) and 'outcome' (meaningful diagnosis =
#   cancer or a non-cancer diagnosis referred on, vs discharged to GP).
#=============================================================================

# Diagnosis group and outcome for each patient, from the final diagnosis status.
# The sites store the status differently (text for NM/KG, numbers for CW/GSTT), so the
# leading digit is used. Codes 6 (self-discharged) and 7 (ongoing) are dropped.
define_cohort <- function(df, status_col) {
  df %>%
    mutate(dx_code = as.numeric(str_extract(as.character(.data[[status_col]]), "^\\d"))) %>%
    filter(dx_code %in% 1:5) %>%
    mutate(diagnosis_label = if_else(dx_code == 1, "cancer", "non-cancer"),
           outcome = if_else(dx_code %in% 1:2, "Meaningful diagnosis", "Discharged to GP"))
}

# One block per site (the sites use different column names). Each block: sets the diagnosis,
# makes the age group (<60 / >=60) and sex label, adds the site's symptom and comorbidity
# tables from section 2, creates a common patient id and site, and keeps the shared columns.
combined_NM <- define_cohort(northmid_filter, "final_diagnosis_status") %>%
  mutate(age_cat = case_when(age_clean < 60 ~ "< 60",
                             age_clean >= 60 ~ ">= 60") %>% as.factor(.),
         Gender = factor(gender, levels = c("Male", "Female"), labels = c("=male", "=female")),
         id = as.character(research_id), site = "NM") %>%
  left_join(combined_symptoms_NM, by = "research_id") %>%
  left_join(NM_comorbidity_count, by = "research_id") %>%
  select(id, site, age_cat, Gender, ethnic_group, Combined_Symptoms, Symptom_Count,
         comorbidity_count, diagnosis_label, outcome)

combined_CW <- define_cohort(chelwest_filter, "Final Diagnosis Status") %>%
  mutate(age_cat = case_when(Age < 60 ~ "< 60",
                             Age >= 60 ~ ">= 60") %>% as.factor(.),
         Gender = factor(Gender, levels = c(1, 2), labels = c("=male", "=female")),
         id = as.character(`Trial Id`), site = "CW") %>%
  left_join(combined_symptoms_CW, by = "Trial Id") %>%
  left_join(CW_comorbidity_count, by = "Trial Id") %>%
  select(id, site, age_cat, Gender, ethnic_group, Combined_Symptoms, Symptom_Count,
         comorbidity_count, diagnosis_label, outcome)

combined_gstt <- define_cohort(gstt_filter, "primary_dx_2") %>%
  mutate(age_cat = case_when(referral_age < 60 ~ "< 60",
                             referral_age >= 60 ~ ">= 60") %>% as.factor(.),
         Gender = factor(sex, levels = c(1, 2), labels = c("=male", "=female")),
         id = as.character(record_id), site = "GSTT") %>%
  left_join(combined_symptoms_GSTT, by = "record_id") %>%
  left_join(GSTT_comorbidity_count, by = "record_id") %>%
  select(id, site, age_cat, Gender, ethnic_group, Combined_Symptoms, Symptom_Count,
         comorbidity_count, diagnosis_label, outcome)

combined_KG <- define_cohort(Kingston_filtered, "Final Diagnosis status") %>%
  mutate(age_cat = case_when(`Age at Referral` < 60 ~ "< 60",
                             `Age at Referral` >= 60 ~ ">= 60") %>% as.factor(.),
         Gender = factor(Sex_Description, levels = c("Male", "Female"), labels = c("=male", "=female")),
         id = as.character(`Pseudo ID`), site = "KG") %>%
  left_join(combined_symptoms_KG, by = "Pseudo ID") %>%
  left_join(KG_comorbidity_count, by = "Pseudo ID") %>%
  select(id, site, age_cat, Gender, ethnic_group, Combined_Symptoms, Symptom_Count,
         comorbidity_count, diagnosis_label, outcome)

#stack the four sites, then add the number of RDC tests per patient (from section 2)
combined_sites <- bind_rows(combined_CW, combined_gstt, combined_KG, combined_NM) %>%
  left_join(RDCtest_counts, by = c("id", "site"))

#create the variables used in the analyses below:
#symptom count groups, comorbidity groups, broad ethnic groups and one 0/1 flag per symptom
combined_df <- combined_sites %>%
  mutate(symptom_count_cat = cut(Symptom_Count, breaks = c(0, 2, 4, 6, Inf),
                                 labels = c("1-2", "3-4", "5-6", "7+")),
         comorbidity_cat = factor(if_else(comorbidity_count >= 2, ">= 2", "0-1"),
                                  levels = c("0-1", ">= 2")),
         ethnic_clean = str_to_lower(str_trim(ethnic_group)),
         #flags: the numbers refer to SX_LABELS (1 weight loss ... 14 anaemia)
         weight_loss = as.integer(str_detect( Combined_Symptoms, "symptoms?_+1\\b")),
         appetite_loss = as.integer(str_detect( Combined_Symptoms, "symptoms?_+2\\b")),
         fatigue = as.integer(str_detect( Combined_Symptoms, "symptoms?_+3\\b")),
         nausea_vomiting= as.integer(str_detect( Combined_Symptoms, "symptoms?_+4\\b")),
         malaise= as.integer(str_detect( Combined_Symptoms, "symptoms?_+5\\b")),
         bloating= as.integer(str_detect( Combined_Symptoms, "symptoms?_+6\\b")),
         abd_pain = as.integer(str_detect( Combined_Symptoms, "symptoms?_+7\\b")),
         progressive_pain = as.integer(str_detect( Combined_Symptoms, "symptoms?_+8\\b")),
         abn_lab_finding =as.integer(str_detect( Combined_Symptoms, "symptoms?_+12\\b")),
         abn_rad_finding = as.integer(str_detect( Combined_Symptoms, "symptoms?_+13\\b")),
         anaemia = as.integer(str_detect( Combined_Symptoms, "symptoms?_+14\\b")))

# Broad ethnic groups (White, Black, Asian, Mixed, Other); undefined or missing codes = NA
combined_df <- combined_df %>%
  mutate(
    ethnicity_agg = case_when(
      # White
      ethnic_clean %in% c(
        "white english/welsch/scottish", "white british", "white - british",
        "white irish", "white - irish", "any other white", "any other white background",
        "any other white backfground - bulgaria"
      ) ~ "White",

      # Black
      ethnic_clean %in% c(
        "black african", "black carribean", "black caribbean", "any other black",
        "black british", "black or black british - african",
        "black or black british - caribbean"
      ) ~ "Black",

      # Asian
      ethnic_clean %in% c(
        "indian", "pakistani", "bangladeshi", "chinese", "any other asian",
        "other asian background"
      ) ~ "Asian",

      # Mixed
      ethnic_clean %in% c(
        "white & asian", "white & black african", "white & black carribean",
        "white and black caribbean", "any other mixed background", "other mixed"
      ) ~ "Mixed",

      # Unknown / poor quality coding
      ethnic_clean %in% c(
        "#n/a","0","99","not stated", "other - not known", "other - not stated",
        "a","b","c","d","e","f","g","h","j","k","l","m","n","p","r","s","z"
      ) ~ NA_character_,

      # Everything else
      TRUE ~ "Other"
    )
  )


#=============================================================================
# 4. DESCRIPTIVES AND SITE COMPARISON
# Cohort description by site, in this order: cancer conversion, age, sex, ethnicity, symptom
# count, comorbidities and RDC tests; then cancer vs non-cancer comparisons, pathway timelines
# by site, and symptom prevalence in cancer vs non-cancer (prevalence ratio and odds ratio).
#=============================================================================

#cancer conversion by site (excluding self-discharged and ongoing investigations)
combined_df %>% tabyl(site, diagnosis_label) %>% adorn_percentages("row") %>% adorn_pct_formatting()

#age group, sex and ethnic group by site (row %)
combined_df %>% tabyl(site, age_cat) %>% adorn_percentages("row") %>% adorn_pct_formatting()
combined_df %>% tabyl(site, Gender) %>% adorn_percentages("row") %>% adorn_pct_formatting()
combined_df %>% tabyl(site, ethnicity_agg) %>% adorn_percentages("row") %>% adorn_pct_formatting()

#number of symptoms, comorbidities (0-1 vs >=2) and RDC tests by site
combined_df %>% tabyl(site, symptom_count_cat) %>% adorn_percentages("row") %>% adorn_pct_formatting()
combined_df %>% tabyl(site, comorbidity_cat) %>% adorn_percentages("row") %>% adorn_pct_formatting()
tapply(combined_df$RDCtest_count, combined_df$site, summary)

#cancer vs non-cancer: age group, sex and symptom count (chi-squared tests)
tbl_gender<-table(combined_df$Gender, combined_df$diagnosis_label)
print(tbl_gender)
chisq.test(tbl_gender)

tbl_age<-table(combined_df$age_cat, combined_df$diagnosis_label)
print(tbl_age)
chisq.test(tbl_age)

tbl_symptom<-table(combined_df$symptom_count_cat, combined_df$diagnosis_label)
print(tbl_symptom)
chisq.test(tbl_symptom)

#cancer vs non-cancer: number of symptoms, comorbidities and RDC tests (Wilcoxon tests)
combined_df %>%
  group_by(diagnosis_label) %>%
  summarise(
    n = n(),
    mean_symptoms = mean(Symptom_Count, na.rm = TRUE),
    median_symptoms = median(Symptom_Count, na.rm = TRUE),
    mean_comorbidities = mean(comorbidity_count, na.rm = TRUE),
    median_comorbidities = median(comorbidity_count, na.rm = TRUE),
    mean_tests = mean(RDCtest_count, na.rm = TRUE),
    median_tests = median(RDCtest_count, na.rm = TRUE))

wilcox.test(Symptom_Count ~ diagnosis_label, data = combined_df)
wilcox.test(comorbidity_count ~ diagnosis_label, data = combined_df)
wilcox.test(RDCtest_count ~ diagnosis_label, data = combined_df)

##Pathway timelines (days)
# Two intervals per site, in days: referral to triage (ref_triage_*) and triage to the end of the
# Faster Diagnosis pathway (triage_endpath_*). Dates are stored differently at each site,
# so they are converted site by site; summary() gives the median and range.

#NorthMid
#referral to triage timeline

ref_triage_df<-northmid_filter %>%
  mutate(start_date = as.Date(as.POSIXct(date_of_referral_to_rdc_dd_mm_yyyy,
                                         format = "%m/%d/%Y %H:%M:%S")),
         end_date = as.Date(as.POSIXct(date_of_triage_dd_mm_yyyy,
                                       format = "%m/%d/%Y %H:%M:%S")),
         date_diff = as.numeric(end_date - start_date, units = "days")) %>%
  select(date_diff)
summary(ref_triage_df$date_diff)

#triage to end of pathway timeline

triage_endpath_df<-northmid_filter %>%
  mutate(start_date = as.Date(as.POSIXct(date_of_triage_dd_mm_yyyy,
                                         format = "%m/%d/%Y %H:%M:%S")),
         end_date = as.Date(as.POSIXct(cancer_faster_diagnosis_pathway_end_date_dd_mm_yyyy,
                                       format = "%m/%d/%Y %H:%M:%S")),
         date_diff = as.numeric(end_date - start_date, units = "days")) %>%
  select(date_diff)
summary(triage_endpath_df$date_diff)

#Chelwest
#referral to triage timeline

ref_triage_CW <- chelwest_filter %>%
  mutate(date_diff = as.numeric(`Date of Triage (DD/MM/YYYY)`- `Date of Referral to RDC (DD/MM/YYYY)`, units = "days"))
summary(ref_triage_CW$date_diff)

#triage to end of pathway timeline

triage_endpath_CW<-chelwest_filter %>%
  mutate(end_date = as.Date(`Cancer Faster Diagnosis Pathway End Date (DD/MM/YYYY)`,
                            format = "%d/%m/%Y"),
         start_date = as.Date(`Date of Triage (DD/MM/YYYY)`,
                              format = "%d/%m/%Y"),
         date_diff = as.numeric(end_date - start_date, units = "days")) %>%
  select(date_diff)
summary(triage_endpath_CW$date_diff)

#GSTT
gstt_filter$rdc_referral_date <- as.Date(gstt_filter$rdc_referral_date, format = "%Y-%m-%d")

#referral to triage timeline
ref_triage_gstt <- gstt_filter %>%
  mutate(date_diff = as.numeric(triage1_date - rdc_referral_date, units = "days"))
summary(ref_triage_gstt$date_diff)

#triage to end of pathway timeline

triage_endpath_GSTT<-gstt_filter %>%
  mutate(date_diff=as.numeric(diagnosis_fasterpathway_2 - triage1_date,
                              units = "days")) %>%
  select(date_diff)

summary(triage_endpath_GSTT$date_diff)

#Kingston
Kingston_filtered$ref_date <- as.Date(as.POSIXct(Kingston_filtered$'Date of referral to RDC\r\n(DD/MM/YYYY)',
                                       format = "%m/%d/%Y %H:%M:%S"))
Kingston_filtered$triage_date<- as.Date(as.POSIXct(Kingston_filtered$'Date of triage\r\n(DD/MM/YYYY)',
                                    format = "%m/%d/%Y %H:%M:%S"))

#referral to triage timeline

Kingston_filtered$ref_triage_diff <-as.numeric(Kingston_filtered$triage_date- Kingston_filtered$ref_date,
                                         units = "days")

summary(Kingston_filtered$ref_triage_diff)

# end of pathway date
Kingston_filtered$end_date <- as.Date(as.POSIXct(Kingston_filtered$"Cancer Faster diagnosis pathway end date \r\n(DD/MM/YYYY)",
                                          format = "%m/%d/%Y %H:%M:%S"))

#triage to end of pathway timeline

Kingston_filtered$triage_end_diff <- as.numeric(Kingston_filtered$end_date - Kingston_filtered$triage_date, units = "days")

summary(Kingston_filtered$triage_end_diff)

##Symptom prevalence in cancer vs non-cancer
#symptom_flags: the 0/1 symptom columns made in section 3 and their labels.
#Patients with no symptom recorded are counted as not having the symptom.
symptom_flags <- c(weight_loss = "Unexplained weight loss", appetite_loss = "Loss of appetite",
                   fatigue = "Fatigue", nausea_vomiting = "Nausea and vomiting",
                   malaise = "Malaise", bloating = "Bloating", abd_pain = "Vague abdominal pain",
                   progressive_pain = "Progressive pain", abn_lab_finding = "Abnormal laboratory finding",
                   abn_rad_finding = "Abnormal radiology", anaemia = "Anaemia")

total_cancer <- sum(combined_df$diagnosis_label == "cancer")
total_non_cancer <- sum(combined_df$diagnosis_label == "non-cancer")

# results: one row per symptom, filled in by the loop below with the prevalence ratio (PRR),
# odds ratio (OR, Fisher's exact test), 95% CI and p-value for cancer vs non-cancer
results <- data.frame(
  Symptom = unname(symptom_flags),
  PRR = NA,
  OR = NA,
  CI_Lower = NA,
  CI_Upper = NA,
  P_Value = NA
)

# For each symptom: a/b = cancer patients with/without the symptom, c/d = non-cancer patients
# with/without it; PRR = (a/total cancer) / (c/total non-cancer); OR, CI and p from Fisher's exact test
for (symptom in names(symptom_flags)) {
  a <- sum(combined_df[[symptom]] == 1 & combined_df$diagnosis_label == "cancer", na.rm = TRUE)  # Cancer cases with symptom
  b <- total_cancer - a  # Cancer cases without symptom
  c <- sum(combined_df[[symptom]] == 1 & combined_df$diagnosis_label == "non-cancer", na.rm = TRUE)  # Non-cancer cases with symptom
  d <- total_non_cancer - c  # Non-cancer cases without symptom

  # PRR Calculation
  prr <- (a / total_cancer) / (c / total_non_cancer)

  # OR and Fisher's Exact Test
  test <- fisher.test(matrix(c(a, b, c, d), nrow = 2, byrow = TRUE))
  or <- test$estimate
  ci <- test$conf.int
  p_value <- test$p.value

  # Store results
  results[results$Symptom == symptom_flags[symptom], "PRR"] <- prr
  results[results$Symptom == symptom_flags[symptom], "OR"] <- or
  results[results$Symptom == symptom_flags[symptom], "CI_Lower"] <- ci[1]
  results[results$Symptom == symptom_flags[symptom], "CI_Upper"] <- ci[2]
  results[results$Symptom == symptom_flags[symptom], "P_Value"] <- p_value
}

# Display the results
print(results)

#plot the odds ratios with 95% CI
ggplot(results, aes(x = reorder(Symptom, OR), y = OR)) +
  geom_point(color = "red") +
  geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.2) +
  coord_flip() +
  labs(title = "Odds Ratio (OR) with 95% CI", x = "Symptom", y = "OR") +
  theme_minimal()


#=============================================================================
# 5. SYMPTOM PHENOTYPES
# Presenting symptoms are grouped into five phenotypes (1 = present, 0 = absent):
#   Constitutional : at least TWO of unexplained weight loss, fatigue, malaise,
#                    loss of appetite
#   Laboratory     : anaemia OR an abnormal laboratory finding
#   Imaging        : abnormal radiology suggesting cancer
#   Pain           : progressive pain
#   Abdominal      : vague abdominal pain OR bloating OR nausea/vomiting
# A patient can have more than one phenotype. They are built from the symptom flags made in
# section 3 and used as predictors in sections 6 and 7.
#=============================================================================

#define the phenotypes
combined_df<-combined_df |> 
  mutate(constitutional_phenotype= as.integer((weight_loss + fatigue + malaise + appetite_loss) >= 2),
         lab_phenotype= as.integer(anaemia==1 | abn_lab_finding==1),
         imaging_phenotype= as.integer(abn_rad_finding==1),
         pain_phenotype= as.integer(progressive_pain==1),
         abdominal_phenotype= as.integer(abd_pain==1 | bloating==1 | nausea_vomiting==1))

#% of patients with each phenotype, overall and by age group, sex, ethnic group, site and diagnosis
phenotype_vars <- c("constitutional_phenotype", "lab_phenotype", "imaging_phenotype",
                    "pain_phenotype", "abdominal_phenotype")

combined_df %>%
  summarise(n = n(), across(all_of(phenotype_vars), ~ round(100 * mean(.x, na.rm = TRUE), 1)))

for (v in c("age_cat", "Gender", "ethnicity_agg", "site", "diagnosis_label")) {
  combined_df %>%
    filter(!is.na(.data[[v]])) %>%
    group_by(.data[[v]]) %>%
    summarise(n = n(), across(all_of(phenotype_vars), ~ round(100 * mean(.x, na.rm = TRUE), 1))) %>%
    print()
}


#=============================================================================
# 6. REGRESSION
# Logistic regression, cancer vs non-cancer (reference: female, age <60, 1-2 symptoms, Kingston):
#   A site | B + age, sex | C + symptom count | D + constitutional, pain, abdominal phenotypes
#   E + laboratory, imaging phenotypes | F individual symptoms | G phenotypes (no site)
#   H as G, outcome = meaningful diagnosis vs discharged to GP.
# The site plot shows how the site odds ratios change from model A to E.
#=============================================================================

#define reference for each variable
# Set gender reference
combined_df$Gender <- relevel(factor(combined_df$Gender), ref = "=female")

# Set age category reference
combined_df$age_cat <- relevel(factor(combined_df$age_cat), ref = "< 60")


# Set symptom count reference
combined_df$symptom_count_cat <-relevel(factor(combined_df$symptom_count_cat), ref ="1-2")

#convert diagnosis into factor
combined_df$diagnosis_label<-factor(combined_df$diagnosis_label, 
                                    levels=c("non-cancer", "cancer"))

#set site reference
combined_df$site<-relevel(factor(combined_df$site), 
                          ref= "KG")

#convert outcome into factor
combined_df$outcome<-factor(combined_df$outcome, 
                            levels=c("Discharged to GP", "Meaningful diagnosis"))

#Model A: site only (unadjusted differences between sites in cancer diagnosis)
Model_A<-glm(diagnosis_label ~ site,
             data = combined_df,														
             family = binomial)

#odds ratios with 95% CI and p-values (Wald)
results_modelA<-tidy(Model_A) %>%
  mutate(OR= round(exp(estimate),2),
         CI_lower=round(exp(estimate-1.96*std.error),2),
         CI_upper=round(exp(estimate+1.96*std.error),2),
         p.value=ifelse(p.value <0.001, "< 0.001", round(p.value, 3))) |> 
  filter(!grepl("(Intercept)", term, ignore.case = TRUE)) |> 
  select(term, OR, CI_lower, CI_upper, p.value) 


print(results_modelA)
summary(Model_A)

#Model B: site + age group + sex
Model_B<-glm(diagnosis_label ~ site + age_cat  + Gender,
             data = combined_df,														
             family = binomial)

#odds ratios with 95% CI and p-values (Wald)
results_modelB<-tidy(Model_B) %>%
  mutate(OR= round(exp(estimate),2),
         CI_lower=round(exp(estimate-1.96*std.error),2),
         CI_upper=round(exp(estimate+1.96*std.error),2),
         p.value=ifelse(p.value <0.001, "< 0.001", round(p.value, 3))) |> 
  filter(!grepl("(Intercept)", term, ignore.case = TRUE)) |> 
  select(term, OR, CI_lower, CI_upper, p.value) 


print(results_modelB)
summary(Model_B)

#Model C: Model B + number of symptoms
Model_C<- glm(diagnosis_label ~ age_cat + Gender + site + 
                symptom_count_cat,
              data = combined_df,
              family = binomial)

#odds ratios with 95% CI and p-values (Wald)
results_modelC<-tidy(Model_C) %>%
  mutate(OR= round(exp(estimate),2),
         CI_lower=round(exp(estimate-1.96*std.error),2),
         CI_upper=round(exp(estimate+1.96*std.error),2),
         p.value=ifelse(p.value <0.001, "< 0.001", round(p.value, 3))) |> 
  filter(!grepl("(Intercept)", term, ignore.case = TRUE)) |> 
  select(term, OR, CI_lower, CI_upper, p.value) 


print(results_modelC)
summary(Model_C)

#Model D: Model C + constitutional, pain and abdominal phenotypes (defined in section 5)
Model_D<- glm(diagnosis_label ~ age_cat + Gender  + site + symptom_count_cat+
                constitutional_phenotype +
                pain_phenotype+
                abdominal_phenotype,
              data = combined_df,
              family = binomial)

#odds ratios with 95% CI and p-values (Wald)
results_modelD<-tidy(Model_D) %>%
  mutate(OR= round(exp(estimate),2),
         CI_lower=round(exp(estimate-1.96*std.error),2),
         CI_upper=round(exp(estimate+1.96*std.error),2),
         p.value=ifelse(p.value <0.001, "< 0.001", round(p.value, 3))) |> 
  filter(!grepl("(Intercept)", term, ignore.case = TRUE)) |> 
  select(term, OR, CI_lower, CI_upper, p.value)       

summary(Model_D)
print(results_modelD)

#Model E: Model D + laboratory and imaging phenotypes (all five phenotypes)

Model_E<-glm(diagnosis_label ~ age_cat + Gender + site+symptom_count_cat+
               constitutional_phenotype + lab_phenotype + 
               imaging_phenotype + pain_phenotype+
             abdominal_phenotype,
             data = combined_df,
             family = binomial)


#odds ratios with 95% CI and p-values (Wald)
results_modelE<-tidy(Model_E) %>%
  mutate(OR= round(exp(estimate),2),
         CI_lower=round(exp(estimate-1.96*std.error),2),
         CI_upper=round(exp(estimate+1.96*std.error),2),
         p.value=ifelse(p.value <0.001, "< 0.001", round(p.value, 3))) |> 
  filter(!grepl("(Intercept)", term, ignore.case = TRUE)) |> 
  select(term, OR, CI_lower, CI_upper, p.value) 

print(results_modelE)
summary(Model_E)


#plot how the site odds ratios (reference = Site 4) change as variables are added, Models A to E
#get_site_or() extracts the odds ratio and 95% CI of each site from a model


get_site_or <- function(model, model_name){
  
  tidy(model, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(grepl("^site", term)) %>%
    mutate(
      Site = SITE_LABELS[sub("^site", "", term)],
      Model = model_name
    ) %>%
    select(Model, Site,
           OR = estimate,
           CI_lower = conf.low,
           CI_upper = conf.high)
}

site_results <- bind_rows(
  get_site_or(Model_A, "Model 1"),
  get_site_or(Model_B, "Model 2"),
  get_site_or(Model_C, "Model 3"),
  get_site_or(Model_D, "Model 4"),
  get_site_or(Model_E, "Model 5")
)

#names of the models shown on the plot
site_results$Model <- factor(
  site_results$Model,
  levels = c("Model 1","Model 2","Model 3","Model 4","Model 5"),
  labels = c(
    "Site",
    "+ Age/Sex",
    "+ Symptom\nburden",
    "+ Symptom\nphenotypes",
    "+ Investigation\nphenotypes"
  )
)

ggplot(site_results,
       aes(x = Model,
           y = OR,
           colour = Site,
           group = Site)) +
  geom_line(linewidth = 1.4) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = CI_lower,
                    ymax = CI_upper),
                width = 0.08,
                linewidth = 0.8) +
  geom_hline(yintercept = 1,
             linetype = "dashed",
             colour = "grey40") +
  scale_y_log10(
    breaks = c(0.2, 0.3, 0.5, 1)
  ) +
  labs(
    x = NULL,
    y = "Odds ratio of cancer diagnosis",
    colour = "(ref = Site 4)"
  
  ) +
  theme_bw(base_size = 10) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    axis.title.y = element_text(size = 10)
  )

#Model F: individual symptoms in place of phenotypes (no site term)
Model_F<-glm(diagnosis_label ~ age_cat + Gender + symptom_count_cat+
               weight_loss+ abn_rad_finding + abn_lab_finding+
               progressive_pain + fatigue + anaemia,
             data = combined_df,
             family = binomial)

#odds ratios with 95% CI and p-values (Wald)
results_modelF<-tidy(Model_F) %>%
  mutate(OR= round(exp(estimate),2),
         CI_lower=round(exp(estimate-1.96*std.error),2),
         CI_upper=round(exp(estimate+1.96*std.error),2),
         p.value=ifelse(p.value <0.001, "< 0.001", round(p.value, 3))) |> 
  filter(!grepl("(Intercept)", term, ignore.case = TRUE)) |> 
  select(term, OR, CI_lower, CI_upper, p.value) 

print(results_modelF)

#Model G: age, sex, symptom count and the five phenotypes, no site term (used in section 7)
Model_G<-glm(diagnosis_label ~ age_cat + Gender + symptom_count_cat+
               constitutional_phenotype + lab_phenotype + 
               imaging_phenotype + pain_phenotype+
               abdominal_phenotype,
             data = combined_df,
             family = binomial)


#odds ratios with 95% CI and p-values (Wald)
results_modelG<-tidy(Model_G) %>%
  mutate(OR= round(exp(estimate),2),
         CI_lower=round(exp(estimate-1.96*std.error),2),
         CI_upper=round(exp(estimate+1.96*std.error),2),
         p.value=ifelse(p.value <0.001, "< 0.001", round(p.value, 3))) |> 
  filter(!grepl("(Intercept)", term, ignore.case = TRUE)) |> 
  select(term, OR, CI_lower, CI_upper, p.value) 
summary(Model_G)
print(results_modelG)


#readable labels for the forest plot of Model G
results_modelG$term <- recode(
  results_modelG$term,
  "age_cat>= 60" = "Age ≥60 years",
  "Gender=male" = "Male sex",
  "symptom_count_cat3-4" = "3-4 symptoms",
  "symptom_count_cat5-6" = "5-6 symptoms",
  "constitutional_phenotype" = "Constitutional phenotype",
  "lab_phenotype" = "Laboratory phenotype",
  "imaging_phenotype" = "Imaging phenotype",
  "pain_phenotype" = "Pain phenotype",
  "abdominal_phenotype" = "Abdominal phenotype"
)


#forest plot: adjusted odds ratios of Model G
results_modelG %>%
  filter(!grepl("symptom_count_cat7+", term, ignore.case=TRUE)) |> 
  ggplot(aes(x = reorder(term, OR), y = OR)) +
  geom_point(size = 3, colour = "#1f78b4") +
  geom_errorbar(aes(ymin = CI_lower, ymax = CI_upper),
                width = 0.15,
                colour = "#1f78b4") +
  geom_hline(yintercept = 1,
             linetype = "dashed",
             colour = "grey50") +
  scale_y_log10() +
  coord_flip() +
  theme_bw(base_size = 12) +
  labs(
    x = NULL,
    y = "Adjusted odds ratio (log scale)"
  )

#Model H: as Model G, but the outcome is meaningful diagnosis vs discharged to GP
Model_H<-glm(outcome ~ age_cat + Gender + symptom_count_cat+
               constitutional_phenotype + lab_phenotype + 
               imaging_phenotype + pain_phenotype+
               abdominal_phenotype,
             data = combined_df,
             family = binomial)

#odds ratios with 95% CI and p-values (Wald)
results_modelH<-tidy(Model_H) %>%
  mutate(OR= round(exp(estimate),2),
         CI_lower=round(exp(estimate-1.96*std.error),2),
         CI_upper=round(exp(estimate+1.96*std.error),2),
         p.value=ifelse(p.value <0.001, "< 0.001", round(p.value, 3))) |> 
  filter(!grepl("(Intercept)", term, ignore.case = TRUE)) |> 
  select(term, OR, CI_lower, CI_upper, p.value) 
summary(Model_H)
print(results_modelH)


#=============================================================================
# 7. RISK PREDICTION
# Uses Model_G (age, sex, symptom count and the five phenotypes; no site term) to give each
# patient a predicted probability of cancer. Discrimination is the AUC (apparent, in-sample).
# Predicted risk is then averaged by demographic group x phenotype and shown as a heatmap.
#=============================================================================

#AUC of Model_G
roc_obj <- roc(
  response = model.response(model.frame(Model_G)),
  predictor = fitted(Model_G)
)
auc(roc_obj)

#predicted risk (%) for every patient
pred_df <- combined_df |> 
  mutate(predicted_cancer_risk = round(100 * predict(Model_G, newdata = combined_df, type = "response"), 1),
         demographic_group = case_when(
           age_cat == "< 60" & Gender == "=female" ~ "Female <60",
           age_cat == ">= 60" & Gender == "=female" ~ "Female >=60",
           age_cat == "< 60" & Gender == "=male" ~ "Male <60",
           age_cat == ">= 60" & Gender == "=male" ~ "Male >=60"),
         #each patient is placed in one group, in this order of priority
         phenotype_group = case_when(
           imaging_phenotype == 1 ~ "Imaging abnormality",
           lab_phenotype == 1 ~ "Lab abnormality",
           pain_phenotype == 1 ~ "Pain phenotype",
           abdominal_phenotype == 1 ~ "Abdominal phenotype",
           constitutional_phenotype == 1 ~ "Constitutional phenotype",
           TRUE ~ "Other"))

#mean predicted risk by demographic group and phenotype group
pred_heatmap <- pred_df %>%
  filter(!is.na(demographic_group)) %>%
  group_by(demographic_group, phenotype_group) %>%
  summarise(predicted_risk = mean(predicted_cancer_risk), .groups = "drop")

#heatmap of mean predicted cancer risk (%); patients with none of the five phenotypes are left out
pred_heatmap |> 
  filter(phenotype_group!= "Other") |> 
  ggplot(
    aes(x = demographic_group,
        y = phenotype_group,
        fill = predicted_risk)) +
  geom_tile(colour = "white") +
  geom_text(
    aes(label = round(predicted_risk, 1),
        colour = predicted_risk > 15),
    size = 4) +
  scale_fill_gradient(
    low = "white",
    high = "darkred"
  ) +
  scale_colour_manual(
    values = c("black", "white"),
    guide = "none")+
  labs(
    x = "",
    y = "",
    fill = "Predicted cancer risk (%)"
  ) +
  theme_minimal()
