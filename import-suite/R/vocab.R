# Vocabularies used by the data generator: adverse event terms (MedDRA-style
# preferred terms and system organ classes), concomitant medications, medical
# history, ADaM variable labels and stratification factors.

# pt | soc | base weight | area boosts (area:multiplier, ...)
ae_pool <- function() {
  txt <- "
Nausea|Gastrointestinal disorders|8|Oncology:2,Metabolic:2.5
Vomiting|Gastrointestinal disorders|4|Oncology:2,Metabolic:2
Diarrhoea|Gastrointestinal disorders|7|Oncology:2.5,Metabolic:1.5
Constipation|Gastrointestinal disorders|4|Oncology:2
Abdominal pain|Gastrointestinal disorders|3|Gastroenterology:2
Dyspepsia|Gastrointestinal disorders|2|
Stomatitis|Gastrointestinal disorders|1|Oncology:4
Decreased appetite|Metabolism and nutrition disorders|3|Oncology:3,Metabolic:2
Hypoglycaemia|Metabolism and nutrition disorders|1|Metabolic:6
Hyperglycaemia|Metabolism and nutrition disorders|1|Oncology:1.5,Metabolic:2
Hypokalaemia|Metabolism and nutrition disorders|1|Oncology:2
Hyperkalaemia|Metabolism and nutrition disorders|0.5|Nephrology:6,Cardiology:3
Fatigue|General disorders and administration site conditions|8|Oncology:3
Asthenia|General disorders and administration site conditions|3|Oncology:2
Pyrexia|General disorders and administration site conditions|4|Oncology:1.5,Vaccines:3,Infectious disease:2
Oedema peripheral|General disorders and administration site conditions|3|Cardiology:2,Oncology:1.5
Injection site reaction|General disorders and administration site conditions|2|Dermatology:3,Immunology:3,Metabolic:1.5
Chills|General disorders and administration site conditions|1|Vaccines:4
Vaccination site pain|General disorders and administration site conditions|0.2|Vaccines:40
Malaise|General disorders and administration site conditions|1|Vaccines:3
Infusion related reaction|Injury, poisoning and procedural complications|1|Oncology:3,Neurology:2
Fall|Injury, poisoning and procedural complications|2|Neurology:2,Cardiology:1.5
Contusion|Injury, poisoning and procedural complications|1|Cardiology:3
Procedural pain|Injury, poisoning and procedural complications|1|Neurology:2,Pain:6
Post lumbar puncture syndrome|Injury, poisoning and procedural complications|0.1|Neurology:15
Headache|Nervous system disorders|8|Neurology:1.5,Vaccines:2
Dizziness|Nervous system disorders|4|Cardiology:1.5
Somnolence|Nervous system disorders|1|Psychiatry:4,Neurology:2
Neuropathy peripheral|Nervous system disorders|1|Oncology:5
Dysgeusia|Nervous system disorders|1|Oncology:3
Tremor|Nervous system disorders|0.5|Psychiatry:3
Amyloid related imaging abnormality-oedema/effusion|Nervous system disorders|0.05|Neurology:60
Amyloid related imaging abnormality-microhaemorrhages and haemosiderin deposits|Nervous system disorders|0.05|Neurology:60
Immune effector cell-associated neurotoxicity syndrome|Nervous system disorders|0.05|Oncology:10
Insomnia|Psychiatric disorders|3|Psychiatry:3
Anxiety|Psychiatric disorders|2|Psychiatry:3
Depression|Psychiatric disorders|1|Neurology:2,Psychiatry:1.5
Suicidal ideation|Psychiatric disorders|0.2|Psychiatry:6
Akathisia|Nervous system disorders|0.2|Psychiatry:10
Anaemia|Blood and lymphatic system disorders|3|Oncology:5,Nephrology:3
Neutropenia|Blood and lymphatic system disorders|1|Oncology:10,Haematology:3
Febrile neutropenia|Blood and lymphatic system disorders|0.2|Oncology:15
Thrombocytopenia|Blood and lymphatic system disorders|0.5|Oncology:8,Haematology:4
Lymphopenia|Blood and lymphatic system disorders|0.3|Oncology:5,Immunology:3
Rash|Skin and subcutaneous tissue disorders|3|Oncology:3,Dermatology:1.5
Pruritus|Skin and subcutaneous tissue disorders|2|Dermatology:2,Oncology:2
Alopecia|Skin and subcutaneous tissue disorders|1|Oncology:6
Dry skin|Skin and subcutaneous tissue disorders|1|Oncology:2
Arthralgia|Musculoskeletal and connective tissue disorders|4|Immunology:2
Back pain|Musculoskeletal and connective tissue disorders|4|
Myalgia|Musculoskeletal and connective tissue disorders|2|Vaccines:4
Pain in extremity|Musculoskeletal and connective tissue disorders|2|
Muscle spasms|Musculoskeletal and connective tissue disorders|1|Cardiology:2
Cough|Respiratory, thoracic and mediastinal disorders|4|Respiratory:2,Cardiology:1.5
Dyspnoea|Respiratory, thoracic and mediastinal disorders|3|Cardiology:2,Respiratory:2,Oncology:2
Pneumonitis|Respiratory, thoracic and mediastinal disorders|0.2|Oncology:8
Epistaxis|Respiratory, thoracic and mediastinal disorders|1|Cardiology:4,Haematology:3
Asthma|Respiratory, thoracic and mediastinal disorders|0.3|Respiratory:10
Chronic obstructive pulmonary disease|Respiratory, thoracic and mediastinal disorders|0.2|Respiratory:12
Nasopharyngitis|Infections and infestations|6|Immunology:2,Dermatology:2
Upper respiratory tract infection|Infections and infestations|5|Immunology:2,Respiratory:2
Urinary tract infection|Infections and infestations|3|Metabolic:2,Urology:3
Pneumonia|Infections and infestations|1|Oncology:2,Respiratory:3,Infectious disease:2
Influenza|Infections and infestations|1|
COVID-19|Infections and infestations|2|
Bronchitis|Infections and infestations|1|Respiratory:3
Sinusitis|Infections and infestations|1|
Herpes zoster|Infections and infestations|0.5|Immunology:4
Oral candidiasis|Infections and infestations|0.3|Respiratory:5
Genital mycotic infection|Infections and infestations|0.3|Metabolic:8,Cardiology:4,Nephrology:4
Conjunctivitis|Eye disorders|1|Dermatology:6
Vision blurred|Eye disorders|0.5|Ophthalmology:4
Conjunctival haemorrhage|Eye disorders|0.2|Ophthalmology:40
Intraocular pressure increased|Investigations|0.1|Ophthalmology:40
Eye pain|Eye disorders|0.2|Ophthalmology:30
Vitreous floaters|Eye disorders|0.1|Ophthalmology:30
Alanine aminotransferase increased|Investigations|2|Oncology:2,Metabolic:1.5
Aspartate aminotransferase increased|Investigations|1.5|Oncology:2
Blood creatinine increased|Investigations|1|Nephrology:3,Cardiology:2
Blood creatine phosphokinase increased|Investigations|1|Metabolic:2
Weight decreased|Investigations|1|Oncology:3,Metabolic:3
Lipase increased|Investigations|0.5|Metabolic:4,Oncology:2
Electrocardiogram QT prolonged|Investigations|0.3|Psychiatry:4,Oncology:3,Clinical pharmacology:5
Hypertension|Vascular disorders|3|Oncology:2,Cardiology:1.5
Hypotension|Vascular disorders|2|Cardiology:3
Hot flush|Vascular disorders|0.5|Women's health:10,Oncology:3
Deep vein thrombosis|Vascular disorders|0.3|Oncology:3
Atrial fibrillation|Cardiac disorders|0.5|Cardiology:6
Cardiac failure|Cardiac disorders|0.5|Cardiology:8
Palpitations|Cardiac disorders|1|
Acute kidney injury|Renal and urinary disorders|0.5|Nephrology:6,Cardiology:3
Haematuria|Renal and urinary disorders|0.3|Urology:8
Hypothyroidism|Endocrine disorders|0.5|Oncology:6
Hypersensitivity|Immune system disorders|0.5|Immunology:2
Cytokine release syndrome|Immune system disorders|0.05|Oncology:20
Metrorrhagia|Reproductive system and breast disorders|0.2|Women's health:15
Erectile dysfunction|Reproductive system and breast disorders|0.2|Urology:15
"
  d <- utils::read.table(text = txt, sep = "|", header = FALSE, stringsAsFactors = FALSE, quote = "", strip.white = TRUE,
                         col.names = c("pt", "soc", "w", "boost"), fill = TRUE, na.strings = "")
  d$boost[is.na(d$boost)] <- ""
  d
}

ae_weights <- function(area) {
  p <- ae_pool()
  w <- p$w * vapply(p$boost, function(b) {
    m <- parse_mix(b)
    if (area %in% names(m)) m[[area]] else 1
  }, numeric(1))
  stats::setNames(w, p$pt)
}

# Mean number of AEs per treated participant over the study, by area
ae_rate <- function(area, phase) {
  base <- switch(area, Oncology = 9, Haematology = 6, Cardiology = 4, Neurology = 3.5, Psychiatry = 3, Immunology = 3,
                 Dermatology = 2.5, Respiratory = 3, Metabolic = 3, Nephrology = 4, Vaccines = 1.5, `Infectious disease` = 2,
                 `Clinical pharmacology` = 0.8, Ophthalmology = 2, 2.5)
  if (grepl("^1", phase)) base <- base * 0.6
  base
}

cm_pool <- function() {
  txt <- "
PARACETAMOL|Acetaminophen 500mg|ANALGESICS|N02
IBUPROFEN|Ibuprofen|ANTIINFLAMMATORY AND ANTIRHEUMATIC PRODUCTS|M01
ACETYLSALICYLIC ACID|Aspirin 100 mg|ANTITHROMBOTIC AGENTS|B01
ATORVASTATIN|Lipitor|LIPID MODIFYING AGENTS|C10
ROSUVASTATIN|Crestor|LIPID MODIFYING AGENTS|C10
METFORMIN|Metformin HCl|DRUGS USED IN DIABETES|A10
INSULIN GLARGINE|Lantus|DRUGS USED IN DIABETES|A10
OMEPRAZOLE|Omeprazol|DRUGS FOR ACID RELATED DISORDERS|A02
PANTOPRAZOLE|Pantoprazole|DRUGS FOR ACID RELATED DISORDERS|A02
LEVOTHYROXINE SODIUM|L-Thyroxine|THYROID THERAPY|H03
AMLODIPINE|Amlodipine besylate|CALCIUM CHANNEL BLOCKERS|C08
LISINOPRIL|Lisinopril|AGENTS ACTING ON THE RENIN-ANGIOTENSIN SYSTEM|C09
RAMIPRIL|Ramipril|AGENTS ACTING ON THE RENIN-ANGIOTENSIN SYSTEM|C09
BISOPROLOL|Bisoprolol|BETA BLOCKING AGENTS|C07
FUROSEMIDE|Lasix|DIURETICS|C03
SPIRONOLACTONE|Spironolactone|DIURETICS|C03
PREDNISONE|Prednisone|CORTICOSTEROIDS FOR SYSTEMIC USE|H02
DEXAMETHASONE|Dexamethasone|CORTICOSTEROIDS FOR SYSTEMIC USE|H02
ONDANSETRON|Zofran|ANTIEMETICS AND ANTINAUSEANTS|A04
SALBUTAMOL|Albuterol inhaler|DRUGS FOR OBSTRUCTIVE AIRWAY DISEASES|R03
CETIRIZINE|Cetirizine|ANTIHISTAMINES FOR SYSTEMIC USE|R06
SERTRALINE|Sertraline|PSYCHOANALEPTICS|N06
LORAZEPAM|Lorazepam|PSYCHOLEPTICS|N05
COLECALCIFEROL|Vitamin D3|VITAMINS|A11
METHOTREXATE|MTX|IMMUNOSUPPRESSANTS|L04
APIXABAN|Apixaban|ANTITHROMBOTIC AGENTS|B01
"
  utils::read.table(text = txt, sep = "|", header = FALSE, stringsAsFactors = FALSE, quote = "", strip.white = TRUE,
                    col.names = c("decod", "trt", "class", "atc2"))
}

mh_pool <- function() {
  txt <- "
Hypertension|Vascular disorders
Type 2 diabetes mellitus|Metabolism and nutrition disorders
Hyperlipidaemia|Metabolism and nutrition disorders
Obesity|Metabolism and nutrition disorders
Asthma|Respiratory, thoracic and mediastinal disorders
Depression|Psychiatric disorders
Gastrooesophageal reflux disease|Gastrointestinal disorders
Osteoarthritis|Musculoskeletal and connective tissue disorders
Hypothyroidism|Endocrine disorders
Atrial fibrillation|Cardiac disorders
Seasonal allergy|Immune system disorders
Migraine|Nervous system disorders
Appendicectomy|Surgical and medical procedures
Cholecystectomy|Surgical and medical procedures
"
  utils::read.table(text = txt, sep = "|", header = FALSE, stringsAsFactors = FALSE, quote = "", strip.white = TRUE,
                    col.names = c("term", "soc"))
}

# Stratification factors by area (levels use ">=": the generator swaps in the
# Unicode symbol for studies with utf8 text)
strata_defs <- function(area) {
  switch(area,
    Oncology = list(STRATA1 = c("ECOG 0" = .55, "ECOG 1" = .45), STRATA2 = c("PD-L1 >=50%" = .35, "PD-L1 1-49%" = .35, "PD-L1 <1%" = .30)),
    Cardiology = list(STRATA1 = c("Diabetes: Yes" = .4, "Diabetes: No" = .6), STRATA2 = c("eGFR >=60" = .6, "eGFR <60" = .4)),
    Metabolic = list(STRATA1 = c("HbA1c <=8.5%" = .6, "HbA1c >8.5%" = .4), STRATA2 = c("BMI <30" = .45, "BMI >=30" = .55)),
    Nephrology = list(STRATA1 = c("Diabetes: Yes" = .5, "Diabetes: No" = .5), STRATA2 = c("UACR <=1000 mg/g" = .5, "UACR >1000 mg/g" = .5)),
    Neurology = list(STRATA1 = c("Region: North America" = .4, "Region: Europe" = .4, "Region: Rest of World" = .2), STRATA2 = c("Prior therapy: Yes" = .5, "Prior therapy: No" = .5)),
    Immunology = list(STRATA1 = c("Prior biologic: Yes" = .35, "Prior biologic: No" = .65), STRATA2 = c("Region: North America" = .3, "Region: Europe" = .4, "Region: Rest of World" = .3)),
    Dermatology = list(STRATA1 = c("Baseline IGA 3" = .55, "Baseline IGA 4" = .45), STRATA2 = c("Region: North America" = .4, "Region: Europe" = .4, "Region: Asia" = .2)),
    Respiratory = list(STRATA1 = c("Eosinophils <300 cells/uL" = .45, "Eosinophils >=300 cells/uL" = .55), STRATA2 = c("Exacerbations 1" = .6, "Exacerbations >=2" = .4)),
    Vaccines = list(STRATA1 = c("Age 18-64" = .75, "Age >=65" = .25), STRATA2 = c("At risk: Yes" = .4, "At risk: No" = .6)),
    list(STRATA1 = c("Stratum A" = .5, "Stratum B" = .5), STRATA2 = c("Region: North America" = .35, "Region: Europe" = .45, "Region: Rest of World" = .2))
  )
}

adam_labels <- function() {
  c(STUDYID = "Study Identifier", USUBJID = "Unique Subject Identifier", SUBJID = "Subject Identifier for the Study",
    SITEID = "Study Site Identifier", AGE = "Age", AGEU = "Age Units", AGEGR1 = "Pooled Age Group 1", SEX = "Sex", RACE = "Race",
    ETHNIC = "Ethnicity", COUNTRY = "Country", REGION1 = "Geographic Region 1", ARM = "Description of Planned Arm",
    ARMCD = "Planned Arm Code", ACTARM = "Description of Actual Arm", ACTARMCD = "Actual Arm Code",
    TRT01P = "Planned Treatment for Period 01", TRT01A = "Actual Treatment for Period 01",
    TRT02P = "Planned Treatment for Period 02", TRT02A = "Actual Treatment for Period 02",
    RANDFL = "Randomized Population Flag", SAFFL = "Safety Population Flag", ITTFL = "Intent-To-Treat Population Flag",
    FASFL = "Full Analysis Set Population Flag", MITTFL = "Modified Intent-To-Treat Population Flag",
    PPROTFL = "Per-Protocol Population Flag", STRATA1 = "Stratification Factor 1", STRATA2 = "Stratification Factor 2",
    BMRKR1 = "Continuous Level Biomarker 1", BMRKR2 = "Categorical Level Biomarker 2", EOSSTT = "End of Study Status",
    DCSREAS = "Reason for Discontinuation from Study", DTHFL = "Subject Death Flag", DTHDT = "Date of Death",
    RANDDT = "Date of Randomization", TRTSDT = "Date of First Exposure to Treatment", TRTEDT = "Date of Last Exposure to Treatment",
    TRTSDTM = "Datetime of First Exposure to Treatment", TRTEDTM = "Datetime of Last Exposure to Treatment",
    TRTDURD = "Total Treatment Duration (Days)", WEIGHTBL = "Baseline Weight (kg)", HEIGHTBL = "Baseline Height (cm)",
    BMIBL = "Baseline BMI (kg/m2)", PARAMCD = "Parameter Code", PARAM = "Parameter", PARCAT1 = "Parameter Category 1",
    AVAL = "Analysis Value", AVALC = "Analysis Value (C)", AVALU = "Analysis Value Unit", CNSR = "Censor",
    EVNTDESC = "Event or Censoring Description", CNSDTDSC = "Censor Date Description", STARTDT = "Time-to-Event Origin Date for Subject",
    ADT = "Analysis Date", ADY = "Analysis Relative Day", AVISIT = "Analysis Visit", AVISITN = "Analysis Visit (N)",
    ABLFL = "Baseline Record Flag", BASE = "Baseline Value", CHG = "Change from Baseline", PCHG = "Percent Change from Baseline",
    ANRLO = "Analysis Normal Range Lower Limit", ANRHI = "Analysis Normal Range Upper Limit",
    ANRIND = "Analysis Reference Range Indicator", BNRIND = "Baseline Reference Range Indicator", DTYPE = "Derivation Type",
    AETERM = "Reported Term for the Adverse Event", AEDECOD = "Dictionary-Derived Term", AEBODSYS = "Body System or Organ Class",
    AESOC = "Primary System Organ Class", AELLT = "Lowest Level Term", AESEV = "Severity/Intensity", AETOXGR = "Standard Toxicity Grade",
    AESER = "Serious Event", AEREL = "Causality", AEACN = "Action Taken with Study Treatment", AEOUT = "Outcome of Adverse Event",
    ASTDT = "Analysis Start Date", AENDT = "Analysis End Date", ASTDY = "Analysis Start Relative Day", AENDY = "Analysis End Relative Day",
    TRTEMFL = "Treatment Emergent Analysis Flag", AESEQ = "Sequence Number", TRTA = "Actual Treatment", TRTP = "Planned Treatment",
    CMTRT = "Reported Name of Drug, Med, or Therapy", CMDECOD = "Standardized Medication Name", CMCLAS = "Medication Class",
    ATC2 = "ATC Level 2 Text", CMSEQ = "Sequence Number", ONTRTFL = "On Treatment Record Flag", PREFL = "Prior Medication Flag",
    MHTERM = "Reported Term for the Medical History", MHDECOD = "Dictionary-Derived Term", MHBODSYS = "Body System or Organ Class",
    MHSTDTC = "Start Date/Time of Medical History Event", MHSEQ = "Sequence Number", PARCAT2 = "Parameter Category 2",
    APERIOD = "Period", PCTPT = "Planned Time Point Name", ARELTM = "Analysis Relative Time", ARELTMU = "Analysis Relative Time Unit",
    CETERM = "Reported Term for the Clinical Event", CESEV = "Severity/Intensity", CECAT = "Category for Clinical Event",
    DVTERM = "Protocol Deviation Term", DVCAT = "Category for Protocol Deviation", QSCAT = "Category of Question",
    EYE = "Study Eye", DLTFL = "Dose Limiting Toxicity Flag")
}
