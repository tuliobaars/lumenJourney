# Study catalog: 1,000 synthetic study specifications built from real trials
# (reference_trials()), with design, population, diversity, endpoint, dataset
# and data-convention columns. Written to catalog/lumen_study_catalog.parquet.

# ---- Endpoint library -------------------------------------------------------------
# type: tte (ADTTE), bor (best overall response, ADRS), bin (responder, ADRS),
#       cont (continuous over visits), count (annualised rate), pk (ADPC/ADPP), safety (ADAE)
# tte:  ctrl = control event proportion by end of study, eff = hazard ratio (positive study)
# bor/bin: ctrl = control response rate, eff = difference in rate
# cont: b/bs = baseline mean/sd, ctrl = mean change (control), cs = sd of change, eff = difference vs control
# count: ctrl = annualised control rate, eff = rate ratio
endpoint_library <- function() {
  txt <- "
key|type|dataset|paramcd|param|unit|ctrl|eff|b|bs|cs
OS|tte|ADTTE|OS|Overall Survival|DAYS|0.45|0.75|||
PFS|tte|ADTTE|PFS|Progression-Free Survival|DAYS|0.70|0.65|||
RPFS|tte|ADTTE|RPFS|Radiographic Progression-Free Survival|DAYS|0.65|0.60|||
DFS|tte|ADTTE|DFS|Disease-Free Survival|DAYS|0.30|0.70|||
IDFS|tte|ADTTE|IDFS|Invasive Disease-Free Survival|DAYS|0.15|0.75|||
EFS|tte|ADTTE|EFS|Event-Free Survival|DAYS|0.55|0.60|||
DOR|tte|ADTTE|DOR|Duration of Response|DAYS|0.50|0.80|||
MACE|tte|ADTTE|MACE|Time to First Major Adverse Cardiovascular Event|DAYS|0.12|0.85|||
CVDHF|tte|ADTTE|CVDHF|Time to CV Death or Worsening Heart Failure|DAYS|0.20|0.75|||
CVDEATH|tte|ADTTE|CVDEATH|Time to Cardiovascular Death|DAYS|0.10|0.85|||
HFHOSP|tte|ADTTE|HFHOSP|Time to First Hospitalisation for Heart Failure|DAYS|0.12|0.70|||
SSE|tte|ADTTE|SSE|Time to Stroke or Systemic Embolism|DAYS|0.04|0.80|||
MBLEED|tte|ADTTE|MBLEED|Time to Major Bleeding|DAYS|0.06|0.80|||
KIDNEY|tte|ADTTE|KIDNEY|Time to Kidney Composite Endpoint|DAYS|0.15|0.65|||
GRAFT|tte|ADTTE|GRAFT|Time to Graft Loss or Death|DAYS|0.10|0.90|||
T2DONSET|tte|ADTTE|T2DONSET|Time to Onset of Type 2 Diabetes|DAYS|0.25|0.60|||
FRACT|tte|ADTTE|FRACT|Time to New Vertebral Fracture|DAYS|0.07|0.35|||
STROKE|tte|ADTTE|STROKE|Time to Recurrent Stroke|DAYS|0.11|0.70|||
RELAPSE|tte|ADTTE|RELAPSE|Time to First Relapse|DAYS|0.45|0.55|||
CDP12|tte|ADTTE|CDP12|Time to 12-Week Confirmed Disability Progression|DAYS|0.30|0.75|||
EXACT|tte|ADTTE|EXACT|Time to First Acute Exacerbation|DAYS|0.45|0.80|||
DISCONT|tte|ADTTE|DISCONT|Time to All-Cause Treatment Discontinuation|DAYS|0.70|0.85|||
BPHPROG|tte|ADTTE|BPHPROG|Time to Clinical Progression of BPH|DAYS|0.17|0.35|||
DFSURV|tte|ADTTE|DFSURV|Time to Death, Dementia or Persistent Physical Disability|DAYS|0.22|1.00|||
MALIG|tte|ADTTE|MALIG|Time to First Malignancy (excluding NMSC)|DAYS|0.04|1.10|||
RECOV|tte|ADTTE|RECOV|Time to Recovery|DAYS|0.75|1.30|||
COVID|tte|ADTTE|COVID|Time to Symptomatic COVID-19|DAYS|0.02|0.05|||
HIVINF|tte|ADTTE|HIVINF|Time to HIV-1 Infection|DAYS|0.012|0.30|||
MALARIA|tte|ADTTE|MALARIA|Time to First Clinical Malaria Episode|DAYS|0.45|0.60|||
RSVLRTI|tte|ADTTE|RSVLRTI|Time to RSV Lower Respiratory Tract Disease|DAYS|0.012|0.25|||
DENGUE|tte|ADTTE|DENGUE|Time to Virologically Confirmed Dengue|DAYS|0.04|0.20|||
INFLU|tte|ADTTE|INFLU|Time to Alleviation of Influenza Symptoms|HOURS|0.95|1.30|||
DEATH28|tte|ADTTE|DEATH28|Time to Death within 28 Days|DAYS|0.25|0.85|||
HOSPDTH|tte|ADTTE|HOSPDTH|Time to COVID-19 Related Hospitalisation or Death|DAYS|0.065|0.15|||
TBFAIL|tte|ADTTE|TBFAIL|Time to Unfavourable Outcome|DAYS|0.15|0.95|||
ORR|bor|ADRS|BOR|Best Overall Response|NA|0.25|0.20|||
PCR|bin|ADRS|PCR|Pathological Complete Response|NA|0.50|0.13|||
CR|bin|ADRS|CRRESP|Complete Remission|NA|0.30|0.30|||
MRD|bin|ADRS|MRDNEG|Minimal Residual Disease Negativity|NA|0.10|0.20|||
ACR20|bin|ADRS|ACR20|ACR20 Response|NA|0.36|0.35|||
ACR50|bin|ADRS|ACR50|ACR50 Response|NA|0.15|0.30|||
PASI75|bin|ADRS|PASI75|PASI 75 Response|NA|0.05|0.70|||
PASI90|bin|ADRS|PASI90|PASI 90 Response|NA|0.03|0.65|||
IGA01|bin|ADRS|IGA01|IGA 0/1 Response|NA|0.10|0.30|||
EASI75|bin|ADRS|EASI75|EASI-75 Response|NA|0.15|0.40|||
SRI4|bin|ADRS|SRI4|SRI-4 Response|NA|0.44|0.14|||
BICLA|bin|ADRS|BICLA|BICLA Response|NA|0.32|0.16|||
CREMIS|bin|ADRS|CREMIS|Clinical Remission (Modified Mayo)|NA|0.10|0.15|||
HISTREM|bin|ADRS|HISTREM|Histological Remission|NA|0.05|0.55|||
SVR12|bin|ADRS|SVR12|Sustained Virologic Response 12 Weeks After Treatment|NA|0.00|0.98|||
HIVSUP|bin|ADRS|HIVSUP|HIV-1 RNA <50 copies/mL|NA|0.94|0.00|||
ABST|bin|ADRS|ABST|Continuous Abstinence Weeks 9-12|NA|0.13|0.20|||
MGRESP|bin|ADRS|MGRESP|MG-ADL Responder|NA|0.30|0.38|||
HBRESP|bin|ADRS|HBRESP|Haemoglobin Response (>1 g/dL Increase)|NA|0.07|0.44|||
TRRESP|bin|ADRS|TRRESP|Transfusion Burden Reduction >=33%|NA|0.05|0.16|||
RENRESP|bin|ADRS|RENRESP|Complete Renal Response|NA|0.23|0.18|||
ALOP|bin|ADRS|SALT20|SALT Score <=20|NA|0.05|0.30|||
FVASI75|bin|ADRS|FVASI75|F-VASI75 Response|NA|0.08|0.22|||
MRS01|bin|ADRS|MRS01|Favourable Outcome (mRS 0-1) at Day 90|NA|0.26|0.13|||
MIGRESP|bin|ADRS|MIGRESP|>=50% Reduction in Monthly Migraine Days|NA|0.27|0.20|||
BCVA15|bin|ADRS|BCVA15|Gain of >=15 ETDRS Letters|NA|0.18|0.27|||
CDIREC|bin|ADRS|CDIREC|C. difficile Infection Recurrence|NA|0.28|-0.10|||
NASHRES|bin|ADRS|NASHRES|NASH Resolution without Worsening of Fibrosis|NA|0.10|0.16|||
PAINRESP|bin|ADRS|PAINRESP|Dysmenorrhoea Responder|NA|0.23|0.50|||
CLINCURE|bin|ADRS|CLINCURE|Clinical Cure at Test of Cure|NA|0.80|0.02|||
HINE|bin|ADRS|HINE|Motor Milestone Responder (HINE-2)|NA|0.00|0.41|||
HBA1C|cont|ADLB|HBA1C|Haemoglobin A1c (%)|%|-0.4|-1.0|8.2|0.9|0.9
LDLC|cont|ADLB|LDLC|LDL Cholesterol (mmol/L)|mmol/L|0.05|-1.2|2.4|0.7|0.5
EGFR|cont|ADLB|EGFR|eGFR (mL/min/1.73m2)|mL/min/1.73m2|-3|1.5|60|20|8
UACR|cont|ADLB|UACR|Urine Albumin-Creatinine Ratio (mg/g)|mg/g|0|-250|900|600|300
UPCR|cont|ADLB|UPCR|Urine Protein-Creatinine Ratio (g/g)|g/g|-0.2|-0.4|1.3|0.8|0.4
NTPROBNP|cont|ADLB|NTPROBNP|NT-proBNP (pg/mL)|pg/mL|-50|-300|1400|900|500
HGB|cont|ADLB|HGB|Haemoglobin (g/dL)|g/dL|0|2.9|8.7|1.1|1
PHE|cont|ADLB|PHE|Blood Phenylalanine (umol/L)|umol/L|-50|-600|1200|380|300
NFL|cont|ADLB|NFL|Plasma Neurofilament Light Chain (pg/mL)|pg/mL|10|-40|80|50|20
SWCL|cont|ADLB|SWCL|Sweat Chloride (mmol/L)|mmol/L|0|-42|102|10|8
URATE|cont|ADLB|URATE|Serum Urate (mg/dL)|mg/dL|-3|-0.5|8.7|1.6|1.5
FIX|cont|ADLB|FIX|Factor IX Activity (%)|%|0|37|1.5|1|1
CD4|cont|ADLB|CD4|CD4+ T-cell Count (cells/uL)|cells/uL|10|0|650|250|150
WEIGHT|cont|ADVS|WEIGHT|Body Weight (kg)|kg|-2.4|-13|105|20|6
SYSBP|cont|ADVS|SYSBP|Systolic Blood Pressure (mmHg)|mmHg|-6|-8|140|15|12
AGV|cont|ADVS|AGV|Annualised Growth Velocity (cm/year)|cm/year|0|1.6|4|1|1.2
QTCF|cont|ADEG|QTCF|QTcF Interval (msec)|msec|0|5|400|15|8
FEV1|cont|ADEFF|FEV1|Pre-bronchodilator FEV1 (mL)|mL|50|120|1800|600|300
PPFEV1|cont|ADEFF|PPFEV1|Percent Predicted FEV1|%|0|14|61|15|7
FVC|cont|ADEFF|FVC|Forced Vital Capacity (mL)|mL|-220|125|2700|700|200
PPFVC|cont|ADEFF|PPFVC|Percent Predicted FVC (Upright)|%|0.5|2.4|62|14|4
SIXMWD|cont|ADEFF|SIXMWD|Six-Minute Walk Distance (m)|m|-30|25|350|100|60
PVO2|cont|ADEFF|PVO2|Peak Oxygen Uptake (mL/kg/min)|mL/kg/min|0|1.4|19|5|3
BMD|cont|ADEFF|BMDLS|Lumbar Spine Bone Mineral Density (g/cm2)|g/cm2|0.005|0.07|0.85|0.1|0.02
SPID48|cont|ADEFF|SPID48|Sum of Pain Intensity Difference 0-48 h|NA|70|30|0|0|60
SEIZ|cont|ADEFF|SEIZ|Monthly Convulsive Seizure Frequency|seizures/month|-3|-4|12|10|5
MMD|cont|ADEFF|MMD|Monthly Migraine Days|days|-1.8|-1.5|8.3|2.5|3
BCVA|cont|ADOE|BCVA|Best Corrected Visual Acuity (ETDRS Letters)|letters|8|0|54|13|12
CST|cont|ADOE|CST|Central Subfield Thickness (um)|um|-150|-20|450|150|100
GAGROW|cont|ADOE|GALESA|Geographic Atrophy Lesion Area (mm2)|mm2|2|-0.4|8|4|1
CDRSB|cont|ADQS|CDRSB|CDR Sum of Boxes|NA|1.66|-0.45|3.2|1.3|1.5
IADRS|cont|ADQS|IADRS|Integrated Alzheimer's Disease Rating Scale|NA|-13|3.2|104|13|10
ADASCOG|cont|ADQS|ADASC13|ADAS-Cog13 Total Score|NA|5.6|-1.4|24|7|5
PACC|cont|ADQS|PACC|Preclinical Alzheimer Cognitive Composite|NA|-1.1|0|0|2.5|2
MADRS|cont|ADQS|MADRS|MADRS Total Score|NA|-15|-4|37|6|10
PANSS|cont|ADQS|PANSS|PANSS Total Score|NA|-10|-9.6|98|9|15
HAMD17|cont|ADQS|HAMD17|HAM-D17 Total Score|NA|-14|-4|28|3|8
CAPS5|cont|ADQS|CAPS5|CAPS-5 Total Severity Score|NA|-14|-10|44|6|11
SNAPIV|cont|ADQS|SNAPIV|SNAP-IV Total Score|NA|-0.6|-0.3|2|0.5|0.5
PDA|cont|ADQS|PDA|Percent Days Abstinent|%|70|3|25|20|25
ALSFRSR|cont|ADQS|ALSFRSR|ALSFRS-R Total Score|NA|-6.9|1.2|36|6|6
HFMSE|cont|ADQS|HFMSE|Hammersmith Functional Motor Scale Expanded|NA|-1.9|4.9|22|8|4
NSAA|cont|ADQS|NSAA|North Star Ambulatory Assessment|NA|1.9|0.65|23|4|3
MGADL|cont|ADQS|MGADL|MG-ADL Total Score|NA|-1.4|-1.6|9|2.5|2.5
CUHDRS|cont|ADQS|CUHDRS|Composite Unified Huntington's Disease Rating Scale|NA|-1.5|0|11|3|2
UPDRS|cont|ADQS|UPDRS|MDS-UPDRS Parts I-III Total Score|NA|10|0|24|10|8
MNIS7|cont|ADQS|MNIS7|Modified Neuropathy Impairment Score +7|NA|28|-34|80|35|20
VMSFREQ|cont|ADQS|VMSFREQ|Daily Frequency of Moderate-to-Severe Vasomotor Symptoms|NA|-5|-2.4|11|4|4
PAIN|cont|ADQS|PAINNRS|Pain Numeric Rating Scale|NA|-2|-1.2|7|1.5|2
PRNRS|cont|ADQS|PRNRS|Peak Pruritus Numeric Rating Scale|NA|-1.5|-2.5|7.5|1.7|2.2
EDSS|cont|ADQS|EDSS|Expanded Disability Status Scale|NA|0.1|-0.1|3|1.5|0.6
MAYO|cont|ADQS|MAYO|Modified Mayo Score|NA|-1.5|-1.5|7|1.3|2
DAS28CRP|cont|ADQS|DAS28CRP|DAS28-CRP|NA|-1.0|-1.1|5.8|0.9|1.1
HAQDI|cont|ADQS|HAQDI|HAQ Disability Index|NA|-0.28|-0.32|1.6|0.6|0.5
DLQI|cont|ADQS|DLQI|Dermatology Life Quality Index|NA|-3|-8|14|7|6
SGRQ|cont|ADQS|SGRQ|St George's Respiratory Questionnaire Total Score|NA|-3|-3|50|17|12
ACQ6|cont|ADQS|ACQ6|Asthma Control Questionnaire-6|NA|-0.9|-0.3|2.8|0.8|0.9
CFQR|cont|ADQS|CFQRRD|CFQ-R Respiratory Domain|NA|-2|17|68|18|15
KCCQ|cont|ADQS|KCCQTSS|KCCQ Total Symptom Score|NA|3|2.5|70|20|15
QLQC30|cont|ADQS|QL2|EORTC QLQ-C30 Global Health Status/QoL|NA|-2|3|65|20|18
SF36|cont|ADQS|SF36PCS|SF-36 Physical Component Summary|NA|1|2.5|47|8|6
IPSS|cont|ADQS|IPSS|International Prostate Symptom Score|NA|-4|-2|17|6|5
DSQ|cont|ADQS|DSQ|Dysphagia Symptom Questionnaire|NA|-13|-9|34|11|12
PHQ9|cont|ADQS|PHQ9|PHQ-9 Total Score|NA|-6|-3|18|4|6
EQ5D|cont|ADQS|EQVAS|EQ-5D-5L Visual Analogue Scale|NA|2|3|68|18|15
SAQ|cont|ADQS|SAQSS|Seattle Angina Questionnaire Summary Score|NA|8|4|75|18|15
ARR|count|ADEFF|ARR|Annualised Relapse Rate|relapses/year|0.30|0.50|||
AER|count|ADEFF|AER|Annualised Rate of Exacerbations|exacerbations/year|1.8|0.50|||
ABR|count|ADEFF|ABR|Annualised Bleeding Rate|bleeds/year|23|0.13|||
VOC|count|ADEFF|VOC|Annualised Rate of Vaso-Occlusive Crises|crises/year|3|0.55|||
PKAUC|pk|ADPP|AUCIFO|AUC from Time 0 to Infinity|h*ng/mL||||||
PKCMAX|pk|ADPP|CMAX|Maximum Observed Concentration|ng/mL||||||
TEAE|safety|ADAE|TEAE|Incidence of Treatment-Emergent Adverse Events|NA||||||
DLT|safety|ADAE|DLT|Incidence of Dose-Limiting Toxicities|NA||||||
"
  lib <- utils::read.table(text = txt, sep = "|", header = TRUE, stringsAsFactors = FALSE, quote = "",
                           na.strings = "", comment.char = "", strip.white = TRUE, fill = TRUE)
  lib$unit[lib$unit %in% "NA"] <- NA_character_
  rownames(lib) <- lib$key
  lib
}

# ---- Regions, countries and race/ethnicity ---------------------------------------------
# Country pools (ISO 3166 alpha-3, most typical first). Several codes (e.g. BLR, CIV,
# MWI, REU, COD) are deliberately outside the story's country-name list.
region_countries <- function() {
  list(
    NAM = c("USA", "CAN", "PRI"), US = "USA", UK = "GBR", JP = "JPN", CN = "CHN", COD = "COD",
    EU = c("DEU", "FRA", "ITA", "ESP", "GBR", "NLD", "BEL", "AUT", "CHE", "SWE", "DNK", "NOR", "FIN", "IRL", "PRT", "GRC", "LUX", "ISL", "CYP", "MLT"),
    EE = c("POL", "CZE", "HUN", "ROU", "BGR", "SRB", "UKR", "RUS", "SVK", "SVN", "HRV", "LTU", "LVA", "EST", "GEO", "BLR", "BIH", "MKD", "MNE", "ARM", "MDA"),
    ASIA = c("CHN", "JPN", "KOR", "TWN", "HKG", "SGP", "THA", "MYS", "PHL", "VNM", "IDN"),
    SA = c("IND", "PAK", "BGD", "LKA", "NPL"),
    LATAM = c("BRA", "ARG", "MEX", "COL", "CHL", "PER", "GTM", "CRI", "PAN", "DOM", "ECU", "URY", "PRY", "BOL", "HND", "SLV"),
    AFR = c("ZAF", "KEN", "UGA", "NGA", "GHA", "ETH", "MWI", "ZWE", "TZA", "MOZ", "ZMB", "BWA", "CMR", "SEN", "CIV", "BFA", "MLI", "RWA", "GAB", "REU"),
    MENA = c("TUR", "ISR", "SAU", "ARE", "EGY", "JOR", "LBN", "KWT", "QAT", "MAR", "TUN"),
    OCE = c("AUS", "NZL")
  )
}

# Full country names (used when a study codes COUNTRY as names instead of ISO3)
country_names <- function() {
  c(USA = "United States", CAN = "Canada", PRI = "Puerto Rico", GBR = "United Kingdom", JPN = "Japan", CHN = "China",
    COD = "Democratic Republic of the Congo", DEU = "Germany", FRA = "France", ITA = "Italy", ESP = "Spain", NLD = "Netherlands",
    BEL = "Belgium", AUT = "Austria", CHE = "Switzerland", SWE = "Sweden", DNK = "Denmark", NOR = "Norway", FIN = "Finland",
    IRL = "Ireland", PRT = "Portugal", GRC = "Greece", LUX = "Luxembourg", ISL = "Iceland", CYP = "Cyprus", MLT = "Malta",
    POL = "Poland", CZE = "Czechia", HUN = "Hungary", ROU = "Romania", BGR = "Bulgaria", SRB = "Serbia", UKR = "Ukraine",
    RUS = "Russian Federation", SVK = "Slovakia", SVN = "Slovenia", HRV = "Croatia", LTU = "Lithuania", LVA = "Latvia",
    EST = "Estonia", GEO = "Georgia", BLR = "Belarus", BIH = "Bosnia and Herzegovina", MKD = "North Macedonia", MNE = "Montenegro",
    ARM = "Armenia", MDA = "Moldova", KOR = "Korea, Republic of", TWN = "Taiwan", HKG = "Hong Kong", SGP = "Singapore",
    THA = "Thailand", MYS = "Malaysia", PHL = "Philippines", VNM = "Viet Nam", IDN = "Indonesia", IND = "India", PAK = "Pakistan",
    BGD = "Bangladesh", LKA = "Sri Lanka", NPL = "Nepal", BRA = "Brazil", ARG = "Argentina", MEX = "Mexico", COL = "Colombia",
    CHL = "Chile", PER = "Peru", GTM = "Guatemala", CRI = "Costa Rica", PAN = "Panama", DOM = "Dominican Republic", ECU = "Ecuador",
    URY = "Uruguay", PRY = "Paraguay", BOL = "Bolivia", HND = "Honduras", SLV = "El Salvador", ZAF = "South Africa", KEN = "Kenya",
    UGA = "Uganda", NGA = "Nigeria", GHA = "Ghana", ETH = "Ethiopia", MWI = "Malawi", ZWE = "Zimbabwe", TZA = "Tanzania",
    MOZ = "Mozambique", ZMB = "Zambia", BWA = "Botswana", CMR = "Cameroon", SEN = "Senegal", CIV = "C\u00f4te d'Ivoire",
    BFA = "Burkina Faso", MLI = "Mali", RWA = "Rwanda", GAB = "Gabon", REU = "R\u00e9union", TUR = "T\u00fcrkiye", ISR = "Israel",
    SAU = "Saudi Arabia", ARE = "United Arab Emirates", EGY = "Egypt", JOR = "Jordan", LBN = "Lebanon", KWT = "Kuwait", QAT = "Qatar",
    MAR = "Morocco", TUN = "Tunisia", AUS = "Australia", NZL = "New Zealand")
}

# Region label used for REGION1
region_labels <- function() {
  c(NAM = "North America", US = "North America", UK = "Europe", EU = "Europe", EE = "Eastern Europe", ASIA = "Asia",
    JP = "Asia", CN = "Asia", SA = "Asia", LATAM = "Latin America", AFR = "Africa", COD = "Africa",
    MENA = "Middle East and North Africa", OCE = "Oceania")
}

race_codes <- function() {
  c(W = "WHITE", B = "BLACK OR AFRICAN AMERICAN", A = "ASIAN", AIAN = "AMERICAN INDIAN OR ALASKA NATIVE",
    NHPI = "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER", MULT = "MULTIPLE", OTH = "OTHER", UNK = "NOT REPORTED")
}

# Approximate race mix and Hispanic share of trial participants by region
region_race <- function() {
  m <- rbind(
    NAM   = c(W = .70, B = .13, A = .06, AIAN = .01, NHPI = .005, MULT = .03, OTH = .035, UNK = .02, hisp = .14),
    US    = c(W = .70, B = .13, A = .06, AIAN = .01, NHPI = .005, MULT = .03, OTH = .035, UNK = .02, hisp = .15),
    UK    = c(W = .85, B = .04, A = .07, AIAN = 0, NHPI = 0, MULT = .02, OTH = .01, UNK = .01, hisp = .01),
    EU    = c(W = .90, B = .03, A = .03, AIAN = 0, NHPI = 0, MULT = .01, OTH = .01, UNK = .02, hisp = .02),
    EE    = c(W = .97, B = 0, A = .01, AIAN = 0, NHPI = 0, MULT = 0, OTH = .01, UNK = .01, hisp = 0),
    ASIA  = c(W = .01, B = 0, A = .98, AIAN = 0, NHPI = 0, MULT = 0, OTH = .005, UNK = .005, hisp = 0),
    JP    = c(W = 0, B = 0, A = 1, AIAN = 0, NHPI = 0, MULT = 0, OTH = 0, UNK = 0, hisp = 0),
    CN    = c(W = 0, B = 0, A = 1, AIAN = 0, NHPI = 0, MULT = 0, OTH = 0, UNK = 0, hisp = 0),
    SA    = c(W = 0, B = 0, A = .97, AIAN = 0, NHPI = 0, MULT = 0, OTH = .02, UNK = .01, hisp = 0),
    LATAM = c(W = .50, B = .07, A = 0, AIAN = .08, NHPI = 0, MULT = .20, OTH = .13, UNK = .02, hisp = .88),
    AFR   = c(W = .02, B = .95, A = 0, AIAN = 0, NHPI = 0, MULT = .01, OTH = .01, UNK = .01, hisp = 0),
    COD   = c(W = 0, B = 1, A = 0, AIAN = 0, NHPI = 0, MULT = 0, OTH = 0, UNK = 0, hisp = 0),
    MENA  = c(W = .88, B = .03, A = .03, AIAN = 0, NHPI = 0, MULT = .01, OTH = .04, UNK = .01, hisp = 0),
    OCE   = c(W = .80, B = .01, A = .10, AIAN = 0, NHPI = .03, MULT = .02, OTH = .03, UNK = .01, hisp = .01)
  )
  m
}

region_presets <- function() {
  c(
    GLOBAL = "NA:.25,EU:.35,EE:.12,ASIA:.15,LATAM:.10,OCE:.03",
    GLOBAL_ASIA = "NA:.15,EU:.25,EE:.10,ASIA:.35,LATAM:.10,OCE:.05",
    NA_EU = "NA:.45,EU:.45,EE:.05,OCE:.05"
  )
}

resolve_regions <- function(x) {
  p <- region_presets()
  mix <- parse_mix(if (x %in% names(p)) p[[x]] else x)
  names(mix)[names(mix) == "NA"] <- "NAM" # "NA" (North America) in the reference strings
  unknown <- setdiff(names(mix), names(region_countries()))
  if (length(unknown)) stop("Unknown region(s): ", toString(unknown))
  normalise(mix)
}

# Expected race/ethnicity mix of a study from its regions (or an explicit override)
study_race_mix <- function(regions, override = "") {
  rr <- region_race()
  mix <- colSums(rr[names(regions), , drop = FALSE] * regions)
  ov <- parse_mix(override)
  if (length(ov)) {
    races <- setdiff(colnames(rr), "hisp")
    r <- stats::setNames(rep(0, length(races)), races)
    r[intersect(names(ov), races)] <- ov[intersect(names(ov), races)]
    mix[races] <- normalise(r)
    if ("hisp" %in% names(ov)) mix[["hisp"]] <- ov[["hisp"]]
  }
  mix
}

# ---- Catalog --------------------------------------------------------------------------------
#' Build the study catalog
#' @param n number of studies
#' @param seed catalog seed (same seed -> same catalog)
build_study_catalog <- function(n = 1000L, seed = 20250611L) {
  refs <- reference_trials()
  lib <- endpoint_library()
  bad <- setdiff(unique(c(refs$primary, unlist(lapply(refs$secondary, split_list)))), lib$key)
  if (length(bad)) stop("Unknown endpoint keys in reference_trials(): ", toString(bad))
  nr <- nrow(refs)
  with_seed(seed, {
    # every reference at least once (variant 0 = the reference design), then variants
    order_idx <- c(sample(nr), sample(rep(seq_len(nr), ceiling(n / nr) + 1)))[seq_len(n)]
    variant <- stats::ave(seq_along(order_idx), order_idx, FUN = seq_along) - 1L
    rows <- lapply(seq_len(n), function(i) {
      make_study_spec(refs[order_idx[i], ], variant = variant[i], index = i, lib = lib, catalog_seed = seed)
    })
  })
  # rows are named lists: assemble column-wise (fast)
  cols <- names(rows[[1]])
  cat <- as.data.frame(stats::setNames(lapply(cols, function(k) unlist(lapply(rows, `[[`, k), use.names = FALSE)), cols),
                       stringsAsFactors = FALSE)
  cat
}

make_study_spec <- function(ref, variant, index, lib, catalog_seed) {
  v <- variant > 0
  study_id <- sprintf("LMS-%04d", index)
  phase <- ref$phase
  early <- grepl("^1", phase)
  design <- ref$design

  # ---- arms --------------------------------------------------------------------------------------
  arms <- split_list(ref$arms, ";")
  ctrl_flag <- startsWith(arms, "*")
  arms <- sub("^\\*", "", arms)
  ratio <- as.numeric(strsplit(ref$ratio, ":", fixed = TRUE)[[1]])
  if (length(ratio) != length(arms)) stop("Ratio/arms mismatch for ", ref$based_on)
  fixed_design <- grepl("crossover|platform|fixed-sequence|factorial|basket|umbrella", design)
  if (v && !fixed_design && length(arms) >= 3 && stats::runif(1) < 0.12) {
    drop <- sample(which(!ctrl_flag), 1)
    arms <- arms[-drop]; ratio <- ratio[-drop]; ctrl_flag <- ctrl_flag[-drop]
  } else if (v && !fixed_design && length(arms) >= 2 && length(arms) <= 4 && stats::runif(1) < 0.10) {
    src <- which(!ctrl_flag)[1]
    lab <- arms[src]
    m <- regmatches(lab, regexpr("[0-9]+(\\.[0-9]+)?(?=\\s*(mg|ug|mg/kg|g/day))", lab, perl = TRUE))
    new <- if (length(m)) sub(m, format(as.numeric(m) / 2, drop0trailing = TRUE), lab, fixed = TRUE) else paste(lab, "(reduced dose)")
    arms <- append(arms, new, after = src); ratio <- append(ratio, ratio[src], after = src)
    ctrl_flag <- append(ctrl_flag, FALSE, after = src)
  }
  n_arms <- length(arms)
  control_arm <- if (any(ctrl_flag)) arms[ctrl_flag][1] else NA_character_
  ratio_txt <- paste(format(ratio, drop0trailing = TRUE, trim = TRUE), collapse = ":")

  # ---- size and duration -----------------------------------------------------------------------
  n <- ref$n
  if (v) n <- round(n * exp(stats::rnorm(1, 0, 0.4)))
  n <- max(if (early) 12 else if (n_arms == 1) 20 else 30, n, n_arms * 4)
  tx <- ref$tx
  fu <- ref$fu
  if (v) {
    f <- exp(stats::rnorm(1, 0, 0.25))
    tx <- signif(tx * f, 2)
    fu <- signif(max(fu * f, tx / 4.345), 2)
  }
  fu <- max(fu, tx / 4.345)

  # ---- regions, countries, race -----------------------------------------------------------------
  regions <- resolve_regions(ref$regions)
  if (v && length(regions) > 1) {
    g <- stats::rgamma(length(regions), shape = 30 * regions + 0.5)
    regions[] <- normalise(g)
    regions <- normalise(regions[regions >= 0.02])
  }
  pools <- region_countries()
  n_countries <- if (early) 1L else as.integer(clamp(round(sqrt(n) / 1.6), 1, 90))
  if (grepl("single site", ref$indication)) n_countries <- 1L
  per_region <- allocate(regions, max(n_countries, length(regions)))
  per_region[] <- pmax(1L, per_region)
  countries <- unlist(lapply(names(per_region), function(r) {
    pool <- pools[[r]]
    k <- min(per_region[[r]], length(pool))
    if (v && length(pool) > k) c(pool[1], sample(pool[-1], k - 1)) [seq_len(k)] else pool[seq_len(k)]
  }))
  countries <- unique(countries)
  n_sites <- if (early) sample(1:2, 1) else max(length(countries), round(n / stats::runif(1, 8, 30)))

  race <- study_race_mix(regions, ref$race)
  if (v) {
    rc <- setdiff(names(race), "hisp")
    race[rc] <- normalise(stats::rgamma(length(rc), shape = 60 * race[rc] + 0.01))  # race[rc] keeps the names
    race[["hisp"]] <- clamp(race[["hisp"]] * exp(stats::rnorm(1, 0, 0.2)), 0, 0.95)
  }

  # ---- demographics ---------------------------------------------------------------------------------
  age_mean <- ref$age_mean; age_sd <- ref$age_sd; age_min <- ref$age_min; age_max <- ref$age_max
  if (v) {
    age_mean <- clamp(age_mean + stats::rnorm(1, 0, max(0.05, age_sd * 0.12)), age_min + 0.2 * age_sd, age_max - 0.2 * age_sd)
    age_sd <- age_sd * exp(stats::rnorm(1, 0, 0.08))
  }
  female <- ref$female
  if (v && female > 0.02 && female < 0.98) female <- clamp(female + stats::rnorm(1, 0, 0.03), 0.02, 0.98)
  # expected share of a truncated normal age distribution between lo and hi
  pn <- function(x) stats::pnorm((x - age_mean) / age_sd)
  tot <- pn(age_max) - pn(age_min)
  band <- function(lo, hi) {
    lo <- max(lo, age_min); hi <- min(hi, age_max)
    if (hi <= lo || tot <= 0) 0 else clamp((pn(hi) - pn(lo)) / tot, 0, 1)
  }
  pct_u18 <- band(-Inf, 18); pct_18_64 <- band(18, 65); pct_65 <- band(65, Inf); pct_75 <- band(75, Inf)

  # ---- endpoints -------------------------------------------------------------------------------------
  prim <- lib[ref$primary, ]
  sec_keys <- split_list(ref$secondary, ",")
  if (v && stats::runif(1) < 0.3) {
    pool <- area_secondary_pool(ref$area)
    extra <- setdiff(pool, c(ref$primary, sec_keys))
    if (length(extra)) sec_keys <- c(sec_keys, sample(extra, 1))
  }
  sec <- lib[sec_keys, , drop = FALSE]
  all_ep <- rbind(prim, sec)
  pro <- unique(c(all_ep$key[all_ep$dataset == "ADQS"]))

  # ---- datasets -------------------------------------------------------------------------------------
  conv <- sample_conventions(ref, n)
  vaccine <- ref$area == "Vaccines"
  ds <- c("ADSL", "ADAE")
  minimal <- !early && grepl("^2", phase) && stats::runif(1) < 0.10
  if (!minimal) {
    if (stats::runif(1) < 0.90) ds <- c(ds, "ADCM")
    if (stats::runif(1) < 0.80) ds <- c(ds, "ADMH")
    if (stats::runif(1) < 0.85) ds <- c(ds, "ADEX")
    if (stats::runif(1) < (if (vaccine) 0.4 else 0.95)) ds <- c(ds, "ADLB")
    if (stats::runif(1) < (if (vaccine) 0.6 else 0.95)) ds <- c(ds, "ADVS")
    p_eg <- if (early) 1 else if (ref$area %in% c("Oncology", "Cardiology", "Psychiatry")) 0.6 else 0.3
    if (stats::runif(1) < p_eg) ds <- c(ds, "ADEG")
    if (!early && grepl("3", phase) && stats::runif(1) < 0.4) pro <- unique(c(pro, "EQ5D"))
    if (vaccine) ds <- c(ds, "ADCE")
    if (stats::runif(1) < 0.15) ds <- c(ds, "ADDV")
    if ((early || grepl("^2", phase)) && stats::runif(1) < 0.5) ds <- c(ds, "ADPC", "ADPP")
  }
  ds <- c(ds, all_ep$dataset)
  if (length(pro)) ds <- c(ds, "ADQS")
  if (any(all_ep$type == "pk")) ds <- c(ds, "ADPC", "ADPP")
  ds <- unique(ds)
  ds_order <- c("ADSL", "ADAE", "ADTTE", "ADRS", "ADLB", "ADVS", "ADEG", "ADQS", "ADEFF", "ADOE", "ADCM", "ADMH", "ADEX", "ADPC", "ADPP", "ADCE", "ADDV")
  ds <- ds_order[ds_order %in% ds]

  lab_n <- if (!"ADLB" %in% ds) 0L else if (early) sample(24:34, 1) else if (grepl("^2", phase)) sample(14:26, 1) else sample(8:26, 1)
  lab_params <- if (lab_n) choose_lab_params(ref$area, lab_n, all_ep) else character(0)

  # ---- visits ----------------------------------------------------------------------------------------
  visit_weeks <- visit_schedule(tx, ref$area, early)

  # ---- diversity -------------------------------------------------------------------------------------
  races <- c("W", "B", "A", "AIAN", "NHPI", "MULT", "OTH")
  known <- normalise(race[races])
  race_simpson <- 1 - sum(known^2)
  race_shannon <- -sum(ifelse(known > 0, known * log(known), 0))
  geo_simpson <- 1 - sum(regions^2)
  sex_specific <- ref$population %in% c("women", "men", "pregnant") || ref$female %in% c(0, 1)
  # single-sex populations by design: sex balance is not meaningful (neutral 0.5 in the score)
  sex_balance <- if (sex_specific) NA_real_ else 1 - abs(female - 0.5) * 2
  older <- if (ref$population %in% c("pediatric", "infant", "adolescent", "pregnant")) NA_real_ else min(pct_65 / 0.30, 1)
  score <- 100 * (0.35 * race_simpson / (1 - 1 / 7) + 0.15 * min(race[["hisp"]] / 0.185, 1) + 0.20 * (if (is.na(sex_balance)) 0.5 else sex_balance) +
                    0.15 * geo_simpson / (1 - 1 / 9) + 0.15 * (if (is.na(older)) 0.5 else older))
  outcome_scale <- c(positive = 1, mixed = 0.5, negative = 0, na = 0.3)[[ref$outcome]]

  c(list(
    study_id = study_id,
    studyid_code = gsub("-", "", study_id),
    study_name = if (v) sprintf("%s (variant %d)", ref$based_on, variant) else sprintf("%s (reference design)", ref$based_on),
    based_on = ref$based_on,
    reference_type = ref$ref_type,
    variant = as.integer(variant),
    reference_values = "approximate (public literature, not verified)",
    therapeutic_area = ref$area,
    sub_area = ref$sub_area,
    indication = ref$indication,
    population_type = ref$population,
    phase = phase,
    design = design,
    randomized = !(design %in% c("single-arm", "fixed-sequence", "parallel (non-randomised)", "parallel (age cohorts)")) && n_arms > 1,
    blinding = ref$blinding,
    control_type = ref$control,
    n_arms = as.integer(n_arms),
    arm_labels = paste(arms, collapse = "; "),
    control_arm = control_arm,
    allocation_ratio = ratio_txt,
    n_patients = as.integer(n),
    n_countries = length(countries),
    n_sites = as.integer(n_sites),
    countries = paste(countries, collapse = ";"),
    regions = format_mix(regions),
    treatment_weeks = tx,
    study_duration_months = fu,
    n_scheduled_visits = length(visit_weeks),
    visit_weeks = paste(visit_weeks, collapse = ";"),
    study_start_year = sample(2003:2025, 1),
    age_unit = if (ref$population == "infant") "MONTHS" else "YEARS",
    age_mean = round(age_mean, 2), age_sd = round(age_sd, 2), age_min = age_min, age_max = age_max,
    age_median = round(age_mean, 1),
    pct_age_under_18 = round(pct_u18, 3), pct_age_18_64 = round(pct_18_64, 3),
    pct_age_65_plus = round(pct_65, 3), pct_age_75_plus = round(pct_75, 3),
    pct_female = round(female, 3), pct_male = round(1 - female, 3),
    pct_white = round(race[["W"]], 3), pct_black = round(race[["B"]], 3), pct_asian = round(race[["A"]], 3),
    pct_aian = round(race[["AIAN"]], 3), pct_nhpi = round(race[["NHPI"]], 3), pct_multiple = round(race[["MULT"]], 3),
    pct_other_race = round(race[["OTH"]], 3), pct_race_not_reported = round(race[["UNK"]], 3),
    pct_hispanic = round(race[["hisp"]], 3),
    race_simpson_index = round(race_simpson, 3),
    race_shannon_index = round(race_shannon, 3),
    geo_simpson_index = round(geo_simpson, 3),
    sex_balance_index = round(sex_balance, 3),
    diversity_score = round(score, 1),
    diversity_category = as.character(cut(score, c(-Inf, 35, 60, Inf), labels = c("low", "moderate", "high"), right = FALSE)),
    flag_women_underrepresented = !sex_specific && female < 0.35,
    flag_older_underrepresented = !is.na(older) && pct_65 < 0.20,
    flag_low_race_diversity = race_simpson < 0.20,
    primary_endpoint_key = prim$key,
    primary_endpoint = prim$param,
    primary_endpoint_type = prim$type,
    primary_paramcd = prim$paramcd,
    primary_dataset = prim$dataset,
    primary_timepoint = if (prim$type %in% c("tte")) "event-driven" else if (prim$type %in% c("pk", "safety")) "study period" else sprintf("Week %s", max(visit_weeks)),
    expected_effect = outcome_scale,
    reported_outcome = ref$outcome,
    secondary_endpoint_keys = paste(sec$key, collapse = ";"),
    secondary_endpoints = paste(sec$param, collapse = "; "),
    n_secondary_endpoints = nrow(sec),
    n_tte_endpoints = sum(all_ep$type == "tte"),
    n_response_endpoints = sum(all_ep$type %in% c("bor", "bin")),
    n_continuous_endpoints = sum(all_ep$type == "cont"),
    pro_instruments = paste(pro, collapse = ";"),
    has_pro = length(pro) > 0,
    datasets_used = paste(ds, collapse = ";"),
    n_datasets = length(ds),
    uses_ADAE = "ADAE" %in% ds, uses_ADTTE = "ADTTE" %in% ds, uses_ADRS = "ADRS" %in% ds, uses_ADLB = "ADLB" %in% ds,
    uses_ADVS = "ADVS" %in% ds, uses_ADEG = "ADEG" %in% ds, uses_ADQS = "ADQS" %in% ds, uses_ADEFF = "ADEFF" %in% ds,
    uses_ADOE = "ADOE" %in% ds, uses_ADCM = "ADCM" %in% ds, uses_ADMH = "ADMH" %in% ds, uses_ADEX = "ADEX" %in% ds,
    uses_ADPC = "ADPC" %in% ds, uses_ADPP = "ADPP" %in% ds, uses_ADCE = "ADCE" %in% ds, uses_ADDV = "ADDV" %in% ds,
    lab_n_params = as.integer(lab_n),
    lab_params = paste(lab_params, collapse = ";")),
    as.list(conv),
    list(gen_seed = seed_from(study_id, catalog_seed))
  )
}

area_secondary_pool <- function(area) {
  switch(area,
    Oncology = c("OS", "PFS", "ORR", "DOR", "QLQC30"),
    Cardiology = c("OS", "CVDEATH", "HFHOSP", "KCCQ", "SYSBP", "LDLC"),
    Metabolic = c("WEIGHT", "HBA1C", "LDLC", "SYSBP", "SF36"),
    Nephrology = c("EGFR", "UACR", "OS"),
    Neurology = c("EDSS", "PHQ9", "SF36"),
    Psychiatry = c("PHQ9", "SF36"),
    Immunology = c("HAQDI", "DAS28CRP", "SF36"),
    Dermatology = c("DLQI", "PRNRS"),
    Gastroenterology = c("MAYO", "SF36"),
    Respiratory = c("FEV1", "SGRQ", "ACQ6"),
    Haematology = c("HGB", "SF36"),
    Ophthalmology = c("CST"),
    c("SF36")
  )
}

# Lab parameter pool: PARAMCD|PARAM|unit|mean|sd|lo|hi|category
lab_pool <- function() {
  txt <- "
ALT|Alanine Aminotransferase (U/L)|U/L|25|12|7|40|CHEMISTRY
AST|Aspartate Aminotransferase (U/L)|U/L|24|10|10|40|CHEMISTRY
ALP|Alkaline Phosphatase (U/L)|U/L|80|25|40|130|CHEMISTRY
BILI|Bilirubin (umol/L)|umol/L|10|5|3|21|CHEMISTRY
ALB|Albumin (g/L)|g/L|42|4|35|50|CHEMISTRY
CREAT|Creatinine (umol/L)|umol/L|80|20|53|106|CHEMISTRY
BUN|Blood Urea Nitrogen (mmol/L)|mmol/L|5.5|1.5|2.5|7.1|CHEMISTRY
SODIUM|Sodium (mmol/L)|mmol/L|140|3|135|145|CHEMISTRY
K|Potassium (mmol/L)|mmol/L|4.3|0.4|3.5|5.1|CHEMISTRY
CL|Chloride (mmol/L)|mmol/L|102|3|98|107|CHEMISTRY
CA|Calcium (mmol/L)|mmol/L|2.35|0.1|2.15|2.55|CHEMISTRY
GLUC|Glucose (mmol/L)|mmol/L|5.6|1.2|3.9|6.1|CHEMISTRY
CHOL|Cholesterol (mmol/L)|mmol/L|5|1|3|5.2|CHEMISTRY
HDLC|HDL Cholesterol (mmol/L)|mmol/L|1.3|0.3|1|2|CHEMISTRY
TRIG|Triglycerides (mmol/L)|mmol/L|1.6|0.8|0.5|1.7|CHEMISTRY
CRP|C-Reactive Protein (mg/L)|mg/L|4|4|0|10|CHEMISTRY
CK|Creatine Kinase (U/L)|U/L|120|60|30|200|CHEMISTRY
LIPASE|Lipase (U/L)|U/L|35|15|13|60|CHEMISTRY
TSH|Thyrotropin (mIU/L)|mIU/L|2|1|0.4|4|CHEMISTRY
TROPT|Troponin T (ng/L)|ng/L|8|5|0|14|CHEMISTRY
FERRITIN|Ferritin (ug/L)|ug/L|120|80|30|300|CHEMISTRY
HGB|Hemoglobin (g/L)|g/L|135|15|120|170|HEMATOLOGY
HCT|Hematocrit (%)|%|41|4|36|50|HEMATOLOGY
WBC|Leukocytes (10^9/L)|10^9/L|6.5|2|4|11|HEMATOLOGY
NEUT|Neutrophils (10^9/L)|10^9/L|4|1.5|1.8|7.5|HEMATOLOGY
LYMPH|Lymphocytes (10^9/L)|10^9/L|1.9|0.6|1|4|HEMATOLOGY
EOS|Eosinophils (10^9/L)|10^9/L|0.25|0.15|0|0.5|HEMATOLOGY
PLAT|Platelets (10^9/L)|10^9/L|250|60|150|400|HEMATOLOGY
INR|Prothrombin Intl. Normalized Ratio|RATIO|1|0.1|0.8|1.2|COAGULATION
IGG|Immunoglobulin G (g/L)|g/L|10|2.5|7|16|IMMUNOLOGY
UPROT|Urine Protein (g/L)|g/L|0.1|0.1|0|0.15|URINALYSIS
UPH|Urine pH|pH|6|0.7|4.5|8|URINALYSIS
"
  utils::read.table(text = txt, sep = "|", header = FALSE, stringsAsFactors = FALSE, quote = "", strip.white = TRUE,
                    col.names = c("paramcd", "param", "unit", "mean", "sd", "lo", "hi", "category"))
}

choose_lab_params <- function(area, k, endpoints) {
  pool <- lab_pool()
  ep <- endpoints$paramcd[endpoints$dataset == "ADLB"]
  core <- c("ALT", "AST", "ALP", "BILI", "CREAT", "HGB", "WBC", "PLAT", "NEUT", "SODIUM", "K", "GLUC")
  focus <- switch(area,
    Oncology = c("LYMPH", "ALB", "LIPASE", "TSH", "CA"),
    Cardiology = c("TROPT", "CHOL", "HDLC", "TRIG", "CK", "INR"),
    Metabolic = c("CHOL", "HDLC", "TRIG", "LIPASE", "CK"),
    Nephrology = c("BUN", "ALB", "UPROT", "CA"),
    Immunology = c("CRP", "LYMPH", "IGG", "CK"),
    Haematology = c("FERRITIN", "HCT", "INR"),
    Respiratory = c("EOS", "CRP"),
    c("CRP", "ALB", "CK")
  )
  order_pool <- unique(c(core, focus, sample(pool$paramcd)))
  chosen <- utils::head(setdiff(order_pool, ep), max(0, k - length(ep)))
  unique(c(ep, chosen))
}

visit_schedule <- function(tx_weeks, area, early) {
  if (early) return(c(1, 2, 4)[c(1, 2, 4) <= max(1, tx_weeks)])
  tx <- max(1, round(tx_weeks))
  if (tx <= 2) return(unique(c(1, 2)[c(1, 2) <= max(1, tx)]))
  w <- c(2, 4, 8, 12, 16, 24, seq(36, 520, by = 12))
  if (area == "Oncology") w <- c(3, 6, 9, 12, 18, 24, seq(36, 520, by = 12))
  w <- w[w <= tx]
  if (!tx %in% w) w <- c(w, tx)
  if (length(w) > 14) w <- w[unique(round(seq(1, length(w), length.out = 14)))]
  sort(unique(w))
}

# ---- Data conventions (the sponsor habits that stress the importer) ---------------------------------
sample_conventions <- function(ref, n) {
  pick <- function(p) sample(names(p), 1, prob = p)
  onc <- ref$area == "Oncology"
  data.frame(
    conv_file_case = pick(c(lower = .70, upper = .20, adam_suffix = .10)),
    conv_folder_extras = pick(c(none = .45, sas_ecosystem = .30, sdtm_alongside = .10, old_versions = .10, office_files = .05)),
    conv_char_missing = pick(c(blank = .6, na = .4)),
    conv_factor_columns = pick(c(character = .7, factor = .3)),
    conv_labels = pick(c(yes = .85, no = .15)),
    conv_ae_grade = if (onc) pick(c(AETOXGR = .75, AETOXGR_and_AESEV = .15, AETOXGR_numeric = .05, AETOXGR_text = .05))
                    else pick(c(AESEV = .70, AESEV_and_AETOXGR = .15, AESEV_mixed_case = .10, AETOXGR_numeric = .05)),
    conv_aerel = pick(c(Y_N = .40, RELATED_NOT_RELATED = .35, five_point = .20, Yes_No = .05)),
    conv_aeser = pick(c(Y_N = .95, Yes_No = .05)),
    conv_trtemfl = pick(c(all_emergent = .5, includes_pre_treatment = .5)),
    conv_response_coding = pick(c(Y_N = .35, RESPONDER_upper = .20, Responder_mixed = .15, YES_NO = .20, numeric_only = .10)),
    conv_response_records = pick(c(primary_visit_only = .6, every_visit = .4)),
    conv_bor_paramcd = pick(c(BESRSPI = .3, BOR = .4, BESTRESP = .15, by_visit_only = .15)),
    conv_visit_names = if (onc) pick(c(cycle = .6, week_upper = .3, visit_number = .1))
                       else pick(c(week_upper = .55, week_mixed = .15, visit_number = .10, day_number = .10, month = .10)),
    conv_baseline_name = pick(c(BASELINE = .7, Baseline = .1, DAY_1 = .1, SCREENING = .1)),
    conv_avisitn = pick(c(present = .8, absent = .2)),
    conv_dtype = pick(c(none = .7, locf_rows = .3)),
    conv_tte_unit = pick(c(DAYS = .8, MONTHS = .1, WEEKS = .05, missing_avalu = .05)),
    conv_cnsr_type = pick(c(numeric = .9, character = .1)),
    conv_country = pick(c(iso3 = .85, name = .15)),
    conv_itt_flag = pick(c(ITTFL = .75, FASFL_only = .15, MITTFL_only = .05, ITTFL_and_FASFL = .05)),
    conv_saffl = pick(c(present = .95, absent = .05)),
    conv_encoding = pick(c(ascii = .7, utf8 = .3)),
    conv_agegr1 = pick(c(absent = .4, present_65 = .3, present_custom = .3)),
    conv_arm_label = pick(c(descriptive = .60, coded_prefix = .25, upper = .15)),
    conv_id_format = pick(c(study_site_subject = .6, site_subject = .2, numeric_like = .2)),
    conv_dates = pick(c(date = .7, datetime = .3)),
    conv_long_text = pick(c(no = .8, yes = .2)),
    conv_qs_items = pick(c(totals_only = .6, items_and_totals = .4)),
    stringsAsFactors = FALSE
  )
}

# ---- Dictionary ---------------------------------------------------------------------------------
catalog_dictionary <- function(cat) {
  d <- c(
    study_id = "Catalog identifier (LMS-0001 ... LMS-1000)",
    studyid_code = "STUDYID value used in the generated datasets",
    study_name = "Readable name: the real trial it is based on, reference design or variant number",
    based_on = "Real trial (or study-type archetype) the study is based on",
    reference_type = "trial = a real, publicly reported trial; archetype = a common study type (FIH, BE, TQT, basket, ...)",
    variant = "0 = the reference design as approximated; 1+ = perturbed variant (size, duration, arms, regions, demographics)",
    reference_values = "Provenance warning: design values are approximations, not a curated registry extract",
    therapeutic_area = "Therapeutic area", sub_area = "Sub-area", indication = "Indication / population description",
    population_type = "adult, elderly, pediatric, infant, adolescent, women, men, pregnant or healthy volunteers",
    phase = "Clinical phase", design = "Design (parallel, crossover, factorial, single-arm, dose-escalation, platform, ...)",
    randomized = "Randomised allocation?", blinding = "Blinding / masking", control_type = "Control (placebo, active, soc, sham, dose, none, ...)",
    n_arms = "Number of arms (treatment groups, sequences or cohorts)", arm_labels = "Arm labels ('; '-separated)",
    control_arm = "The control / comparator arm (NA when none)", allocation_ratio = "Allocation ratio in arm order",
    n_patients = "Planned number of participants", n_countries = "Number of countries", n_sites = "Number of sites",
    countries = "Countries (ISO 3166 alpha-3, ';'-separated)", regions = "Region mix (share of participants)",
    treatment_weeks = "Treatment duration (weeks)", study_duration_months = "Study duration incl. follow-up (months)",
    n_scheduled_visits = "Number of scheduled post-baseline visits", visit_weeks = "Scheduled visit weeks",
    study_start_year = "Synthetic start year (not the real trial's)",
    age_unit = "Unit of AGE in the generated ADSL (MONTHS for infant studies)",
    age_mean = "Mean age (years)", age_sd = "SD of age (years)", age_min = "Minimum age (years)", age_max = "Maximum age (years)",
    age_median = "Approximate median age (years)",
    pct_age_under_18 = "Expected share under 18", pct_age_18_64 = "Expected share 18-64", pct_age_65_plus = "Expected share 65+",
    pct_age_75_plus = "Expected share 75+", pct_female = "Share of women", pct_male = "Share of men",
    pct_white = "Race: White", pct_black = "Race: Black or African American", pct_asian = "Race: Asian",
    pct_aian = "Race: American Indian or Alaska Native", pct_nhpi = "Race: Native Hawaiian or Other Pacific Islander",
    pct_multiple = "Race: Multiple", pct_other_race = "Race: Other", pct_race_not_reported = "Race: not reported",
    pct_hispanic = "Ethnicity: Hispanic or Latino",
    race_simpson_index = "Gini-Simpson diversity of race (1 - sum p^2; max 0.857 for 7 groups)",
    race_shannon_index = "Shannon entropy of race (natural log)", geo_simpson_index = "Gini-Simpson diversity of regions",
    sex_balance_index = "1 - |share of women - 0.5| x 2 (1 = balanced; NA for single-sex populations by design)",
    diversity_score = paste("Suite-defined 0-100 heuristic (not a regulatory metric): 35% race diversity, 15% Hispanic",
                            "representation (vs 18.5%), 20% sex balance (neutral 0.5 for single-sex populations), 15% geographic diversity, 15% representation of 65+ (vs 30%)"),
    diversity_category = "low (<35), moderate (35-60), high (>=60)",
    flag_women_underrepresented = "Women <35% in a study that is not sex-specific",
    flag_older_underrepresented = "65+ <20% in an adult study", flag_low_race_diversity = "Race Gini-Simpson <0.20",
    primary_endpoint_key = "Endpoint key (endpoint_library())", primary_endpoint = "Primary endpoint",
    primary_endpoint_type = "tte, bor, bin, cont, count, pk or safety", primary_paramcd = "PARAMCD of the primary endpoint",
    primary_dataset = "ADaM dataset holding the primary endpoint", primary_timepoint = "Primary analysis timepoint",
    expected_effect = "Scale of the simulated treatment effect (1 positive, 0.5 mixed, 0 negative)",
    reported_outcome = "Reported result of the reference trial (approximate)",
    secondary_endpoint_keys = "Secondary endpoint keys", secondary_endpoints = "Secondary endpoints",
    n_secondary_endpoints = "Number of secondary endpoints", n_tte_endpoints = "Time-to-event endpoints",
    n_response_endpoints = "Response endpoints", n_continuous_endpoints = "Continuous endpoints",
    pro_instruments = "Patient-reported / clinician-rated instruments (ADQS)", has_pro = "Any ADQS instrument?",
    datasets_used = "ADaM datasets generated for the study", n_datasets = "Number of datasets",
    lab_n_params = "Number of lab parameters in ADLB", lab_params = "Lab PARAMCDs",
    conv_file_case = "File names: lower (adsl.ext), upper (ADSL.ext) or adam_suffix (adsl_adam.ext)",
    conv_folder_extras = "Other files in the delivery folder: SAS ecosystem (formats catalog, define.xml, logs), SDTM, old versions, office files",
    conv_char_missing = "Missing character values as blanks (SAS habit) or NA (parquet only; SAS always blank)",
    conv_factor_columns = "Character columns stored as factors (parquet only; SAS has no factors)",
    conv_labels = "Variable labels present?",
    conv_ae_grade = "AE intensity: AETOXGR (CTCAE grade), AESEV (severity), both, numeric, text ('GRADE 3') or mixed case",
    conv_aerel = "AEREL coding: Y/N, RELATED/NOT RELATED, 5-point (NOT/UNLIKELY/POSSIBLY/PROBABLY/DEFINITELY RELATED) or Yes/No",
    conv_aeser = "AESER coding: Y/N or Yes/No", conv_trtemfl = "ADAE includes pre-treatment events (TRTEMFL blank)?",
    conv_response_coding = "Responder AVALC: Y/N, RESPONDER, Responder, YES/NO or numeric only (AVAL 1/0, AVALC blank)",
    conv_response_records = "Responder records only at the primary visit, or at every visit",
    conv_bor_paramcd = "Best overall response PARAMCD (BESRSPI, BOR, BESTRESP) or by-visit responses only",
    conv_visit_names = "AVISIT naming: WEEK n, Week n, VISIT k, DAY d, MONTH m or CYCLE c DAY 1",
    conv_baseline_name = "Baseline visit name", conv_avisitn = "AVISITN present?", conv_dtype = "Derived LOCF records (DTYPE)?",
    conv_tte_unit = "ADTTE AVALU: DAYS, MONTHS, WEEKS or missing (AVAL in days)", conv_cnsr_type = "CNSR numeric or character",
    conv_country = "COUNTRY as ISO3 code or full name", conv_itt_flag = "Efficacy population flag: ITTFL, FASFL, MITTFL",
    conv_saffl = "SAFFL present?", conv_encoding = "ascii, or utf8 text (accents, micro sign, >= symbols)",
    conv_agegr1 = "AGEGR1 absent, present (<65/>=65) or sponsor-specific bands", conv_arm_label = "ARM labels: descriptive, coded prefix (A: ...) or upper case",
    conv_id_format = "USUBJID format", conv_dates = "Dates as Date or datetime", conv_long_text = "Long verbatim AE terms (up to 200 characters)?",
    conv_qs_items = "ADQS with totals only or item-level records too",
    gen_seed = "Seed used by the data generator for this study"
  )
  uses <- grep("^uses_", names(cat), value = TRUE)
  d[uses] <- paste("Dataset", sub("^uses_", "", uses), "generated?")
  group <- ifelse(grepl("^conv_", names(cat)), "data conventions",
           ifelse(grepl("^(pct_|age_|race_|geo_|sex_|diversity|flag_)", names(cat)), "population & diversity",
           ifelse(grepl("endpoint|paramcd|primary|secondary|pro_|has_pro|expected_effect|reported_outcome", names(cat)), "endpoints",
           ifelse(grepl("^uses_|datasets|lab_", names(cat)), "datasets",
           ifelse(grepl("arm|allocation|design|phase|blinding|control|randomized|n_patients|countries|regions|sites|weeks|months|visit|start_year", names(cat)), "design", "identification")))))
  data.frame(column = names(cat), group = group, type = vapply(cat, function(x) class(x)[1], ""),
             description = unname(d[names(cat)] %||% NA_character_), stringsAsFactors = FALSE)
}

write_catalog <- function(cat, dir) {
  need_pkgs("arrow", "writing the catalog")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(dir, "lumen_study_catalog.parquet")
  arrow::write_parquet(cat, path)
  dict <- catalog_dictionary(cat)
  md <- c(
    "# Lumen study catalog - data dictionary", "",
    sprintf("%d studies, %d columns. Generated by `import-suite/R/catalog.R` (`build_study_catalog()`).", nrow(cat), ncol(cat)), "",
    "> Every study is **synthetic**. `based_on` names the real trial (or study-type archetype) it was modelled on;",
    "> the design values of the real trials are approximations from the public literature, not a registry extract.", "",
    md_table(dict[, c("column", "group", "type", "description")]), ""
  )
  writeLines(enc2utf8(md), file.path(dir, "catalog_dictionary.md"), useBytes = TRUE)
  invisible(path)
}

read_catalog <- function(path) {
  need_pkgs("arrow", "reading the catalog")
  as.data.frame(arrow::read_parquet(path))
}
