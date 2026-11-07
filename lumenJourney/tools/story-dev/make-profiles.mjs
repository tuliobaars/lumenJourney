// Source of inst/story/profiles.json (the disease areas): edit here, then run
//   node tools/story-dev/make-profiles.mjs
// It validates the specifications (countries, arms and ranks, effect keys, AE
// names) and writes the JSON with \u escapes (ASCII only).
import { writeFileSync } from "node:fs";
const GI = "Gastrointestinal disorders", GEN = "General disorders and administration site conditions", NERV = "Nervous system disorders",
  CARD = "Cardiac disorders", VASC = "Vascular disorders", INF = "Infections and infestations", META = "Metabolism and nutrition disorders",
  SKIN = "Skin and subcutaneous tissue disorders", RESP = "Respiratory, thoracic and mediastinal disorders", BLOOD = "Blood and lymphatic system disorders",
  INV = "Investigations", INJ = "Injury, poisoning and procedural complications", PSY = "Psychiatric disorders", RENAL = "Renal and urinary disorders",
  HEP = "Hepatobiliary disorders";
const ONC_RSP = { CR: "Complete response", PR: "Partial response", SD: "Stable disease", PD: "Progressive disease", NE: "Not evaluable" };
const tte = (label, short, event, alive, died, effect, extra = {}) => ({ label, name: label, short, event, alive, died, effect, ...extra });
const acm = (effect, rate) => tte("All-cause death", "All-cause death", "death", "Still alive", "died", effect, rate ? { rate } : {});

const profiles = {
  oncology: {
    area: "Oncology", disease: "Advanced non-small cell lung cancer", phase: "Phase 3",
    design: "Randomised 2:1, double-blind, placebo-controlled", allocation: "2:1",
    title: "HORIZON-Lung", study_id: "LUM-ONC-301", id_prefix: "ONC301", drug: "Zenocitinib",
    subtitle: "Zenocitinib, an oral targeted therapy, added to chemotherapy in previously untreated advanced non-small cell lung cancer.",
    time_scale: 1, population: { age: { mean: 64, sd: 9, min: 30, max: 88 }, age_cut: 65, female: 0.36 },
    patients: 386, default_arms: 2, extend: ["Europe", "Asia-Pacific", "North America", "Latin America", "Middle East and Africa"],
    arms: [
      { key: "zeno", label: "Zenocitinib 200 mg + chemotherapy", short: "Zenocitinib", ratio: 2, rank: 2 },
      { key: "combo", label: "Zenocitinib 200 mg + ortelimab + chemotherapy", short: "Zeno + ortelimab", ratio: 2, rank: 3, like: "zeno", strength: 1.3 },
      { key: "low", label: "Zenocitinib 100 mg + chemotherapy", short: "Zenocitinib 100 mg", ratio: 2, rank: 4, like: "zeno", strength: 0.55, color: "#64D2FF" },
      { key: "pbo", label: "Placebo + chemotherapy", short: "Placebo", ratio: 1, rank: 1 }],
    reference: "pbo", focus: "zeno",
    countries: { USA: 10, CHN: 9, JPN: 9, KOR: 8, DEU: 8, FRA: 8, ESP: 8, ITA: 8, GBR: 8, CAN: 8, AUS: 8, BRA: 8 },
    vars: {
      STRATA1: { label: "Histology", levels: ["Adenocarcinoma", "Squamous cell carcinoma", "Other non-squamous"] },
      STRATA2: { label: "Brain metastases at baseline", levels: ["No brain metastases", "Brain metastases"] },
      BMRKR1: { label: "Tumour mutational burden (mut/Mb)", scale: 1, shift: 0 },
      BMRKR2: { label: "PD-L1 expression", levels: ["PD-L1 <1%", "PD-L1 1\u201349%", "PD-L1 \u226550%"] } },
    primary_endpoint: "OS",
    tte: {
      OS: tte("Overall survival", "Survival", "death", "Still alive", "died", { zeno: 1.55 }),
      PFS: tte("Progression-free survival (BICR)", "Progression-free", "disease progression or death", "Alive without progression", "progressed or died", { zeno: 1.9 }, { headline: "progression or death" }),
      EFS: tte("Time to treatment failure", "Treatment failure", "treatment failure", "Still on treatment", "had treatment failure", { zeno: 1.5 }),
      CRSD: tte("Duration of response", "Response duration", "loss of response", "Still responding", "lost their response", { zeno: 1.6 }) },
    primary_response: "BESRSPI",
    rsp: {
      BESRSPI: { rate: 0.32, name: "Objective response (RECIST 1.1)", kicker: "Objective response", title: "How tumours responded",
        sub: "Each patient\u2019s best response on scans (RECIST 1.1), from complete response (no visible tumour) to progressive disease (tumour grew). Green means the tumour shrank.",
        responded: "had a complete or partial response", journey: "Green dots are patients whose tumours shrank or disappeared on scans",
        labels: ONC_RSP, effect: { zeno: 0.4 } },
      INVET: { rate: 0.35, name: "Response at the end of induction", labels: ONC_RSP, effect: { zeno: 0.35 } } },
    ae: {
      terms: { "Headache": ["Decreased appetite", META], "Hypersensitivity": ["Rash", SKIN], "Pneumonia": ["Pneumonitis", RESP],
        "Hypotension": ["Neutropenia", BLOOD], "Cerebrovascular accident": ["Pulmonary embolism", RESP], "Myocardial infarction": ["Myocarditis", CARD] },
      effects: [
        { term: "Diarrhoea", drop: { pbo: 0.65 } }, { term: "Hypersensitivity", drop: { pbo: 0.6 } },
        { term: "Pneumonia", drop: { pbo: 0.5 } }, { term: "Hypotension", drop: { pbo: 0.35 } }] },
    meas: { ALT: { effect: { zeno: 0.4 } } },
    qs: {
      "FKSI-FWB": { label: "Global health status (EORTC QLQ-C30)", effect: { zeno: 3 } },
      "FKSI-TSE": { label: "Lung cancer symptoms (QLQ-LC13)", effect: { zeno: -2 } },
      "BFIALL": { label: "Fatigue (BFI)", effect: { zeno: 0.5 } } },
    disposition: { endpoint: "OS", endpoint_reason: "DEATH", status: { COMPLETED: 0.15, ONGOING: 0.55, DISCONTINUED: 0.3 }, reasons: { "WITHDRAWAL BY SUBJECT": 40, "ADVERSE EVENT": 20, "PHYSICIAN DECISION": 20, "LOST TO FOLLOW-UP": 15, "PROTOCOL DEVIATION": 5 }, arm_factor: { "ADVERSE EVENT": { zeno: 1.8 } } },
    showcase: [
      "Overall survival: about 35% lower risk of death on zenocitinib versus placebo.",
      "Progression-free survival and tumour response: clearly better on zenocitinib.",
      "Safety: more diarrhoea, rash, pneumonitis and liver-enzyme (ALT) increases on zenocitinib."] },

  cardiology: {
    area: "Cardiology", disease: "Chronic heart failure with reduced ejection fraction", phase: "Phase 3",
    design: "Randomised 1:1:1, double-blind, placebo-controlled, event-driven", allocation: "1:1:1",
    title: "CARDIA-HF", study_id: "LUM-CV-302", id_prefix: "CV302", drug: "Cardiorenix",
    subtitle: "Cardiorenix, a once-daily oral cardiac myosin modulator, alone or with veltagliflozin, on top of standard therapy in chronic heart failure.",
    time_scale: 0.6, population: { age: { mean: 66, sd: 10, min: 35, max: 92 }, age_cut: 65, female: 0.27 },
    patients: 373, default_arms: 3, extend: ["Europe", "North America", "Latin America", "Asia-Pacific", "Middle East and Africa"],
    arms: [
      { key: "low", label: "Cardiorenix 5 mg", short: "Cardiorenix 5 mg", ratio: 1, rank: 4, like: "cardio", strength: 0.6, color: "#64D2FF" },
      { key: "cardio", label: "Cardiorenix 10 mg", short: "Cardiorenix", ratio: 1, rank: 2 },
      { key: "combo", label: "Cardiorenix 10 mg + veltagliflozin 10 mg", short: "Cardio + velta", ratio: 1, rank: 3 },
      { key: "pbo", label: "Placebo", short: "Placebo", ratio: 1, rank: 1 }],
    reference: "pbo", focus: "cardio",
    countries: { USA: 11, DEU: 10, POL: 10, GBR: 9, ITA: 9, HUN: 9, CAN: 8, ARG: 8, JPN: 9, CHN: 8, IND: 9 },
    vars: {
      STRATA1: { label: "NYHA class at baseline", levels: ["NYHA II", "NYHA III", "NYHA IV"] },
      STRATA2: { label: "Type 2 diabetes", levels: ["No diabetes", "Type 2 diabetes"] },
      BMRKR1: { label: "NT-proBNP (pg/mL)", scale: 180, shift: 0 },
      BMRKR2: { label: "Ejection fraction", levels: ["LVEF \u226425%", "LVEF 26\u201335%", "LVEF 36\u201340%"] } },
    primary_endpoint: "PFS",
    tte: {
      PFS: tte("CV death or heart-failure hospitalisation", "CV death or HF hospitalisation", "cardiovascular death or heart-failure hospitalisation",
        "Free of CV death or HF hospitalisation", "died of a cardiovascular cause or were hospitalised for heart failure", { cardio: 1.7, combo: 2.0 }, { headline: "CV death or HF hospitalisation", rate: 0.4 }),
      OS: acm({ cardio: 1.08, combo: 1.22 }, 0.18),
      EFS: tte("First heart-failure hospitalisation", "HF hospitalisation", "heart-failure hospitalisation", "Not hospitalised for heart failure", "were hospitalised for heart failure", { cardio: 1.35, combo: 1.6 }, { headline: "HF hospitalisation", rate: 0.25 }),
      CRSD: tte("Urgent heart-failure visit", "Urgent HF visit", "an urgent heart-failure visit", "No urgent HF visit", "had an urgent heart-failure visit", { cardio: 1.2, combo: 1.3 }, { rate: 0.18 }) },
    primary_response: "BESRSPI",
    rsp: {
      BESRSPI: { rate: 0.3, name: "Change in NYHA class at week 24", kicker: "Symptoms improved", title: "How symptoms changed",
        sub: "Change in heart-failure symptoms (NYHA class) from the start of treatment to week 24. Green means patients felt better.",
        responded: "improved by at least one NYHA class", journey: "Green dots are patients whose heart-failure symptoms improved by at least one NYHA class",
        labels: { CR: "Improved by 2 classes", PR: "Improved by 1 class", SD: "No change", PD: "Worsened", NE: "Not assessed" }, effect: { cardio: 0.25, combo: 0.35 } },
      INVET: { rate: 0.28, name: "Change in NYHA class at week 8", labels: { CR: "Improved by 2 classes", PR: "Improved by 1 class", SD: "No change", PD: "Worsened", NE: "Not assessed" }, effect: { cardio: 0.2, combo: 0.3 } } },
    ae: {
      terms: { "Headache": ["Dizziness", NERV], "Hypersensitivity": ["Hyperkalaemia", META], "Pneumonia": ["Acute kidney injury", RENAL],
        "Myocardial infarction": ["Atrial fibrillation", CARD], "Cerebrovascular accident": ["Stroke", NERV], "Hypertension": ["Cardiac failure", CARD] },
      effects: [
        { term: "Hypotension", drop: { pbo: 0.6 } }, { term: "Hypersensitivity", drop: { pbo: 0.6, cardio: 0.4 } },
        { term: "Hypertension", drop: { cardio: 0.35, combo: 0.45 } }] },
    meas: { CRP: { effect: { cardio: -0.25, combo: -0.3 } }, SYSBP: { effect: { cardio: -0.06, combo: -0.08 } } },
    qs: {
      "FKSI-FWB": { label: "KCCQ overall summary score", effect: { cardio: 4, combo: 5.5 } },
      "FKSI-TSE": { label: "KCCQ physical limitation score", effect: { cardio: 3, combo: 4 } },
      "BFIALL": { label: "Fatigue (PROMIS)", effect: { cardio: -1, combo: -1.5 } } },
    disposition: { endpoint: "OS", endpoint_reason: "DEATH", status: { COMPLETED: 0.82, ONGOING: 0.03, DISCONTINUED: 0.15 }, reasons: { "WITHDRAWAL BY SUBJECT": 40, "ADVERSE EVENT": 25, "LOST TO FOLLOW-UP": 15, "PHYSICIAN DECISION": 15, "PROTOCOL DEVIATION": 5 }, arm_factor: { "ADVERSE EVENT": { cardio: 1.4, combo: 1.6 } } },
    showcase: [
      "Primary endpoint (CV death or HF hospitalisation): about 30\u201340% lower risk on cardiorenix, most with veltagliflozin.",
      "All-cause death: a smaller, less certain difference.",
      "Safety: more hypotension and hyperkalaemia on the active arms, fewer heart-failure worsening events."] },

  neurology: {
    area: "Neurology", disease: "Early Alzheimer\u2019s disease", phase: "Phase 3",
    design: "Randomised 1:1:1, double-blind, placebo-controlled", allocation: "1:1:1",
    title: "NEUROVISTA-AD", study_id: "LUM-NEU-303", id_prefix: "NEU303", drug: "Memantrix",
    subtitle: "Memantrix, a monthly anti-amyloid antibody infusion, alone or with the anti-tau drug taurenib, in early Alzheimer\u2019s disease.",
    time_scale: 0.5, population: { age: { mean: 72, sd: 7, min: 55, max: 90 }, age_cut: 75, female: 0.56 },
    patients: 358, default_arms: 3, extend: ["Europe", "North America", "Asia-Pacific", "Latin America", "Middle East and Africa"],
    arms: [
      { key: "low", label: "Memantrix 5 mg/kg", short: "Memantrix 5 mg/kg", ratio: 1, rank: 4, like: "mema", strength: 0.55, color: "#64D2FF" },
      { key: "mema", label: "Memantrix 10 mg/kg", short: "Memantrix", ratio: 1, rank: 2 },
      { key: "combo", label: "Memantrix 10 mg/kg + taurenib 50 mg", short: "Memantrix + taurenib", ratio: 1, rank: 3 },
      { key: "pbo", label: "Placebo", short: "Placebo", ratio: 1, rank: 1 }],
    reference: "pbo", focus: "mema",
    countries: { USA: 16, CAN: 11, GBR: 12, DEU: 12, FRA: 11, ESP: 12, JPN: 14, AUS: 12 },
    vars: {
      STRATA1: { label: "Clinical stage", levels: ["MCI due to Alzheimer\u2019s disease", "Mild Alzheimer\u2019s dementia", "Moderate Alzheimer\u2019s dementia"] },
      STRATA2: { label: "APOE \u03b54 carrier", levels: ["Non-carrier", "Carrier"] },
      BMRKR1: { label: "Amyloid PET (Centiloids)", scale: 6, shift: 0 },
      BMRKR2: { label: "Plasma p-tau217", levels: ["Low", "Intermediate", "High"] } },
    primary_endpoint: "PFS",
    tte: {
      PFS: tte("Time to clinical progression", "Clinical progression", "clinical progression", "Free of clinical progression", "progressed to the next clinical stage", { mema: 1.55, combo: 0.55 }, { rate: 0.5 }),
      OS: acm({ mema: 1.0, combo: 0.9 }, 0.08),
      EFS: tte("Time to institutional care", "Institutional care", "moving to institutional care", "Still living at home", "moved to institutional care", { mema: 1.15, combo: 0.9 }, { rate: 0.15 }),
      CRSD: tte("Loss of independence in daily activities", "Loss of independence", "loss of independence in daily activities", "Still independent", "lost independence", { mema: 1.2, combo: 1.0 }, { headline: "loss of independence", rate: 0.3 }) },
    primary_response: "BESRSPI",
    rsp: {
      BESRSPI: { rate: 0.45, name: "Cognitive change at 18 months (CDR-SB)", kicker: "Stable or improved cognition", title: "How memory and thinking changed",
        sub: "Change in cognition and daily function (CDR-SB) after 18 months. Green means patients stayed stable or improved.",
        responded: "stayed stable or improved", journey: "Green dots are patients whose memory and thinking stayed stable or improved",
        labels: { CR: "Improved", PR: "Stable", SD: "Mild decline", PD: "Marked decline", NE: "Not assessed" }, effect: { mema: 0.3, combo: -0.4 } },
      INVET: { rate: 0.55, name: "Cognitive change at 6 months (CDR-SB)", labels: { CR: "Improved", PR: "Stable", SD: "Mild decline", PD: "Marked decline", NE: "Not assessed" }, effect: { mema: 0.2, combo: -0.3 } } },
    ae: {
      terms: { "Hypersensitivity": ["Infusion-related reaction", INJ], "Cerebrovascular accident": ["ARIA-E (brain swelling)", NERV],
        "Myocardial infarction": ["ARIA-H (microbleeds)", NERV], "Pneumonia": ["Fall", INJ], "Hypertension": ["Confusional state", PSY], "Hypotension": ["Dizziness", NERV] },
      effects: [
        { term: "Cerebrovascular accident", drop: { pbo: 0.75 } }, { term: "Myocardial infarction", drop: { pbo: 0.6 } },
        { term: "Hypersensitivity", drop: { pbo: 0.7 } }, { term: "Hypertension", drop: { mema: 0.3 } }] },
    meas: {},
    qs: {
      "FKSI-FWB": { label: "Quality of life (QoL-AD)", effect: { mema: 1.5, combo: -1 } },
      "FKSI-TSE": { label: "Caregiver burden (Zarit)", effect: { mema: -1.5, combo: 1 } },
      "BFIALL": { label: "Daily activities (ADCS-ADL)", effect: { mema: 2, combo: -1 } } },
    disposition: { endpoint: "OS", endpoint_reason: "DEATH", status: { COMPLETED: 0.74, ONGOING: 0.04, DISCONTINUED: 0.22 }, reasons: { "WITHDRAWAL BY SUBJECT": 35, "ADVERSE EVENT": 25, "PHYSICIAN DECISION": 15, "PROTOCOL DEVIATION": 15, "LOST TO FOLLOW-UP": 10 }, arm_factor: { "ADVERSE EVENT": { mema: 1.8, combo: 2.2 } } },
    showcase: [
      "Memantrix alone slows clinical progression (about 35% lower risk).",
      "Adding taurenib is worse than placebo: faster progression and more cognitive decline (a negative example).",
      "Safety: amyloid-related imaging abnormalities (ARIA-E, ARIA-H) and infusion reactions are more frequent on memantrix."] },

  immunology: {
    area: "Immunology", disease: "Moderate-to-severe rheumatoid arthritis", phase: "Phase 3",
    design: "Randomised 1:1:1:1, double-blind, placebo-controlled, dose-ranging", allocation: "1:1:1:1",
    title: "RESOLVE-RA", study_id: "LUM-IMM-304", id_prefix: "IMM304", drug: "Immunaxib",
    subtitle: "Immunaxib, an oral selective TYK2 inhibitor, at three doses in rheumatoid arthritis not controlled by methotrexate.",
    time_scale: 0.25, population: { age: { mean: 55, sd: 11, min: 22, max: 84 }, age_cut: 65, female: 0.78 },
    patients: 391, default_arms: 4, extend: ["Europe", "Latin America", "North America", "Asia-Pacific", "Middle East and Africa"],
    arms: [
      { key: "i7", label: "Immunaxib 7.5 mg", short: "Immunaxib 7.5 mg", ratio: 1, rank: 4, color: "#64D2FF" },
      { key: "i15", label: "Immunaxib 15 mg", short: "Immunaxib 15 mg", ratio: 1, rank: 2, color: "#0A84FF" },
      { key: "i30", label: "Immunaxib 30 mg", short: "Immunaxib 30 mg", ratio: 1, rank: 3, color: "#5E5CE6" },
      { key: "pbo", label: "Placebo", short: "Placebo", ratio: 1, rank: 1 }],
    reference: "pbo", focus: "i15",
    countries: { USA: 11, MEX: 10, BRA: 10, ARG: 9, POL: 11, DEU: 9, ESP: 9, GBR: 9, JPN: 11, KOR: 11 },
    vars: {
      STRATA1: { label: "Prior biologic therapy", levels: ["Biologic-naive", "1 prior biologic", "2 or more prior biologics"] },
      STRATA2: { label: "Background methotrexate", levels: ["With methotrexate", "Without methotrexate"] },
      BMRKR1: { label: "CRP at baseline (mg/L)", scale: 1.5, shift: 0 },
      BMRKR2: { label: "Anti-CCP antibodies", levels: ["Negative", "Low positive", "High positive"] } },
    primary_endpoint: "PFS",
    tte: {
      PFS: tte("Time to disease flare", "Time to flare", "a disease flare", "Flare-free", "had a flare", { i7: 1.4, i15: 2.0, i30: 2.5 }, { rate: 0.5 }),
      OS: tte("Time to treatment discontinuation", "Staying on treatment", "stopping treatment", "Still on treatment", "stopped treatment", { i7: 1.1, i15: 1.3, i30: 1.15 }, { rate: 0.2 }),
      EFS: tte("Time to rescue therapy", "Rescue therapy", "needing rescue therapy", "No rescue therapy needed", "needed rescue therapy", { i7: 1.3, i15: 1.6, i30: 1.9 }, { rate: 0.3 }),
      CRSD: tte("Duration of low disease activity", "Low disease activity", "loss of low disease activity", "Still in low disease activity", "lost low disease activity", { i7: 1.2, i15: 1.4, i30: 1.6 }, { rate: 0.35 }) },
    primary_response: "BESRSPI",
    rsp: {
      BESRSPI: { rate: 0.3, name: "ACR response at week 12", kicker: "ACR20 response", title: "How joints responded",
        sub: "Improvement in swollen and tender joints and other measures (ACR criteria) at week 12. Green means at least 20% improvement (ACR20).",
        responded: "reached at least ACR20", journey: "Green dots are patients whose arthritis improved by at least 20% (ACR20)",
        labels: { CR: "ACR70", PR: "ACR20 to ACR50", SD: "Below ACR20", PD: "Worsened", NE: "Not evaluable" }, effect: { i7: 0.25, i15: 0.4, i30: 0.5 } },
      INVET: { rate: 0.32, name: "ACR response at week 24", labels: { CR: "ACR70", PR: "ACR20 to ACR50", SD: "Below ACR20", PD: "Worsened", NE: "Not evaluable" }, effect: { i7: 0.2, i15: 0.35, i30: 0.45 } } },
    ae: {
      terms: { "Pneumonia": ["Upper respiratory tract infection", INF], "Hypersensitivity": ["Herpes zoster", INF], "Fatigue": ["Acne", SKIN],
        "Hypotension": ["Blood creatine phosphokinase increased", INV], "Cerebrovascular accident": ["Venous thromboembolism", VASC] },
      effects: [
        { term: "Pneumonia", drop: { pbo: 0.5, i7: 0.3 } }, { term: "Hypersensitivity", drop: { pbo: 0.7, i7: 0.5, i15: 0.3 } },
        { term: "Fatigue", drop: { pbo: 0.6, i7: 0.4 } }, { term: "Hypotension", drop: { pbo: 0.5, i7: 0.3 } }] },
    meas: { CRP: { effect: { i7: -0.25, i15: -0.4, i30: -0.5 } }, ALT: { effect: { i30: 0.15 } } },
    qs: {
      "FKSI-FWB": { label: "Physical function score", effect: { i7: 2, i15: 3, i30: 4 } },
      "FKSI-TSE": { label: "Pain (patient assessment)", effect: { i7: -1.5, i15: -2, i30: -2.5 } },
      "BFIALL": { label: "Fatigue (FACIT-F)", effect: { i7: 1, i15: 2, i30: 2.5 } } },
    disposition: { endpoint: "OS", status: { COMPLETED: 0.96, ONGOING: 0.04, DISCONTINUED: 0 }, reasons: { "ADVERSE EVENT": 35, "LACK OF EFFICACY": 30, "WITHDRAWAL BY SUBJECT": 25, "LOST TO FOLLOW-UP": 10 }, arm_factor: { "LACK OF EFFICACY": { pbo: 3, i7: 1.5 }, "ADVERSE EVENT": { i30: 1.8 } } },
    showcase: [
      "ACR20 response and time to flare: clearly better on immunaxib, with a dose response (7.5 < 15 < 30 mg).",
      "Treatment persistence: best on 15 mg; 30 mg is more often stopped.",
      "Safety: more upper respiratory infections, herpes zoster, acne and CK increases on immunaxib, rising with dose; CRP falls."] },

  infectious_disease: {
    area: "Infectious disease", disease: "Chronic hepatitis B", phase: "Phase 2b",
    design: "Randomised 2:2:1, double-blind, placebo-controlled", allocation: "2:2:1",
    title: "CURE-B", study_id: "LUM-ID-305", id_prefix: "ID305", drug: "Virabexin",
    subtitle: "Virabexin, an RNA-interference therapy given every 4 weeks, alone or with pegatrion, aiming for a functional cure of chronic hepatitis B.",
    time_scale: 0.5, population: { age: { mean: 45, sd: 11, min: 18, max: 75 }, age_cut: 50, female: 0.36 },
    patients: 238, default_arms: 3, extend: ["Asia-Pacific", "Middle East and Africa", "Europe", "North America", "Latin America"],
    arms: [
      { key: "vira", label: "Virabexin + nucleos(t)ide analogue", short: "Virabexin", ratio: 2, rank: 2 },
      { key: "short", label: "Virabexin 24 weeks + nucleos(t)ide analogue", short: "Virabexin 24 wk", ratio: 2, rank: 4, like: "vira", strength: 0.65, color: "#64D2FF" },
      { key: "combo", label: "Virabexin + pegatrion + nucleos(t)ide analogue", short: "Virabexin + pegatrion", ratio: 2, rank: 3 },
      { key: "pbo", label: "Placebo + nucleos(t)ide analogue", short: "Placebo", ratio: 1, rank: 1 }],
    reference: "pbo", focus: "vira",
    countries: { CHN: 18, KOR: 14, TWN: 13, VNM: 13, THA: 13, NGA: 14, USA: 15 },
    vars: {
      STRATA1: { label: "Baseline HBsAg", levels: ["HBsAg <1,000 IU/mL", "HBsAg 1,000\u201310,000 IU/mL", "HBsAg >10,000 IU/mL"] },
      STRATA2: { label: "HBeAg status", levels: ["HBeAg negative", "HBeAg positive"] },
      BMRKR1: { label: "HBV DNA (log10 IU/mL)", scale: 0.4, shift: 0 },
      BMRKR2: { label: "Liver fibrosis (FibroScan)", levels: ["F0\u2013F1", "F2", "F3"] } },
    primary_endpoint: "PFS",
    tte: {
      PFS: tte("Time to virological relapse", "Relapse", "virological relapse", "Relapse-free", "relapsed", { vira: 2.2, combo: 2.6 }, { rate: 0.5 }),
      OS: tte("Liver-related event or death", "Liver event or death", "a liver-related event or death", "Free of liver events", "had a liver-related event or died", { vira: 1.15, combo: 1.25 }, { headline: "a liver event or death", rate: 0.08 }),
      EFS: tte("Time to hepatic flare", "Hepatic flare", "a hepatic flare", "Flare-free", "had a hepatic flare", { vira: 1.1, combo: 0.45 }, { rate: 0.2 }),
      CRSD: tte("Durability of HBsAg loss", "Cure durability", "HBsAg seroreversion", "Still cured", "lost the response", { vira: 1.3, combo: 1.5 }, { rate: 0.25 }) },
    primary_response: "BESRSPI",
    rsp: {
      BESRSPI: { rate: 0.12, name: "HBsAg response 24 weeks off treatment", kicker: "HBsAg response", title: "How the virus responded",
        sub: "Change in hepatitis B surface antigen (HBsAg) 24 weeks after stopping treatment. HBsAg loss is a functional cure.",
        responded: "lost HBsAg or had a decline of at least 1 log", journey: "Green dots are patients who lost HBsAg (functional cure) or had a large decline",
        labels: { CR: "HBsAg loss (functional cure)", PR: "HBsAg decline \u22651 log", SD: "HBsAg decline <1 log", PD: "HBsAg increase", NE: "Not evaluable" }, effect: { vira: 0.4, combo: 0.55 } },
      INVET: { rate: 0.15, name: "HBsAg response at the end of treatment", labels: { CR: "HBsAg loss (functional cure)", PR: "HBsAg decline \u22651 log", SD: "HBsAg decline <1 log", PD: "HBsAg increase", NE: "Not evaluable" }, effect: { vira: 0.35, combo: 0.5 } } },
    ae: {
      terms: { "Hypersensitivity": ["Injection site reaction", GEN], "Pneumonia": ["Influenza-like illness", GEN], "Cerebrovascular accident": ["Alanine aminotransferase increased", INV],
        "Myocardial infarction": ["Pyrexia", GEN], "Hypertension": ["Neutropenia", BLOOD], "Hypotension": ["Thrombocytopenia", BLOOD] },
      effects: [
        { term: "Hypersensitivity", drop: { pbo: 0.75 } }, { term: "Pneumonia", drop: { pbo: 0.7, vira: 0.6 } },
        { term: "Hypertension", drop: { pbo: 0.6, vira: 0.5 } }, { term: "Fatigue", drop: { pbo: 0.3, vira: 0.3 } }] },
    meas: { ALT: { effect: { vira: -0.15, combo: 0.35 } }, CRP: { effect: { combo: 0.2 } } },
    qs: {
      "FKSI-FWB": { label: "Liver disease quality of life (CLDQ)", effect: { vira: 1.5, combo: -1 } },
      "FKSI-TSE": { label: "Treatment side-effect burden", effect: { vira: 0.5, combo: 2.5 } },
      "BFIALL": { label: "Fatigue (BFI)", effect: { vira: 0, combo: 2 } } },
    disposition: { status: { COMPLETED: 0.8, ONGOING: 0.08, DISCONTINUED: 0.12 }, reasons: { "WITHDRAWAL BY SUBJECT": 40, "ADVERSE EVENT": 25, "LOST TO FOLLOW-UP": 20, "PHYSICIAN DECISION": 10, "PROTOCOL DEVIATION": 5 }, arm_factor: { "ADVERSE EVENT": { combo: 2.5 } } },
    showcase: [
      "HBsAg response and relapse: clearly better on virabexin, best with pegatrion.",
      "Hepatic flares: more frequent with pegatrion (a harm signal), with ALT increases.",
      "Safety: injection site reactions on virabexin; influenza-like illness and neutropenia with pegatrion."] },

  metabolic: {
    area: "Metabolism", disease: "Obesity with type 2 diabetes", phase: "Phase 3",
    design: "Randomised 1:1:1, double-blind, placebo-controlled, dose-ranging", allocation: "1:1:1",
    title: "BALANCE-T2D", study_id: "LUM-MET-306", id_prefix: "MET306", drug: "Glucadrin",
    subtitle: "Glucadrin, a once-weekly GLP-1/GIP receptor agonist, at two doses in adults with obesity and type 2 diabetes.",
    time_scale: 0.6, population: { age: { mean: 57, sd: 10, min: 25, max: 85 }, age_cut: 65, female: 0.52 },
    patients: 379, default_arms: 3, extend: ["North America", "Europe", "Latin America", "Asia-Pacific", "Middle East and Africa"],
    arms: [
      { key: "g5", label: "Glucadrin 5 mg", short: "Glucadrin 5 mg", ratio: 1, rank: 3, color: "#64D2FF" },
      { key: "g10", label: "Glucadrin 10 mg", short: "Glucadrin 10 mg", ratio: 1, rank: 4, like: "g15", strength: 0.8, color: "#0A84FF" },
      { key: "g15", label: "Glucadrin 15 mg", short: "Glucadrin 15 mg", ratio: 1, rank: 2, color: "#5E5CE6" },
      { key: "pbo", label: "Placebo", short: "Placebo", ratio: 1, rank: 1 }],
    reference: "pbo", focus: "g15",
    countries: { USA: 13, MEX: 11, BRA: 11, GBR: 11, DEU: 10, IND: 12, JPN: 11, SAU: 11, ZAF: 10 },
    vars: {
      STRATA1: { label: "HbA1c at baseline", levels: ["HbA1c <8%", "HbA1c 8\u20139%", "HbA1c >9%"] },
      STRATA2: { label: "Body-mass index", levels: ["BMI <35", "BMI \u226535"] },
      BMRKR1: { label: "Body-mass index (kg/m\u00b2)", scale: 0.7, shift: 27 },
      BMRKR2: { label: "Insulin use", levels: ["No insulin", "Basal insulin", "Basal-bolus insulin"] } },
    primary_endpoint: "EFS",
    tte: {
      PFS: tte("Major adverse cardiovascular event (MACE)", "MACE", "a major adverse cardiovascular event", "MACE-free", "had a MACE", { g5: 1.4, g15: 1.6 }, { headline: "MACE", rate: 0.1 }),
      OS: acm({ g5: 1.05, g15: 1.1 }, 0.05),
      EFS: tte("Time to rescue medication", "Rescue medication", "needing rescue medication", "No rescue medication", "needed rescue medication", { g5: 2.0, g15: 2.6 }, { rate: 0.4 }),
      CRSD: tte("Kidney disease progression", "Kidney progression", "kidney disease progression", "Kidney function stable", "had kidney disease progression", { g5: 1.25, g15: 1.4 }, { rate: 0.15 }) },
    primary_response: "BESRSPI",
    rsp: {
      BESRSPI: { rate: 0.25, name: "Body-weight change at week 72", kicker: "At least 5% weight loss", title: "How body weight changed",
        sub: "Weight change from the start of treatment to week 72. Green means patients lost at least 5% of their body weight.",
        responded: "lost at least 5% of their body weight", journey: "Green dots are patients who lost at least 5% of their body weight",
        labels: { CR: "Lost \u226515%", PR: "Lost 5\u201315%", SD: "Lost <5%", PD: "Gained weight", NE: "Not evaluable" }, effect: { g5: 0.45, g15: 0.6 } },
      INVET: { rate: 0.2, name: "Body-weight change at week 24", labels: { CR: "Lost \u226515%", PR: "Lost 5\u201315%", SD: "Lost <5%", PD: "Gained weight", NE: "Not evaluable" }, effect: { g5: 0.35, g15: 0.5 } } },
    ae: {
      terms: { "Hypersensitivity": ["Vomiting", GI], "Pneumonia": ["Constipation", GI], "Headache": ["Decreased appetite", META],
        "Hypertension": ["Hypoglycaemia", META], "Hypotension": ["Injection site reaction", GEN], "Cerebrovascular accident": ["Cholelithiasis", HEP],
        "Myocardial infarction": ["Acute pancreatitis", GI] },
      effects: [
        { term: "Nausea", drop: { pbo: 0.7, g5: 0.35 } }, { term: "Diarrhoea", drop: { pbo: 0.6, g5: 0.3 } },
        { term: "Hypersensitivity", drop: { pbo: 0.7, g5: 0.4 } }, { term: "Pneumonia", drop: { pbo: 0.5 } },
        { term: "Headache", drop: { pbo: 0.6 } }, { term: "Hypertension", drop: { pbo: 0.25 } }] },
    meas: { WEIGHT: { effect: { g5: -0.09, g15: -0.15 } }, SYSBP: { effect: { g5: -0.04, g15: -0.06 } }, ALT: { effect: { g5: -0.1, g15: -0.18 } } },
    qs: {
      "FKSI-FWB": { label: "Weight-related quality of life (IWQOL-Lite)", effect: { g5: 4, g15: 6 } },
      "FKSI-TSE": { label: "Treatment satisfaction (DTSQ)", effect: { g5: 2, g15: 3 } },
      "BFIALL": { label: "Physical function (SF-36)", effect: { g5: 2, g15: 3 } } },
    disposition: { endpoint: "OS", endpoint_reason: "DEATH", status: { COMPLETED: 0.85, ONGOING: 0.02, DISCONTINUED: 0.13 }, reasons: { "ADVERSE EVENT": 35, "WITHDRAWAL BY SUBJECT": 35, "LOST TO FOLLOW-UP": 20, "PHYSICIAN DECISION": 10 }, arm_factor: { "ADVERSE EVENT": { g5: 1.6, g15: 2.4 } } },
    showcase: [
      "Weight loss: most patients lose at least 5% on glucadrin, with a clear dose response; body weight falls over time.",
      "Need for rescue medication: much lower. MACE: fewer events on glucadrin, but too few events overall to be conclusive.",
      "Safety: nausea, vomiting and diarrhoea are much more frequent on glucadrin, especially at 15 mg."] },
};

// country pool: region, in the order sites are usually added within a region
const pool = {
  "North America": ["USA", "CAN"],
  "Latin America": ["BRA", "MEX", "ARG", "COL", "CHL", "PER", "CRI", "GTM", "PAN", "DOM", "ECU", "URY"],
  "Europe": ["DEU", "GBR", "FRA", "ESP", "ITA", "POL", "NLD", "BEL", "HUN", "CZE", "AUT", "CHE", "SWE", "DNK", "ROU", "BGR", "GRC", "PRT", "IRL", "FIN", "NOR", "ISR", "TUR", "SRB", "HRV", "SVK", "LTU", "EST", "LVA", "SVN", "GEO"],
  "Asia-Pacific": ["JPN", "CHN", "KOR", "AUS", "TWN", "IND", "THA", "VNM", "HKG", "SGP", "MYS", "PHL", "NZL", "IDN", "PAK", "BGD", "LKA", "KAZ"],
  "Middle East and Africa": ["ZAF", "SAU", "EGY", "ARE", "NGA", "KEN", "MAR", "JOR", "LBN", "TUN", "QAT", "KWT", "GHA", "UGA", "ETH"],
};
const regions = {};
for (const [r, cs] of Object.entries(pool)) for (const c of cs) regions[c] = r;
const W = "WHITE", B = "BLACK OR AFRICAN AMERICAN", A = "ASIAN", AI = "AMERICAN INDIAN OR ALASKA NATIVE", NH = "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER",
  M = "MULTIPLE", O = "OTHER", U = "UNKNOWN";
// CDISC race categories (US OMB style: Middle East / North Africa reported as White)
const subSaharan = { [B]: 96, [O]: 3, [U]: 1 }, mena = { [W]: 90, [A]: 4, [B]: 3, [O]: 3 };
const race = {
  regions: {
    "North America": { [W]: 70, [B]: 13, [A]: 7, [AI]: 2, [M]: 4, [O]: 3, [U]: 1 },
    "Latin America": { [W]: 48, [M]: 28, [AI]: 12, [B]: 8, [O]: 3, [U]: 1 },
    "Europe": { [W]: 92, [B]: 3, [A]: 3, [O]: 1, [U]: 1 },
    "Asia-Pacific": { [A]: 95, [W]: 3, [O]: 1, [U]: 1 },
    "Middle East and Africa": mena },
  countries: {
    AUS: { [W]: 78, [A]: 15, [NH]: 3, [O]: 3, [U]: 1 }, NZL: { [W]: 70, [NH]: 16, [A]: 12, [O]: 2 },
    KAZ: { [A]: 70, [W]: 28, [O]: 2 }, ISR: { [W]: 95, [O]: 5 }, TUR: { [W]: 96, [O]: 4 }, GEO: { [W]: 98, [O]: 2 },
    ZAF: { [B]: 76, [W]: 10, [M]: 9, [A]: 3, [O]: 2 }, NGA: subSaharan, KEN: subSaharan, GHA: subSaharan, UGA: subSaharan, ETH: subSaharan,
    DOM: { [M]: 60, [B]: 20, [W]: 18, [O]: 2 } } };
// share of Hispanic or Latino patients (ETHNIC) by region
const hispanic = { "North America": 0.16, "Latin America": 0.88, "Europe": 0.02, "Asia-Pacific": 0.01, "Middle East and Africa": 0.01 };

const AE10 = ["Diarrhoea", "Nausea", "Fatigue", "Headache", "Hypersensitivity", "Pneumonia", "Hypertension", "Hypotension", "Cerebrovascular accident", "Myocardial infarction"];
for (const [k, p] of Object.entries(profiles)) {
  if (Object.values(p.countries).some((x) => !(x > 0))) throw new Error(k + " country weights");
  for (const c of Object.keys(p.countries)) if (!regions[c]) throw new Error("region " + c);
  const keys = p.arms.map((a) => a.key);
  if (p.arms.length !== 4 || new Set(p.arms.map((a) => a.rank)).size !== 4) throw new Error(k + " arms/ranks");
  for (const a of p.arms) if (a.like && !keys.includes(a.like)) throw new Error(k + " like " + a.like);
  if (p.arms.find((a) => a.key === p.reference).rank !== 1 || p.arms.find((a) => a.key === p.focus).rank !== 2) throw new Error(k + " ranks of reference/focus");
  if (!keys.includes(p.reference) || !keys.includes(p.focus)) throw new Error(k + " reference/focus");
  const check = (eff, where) => { for (const a of Object.keys(eff || {})) if (!keys.includes(a)) throw new Error(`${k} ${where}: arm ${a}`); };
  for (const [c, t] of Object.entries(p.tte)) check(t.effect, c);
  for (const [c, t] of Object.entries(p.rsp)) check(t.effect, c);
  for (const e of p.ae.effects) { check(e.drop, e.term); if (!AE10.includes(e.term)) throw new Error(k + " AE " + e.term); }
  for (const [c, t] of Object.entries(p.meas)) check(t.effect, c);
  for (const [c, t] of Object.entries(p.qs)) check(t.effect, c);
  for (const [r, f] of Object.entries(p.disposition.arm_factor || {})) check(f, r);
  if (Math.abs(Object.values(p.disposition.status).reduce((a, b) => a + b, 0) - 1) > 1e-9) throw new Error(k + ' status shares');
  const names = AE10.map((t) => (p.ae.terms[t] ? p.ae.terms[t][0] : t));
  if (new Set(names).size !== names.length) throw new Error(k + " duplicate AE names");
}
const out = {
  schema: 3,
  note: "Fictitious study profiles for the Lumen study story (see ?story_profiles). The synthetic patients are re-randomised into the profile's arms: each profile has 4 candidate arms, the study uses the default_arms (or the number chosen in Study setup) in rank order; ratio = allocation weight; an arm with like/strength borrows the effects of another arm, scaled (strength 0.5 = half the effect on the log scale). patients = default number of patients. countries = core countries and their weights; more countries (about one per 10 patients) are added from the pool, regions in the extend order. Effects, keyed by arm: tte = time multiplier (1.4 is about hazard ratio 0.7; below 1 means harm), rsp rate = share of responders before the effects (placebo level; the same share of patients is moved in every arm), rsp effect = share of an arm's patients moved up (+) or down (-) one response level, ae drop = share of that arm's patients with the term whose events are removed, meas = relative change by the last visit, qs = points added by the last visit. tte rate = target share of all patients with the event (extra events become censored at a later follow-up, equally in all arms). disposition: patients with an event of the endpoint leave the study (endpoint_reason, e.g. DEATH, or a drawn reason); the others get a status by share and, if discontinued, a reason by weight (arm_factor multiplies a reason in some arms). time_scale multiplies all event times. population sets age (mean, sd, range), the age-group cut-off and the share of women.",
  pool, regions, race, hispanic, profiles };
const json = JSON.stringify(out, null, 1).replace(/[\u0080-\uffff]/g, (c) => "\\u" + c.charCodeAt(0).toString(16).padStart(4, "0"));
writeFileSync(new URL("../../inst/story/profiles.json", import.meta.url), json + "\n");
for (const [k, p] of Object.entries(profiles)) console.log(k.padEnd(19), p.default_arms, "of", p.arms.length, "arms", p.allocation.padEnd(8), p.patients, "patients, time x" + p.time_scale);
console.log("pool:", Object.values(pool).flat().length, "countries");
