## ==========================================================================
## MNC-A-01  Maternal care under JKN: read the aggregate bundle and show the labels in English.
##
## Reads : maternal_jkn_aggregates.rds (68 objects written by R/sql_engine/engine_maternal_jkn.R, 22 June 2026)
## Makes : A (the bundle as a list), pt (patient-level backbone, 390,307 mothers) and the English label helpers
##         en_lab(), en_cols(), en_names().
## ==========================================================================

## The bundle holds PostgreSQL bigint counts as integer64; printed without bit64 they show as 0. They are turned into
## ordinary numbers once, here, so no table or chart can print a count as 0.
suppressPackageStartupMessages(library(bit64))   # needed to read integer64 correctly (as in the published edition)
BUNDLE <- "maternal_jkn_aggregates.rds"
A <- readRDS(BUNDLE)
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
A  <- fix64(A)
pt <- A$pt

## ---- English relabelling of engine-supplied Indonesian factor levels ----
## The shared engine emits Indonesian category labels; we translate the DISPLAYED
## levels here (English report only), keeping province and other proper nouns as-is.
EN_LABELS <- c(
  ## care level / setting / coverage
  "FKTP (Primer)"="FKTP (Primary)", "FKRTL Rawat Jalan"="FKRTL Outpatient", "FKRTL Rawat Inap"="FKRTL Inpatient",
  "FKTP + FKRTL"="FKTP + FKRTL", "FKRTL saja"="FKRTL only", "FKTP saja"="FKTP only",
  "RS Umum"="General hospital", "RS Khusus"="Specialty hospital", "Klinik"="Clinic", "Lainnya"="Other",
  "Publik"="Public", "Swasta"="Private",
  ## referrer type
  "Rumah Sakit"="Hospital", "Puskesmas"="Puskesmas", "Klinik Pratama"="Primary clinic", "Dokter Umum"="General practitioner",
  "Klinik Utama"="Main clinic", "Apotik"="Pharmacy", "Dokter Gigi"="Dentist", "Bidan/Pemerintah"="Midwife/Government",
  "Laboratorium"="Laboratory",
  ## delivery mode
  "Sesar (O-6-10/O-7-10)"="Caesarean (O-6-10/O-7-10)", "Vaginal (O-6-11/12/13)"="Vaginal (O-6-11/12/13)",
  "Sesar"="Caesarean", "Vaginal"="Vaginal",
  ## segment / PBI / ward class
  "Non-PBI"="Non-PBI", "PBI (Disubsidi)"="PBI (subsidised)", "PBI (disubsidi)"="PBI (subsidised)",
  "PBPU (Mandiri)"="PBPU (informal self-paying)", "PPU"="PPU (formal-sector employee)",
  "PBI APBN"="PBI central-subsidised", "PBI APBD"="PBI regional-subsidised", "Bukan Pekerja"="Non-worker (BP)",
  "Kelas I"="Class I", "Kelas II"="Class II", "Kelas III"="Class III",
  ## diagnostic groups (strata / cost / los)
  "Komplikasi Kehamilan Lain (O20-O48,O92-99)"="Other pregnancy complications (O20-O48,O92-99)",
  "Persalinan & ANC (O80-84,O09,Z3x)"="Delivery & ANC (O80-84,O09,Z3x)",
  "Persalinan Macet & Komplikasi Intrapartum (O60-O77)"="Obstructed labour & intrapartum complications (O60-O77)",
  "Kehamilan Abortif/Ektopik (O00-O08)"="Abortive/ectopic pregnancy (O00-O08)",
  "Eklampsia & PE Berat (O11,O14,O15)"="Eclampsia & severe PE (O11,O14,O15)",
  "Perdarahan Obstetrik (O44-46,O67,O72)"="Obstetric haemorrhage (O44-46,O67,O72)",
  "Sepsis & Komplikasi Puerperium (O85-91,O98)"="Sepsis & puerperal complications (O85-91,O98)",
  "Hipertensi Gestasional/PE Ringan (O10,O12,O13,O16)"="Gestational hypertension/mild PE (O10,O12,O13,O16)",
  ## morbidity conditions
  "Persalinan macet (O63-66)"="Obstructed labour (O63-66)",
  "Ketuban pecah dini (O42)"="Premature rupture of membranes (O42)",
  "Hipertensi dalam kehamilan (O10-16)"="Hypertension in pregnancy (O10-16)",
  "Pre-eklampsia berat/eklampsia (O11,O14,O15)"="Severe pre-eclampsia/eclampsia (O11,O14,O15)",
  "Anemia dalam kehamilan (O99.0/D50)"="Anaemia in pregnancy (O99.0/D50)",
  "Abortus/keguguran (O03-06)"="Abortion/miscarriage (O03-06)",
  "Perdarahan antepartum (O44-46)"="Antepartum haemorrhage (O44-46)",
  "Persalinan preterm (O60)"="Preterm labour (O60)",
  "Hipertensi gestasional/PE (O13)"="Gestational hypertension/PE (O13)",
  "Perdarahan pascasalin (O67,O72)"="Postpartum haemorrhage (O67,O72)",
  "Kehamilan ektopik (O00)"="Ectopic pregnancy (O00)",
  "Komplikasi puerperium (O85-91)"="Puerperal complications (O85-91)",
  "Eklampsia (O15)"="Eclampsia (O15)",
  "Diabetes gestasional (O24)"="Gestational diabetes (O24)",
  "Sepsis maternal (O85)"="Maternal sepsis (O85)",
  ## comorbidity
  "Genitourinari (N)"="Genitourinary (N)", "Hipertensi kronik (I10-15)"="Chronic hypertension (I10-15)",
  "Tuberkulosis (A15-19)"="Tuberculosis (A15-19)", "Gangguan jiwa (F)"="Mental disorder (F)",
  "Diabetes (E10-14)"="Diabetes (E10-14)", "Anemia (D50-D59)"="Anaemia (D50-D59)", "HIV (B20-24)"="HIV (B20-24)",
  "Hipertensi kronik"="Chronic hypertension", "Genitourinari"="Genitourinary", "Tuberkulosis"="Tuberculosis",
  "Gangguan jiwa"="Mental disorder", "Anemia"="Anaemia", "Diabetes"="Diabetes",
  ## visit typology
  "Komplikasi kehamilan (ante/intrapartum)"="Pregnancy complications (ante/intrapartum)",
  "ANC/Pengawasan kehamilan"="ANC/Pregnancy supervision", "Persalinan (O80-O84)"="Delivery (O80-O84)",
  "Pascapersalinan/Nifas"="Postpartum/Puerperium",
  ## robson
  "R1-4 Term sefalik tunggal (tanpa scar)"="R1-4 Term single cephalic (no scar)",
  "R5 Bekas sesar"="R5 Previous caesarean", "R6-7-9 Sungsang/presentasi abnormal"="R6-7-9 Breech/abnormal presentation",
  "R10 Preterm (sefalik tunggal)"="R10 Preterm (single cephalic)", "R8 Kehamilan multipel"="R8 Multiple pregnancy",
  ## table1 / repr_index characteristic names
  "Kelompok Usia"="Age group", "Segmentasi (Membership)"="Segment (Membership)", "Kelas Rawat"="Ward class",
  "Pulau"="Island", "Kelompok Diagnostik"="Diagnostic group", "Segmentasi"="Segment",
  ## validator checks
  "Sum(strata raw) == cohort N"="Patients by stratum add up to the cohort",
  "Weighted >= raw (strata)"="Weighted counts are at least the sample counts",
  "Table 1 Overall % ~100 (per characteristic)"="Percentages of each characteristic in the table of characteristics of mothers add up to about 100",
  "Maternal patients >= analytic cohort"="Mothers with a maternal claim are at least the analytic cohort",
  "Caesarean ratio in [0,100]"="Caesarean ratio lies between 0 and 100",
  "Pareto share [0,100] & monotone"="Shares of spending lie between 0 and 100 and do not fall",
  "Served-rate/1,000 WRA >= 0"="Served rate per 1,000 women of reproductive age is not negative",
  "Sum(strata raw) == kohort N"="Patients by stratum add up to the cohort",
  "Tertimbang >= mentah (strata)"="Weighted counts are at least the sample counts",
  "Tabel1 Overall % ~100 (per karakteristik)"="Percentages of each characteristic in the table of characteristics of mothers add up to about 100",
  "Pasien maternal >= kohort analitik"="Mothers with a maternal claim are at least the analytic cohort",
  "Rasio sesar dalam [0,100]"="Caesarean ratio lies between 0 and 100",
  "Pangsa Pareto [0,100] & monoton"="Shares of spending lie between 0 and 100 and do not fall",
  "Served-rate/1000 WRA >= 0"="Served rate per 1,000 women of reproductive age is not negative",
  ## misc
  "Tidak diketahui"="Unknown", "Lainnya (kode tak spesifik)"="Other (unspecified code)",
  "Missing"="Missing")

## Translate a character/factor vector via EN_LABELS, leaving unmatched (proper nouns,
## province names, already-English) untouched; preserves factor ordering.
en_lab <- function(x){
  if(is.factor(x)){
    lv <- levels(x); lv2 <- ifelse(lv %in% names(EN_LABELS), EN_LABELS[lv], lv)
    return(factor(EN_LABELS[as.character(x)] |> dplyr::coalesce(as.character(x)), levels=lv2))
  }
  xc <- as.character(x); ifelse(xc %in% names(EN_LABELS), EN_LABELS[xc], xc)
}
## Relabel one or more named columns of a data frame in place.
en_cols <- function(df, cols){ for(c in cols) if(c %in% names(df)) df[[c]] <- en_lab(df[[c]]); df }
## Rename the keys of a named colour vector via EN_LABELS (so scale_*_manual still matches).
en_names <- function(v){ nm <- names(v); names(v) <- ifelse(nm %in% names(EN_LABELS), EN_LABELS[nm], nm); v }
