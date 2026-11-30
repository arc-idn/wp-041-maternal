## ==========================================================================
## MNC-A-01  Maternal Health (KIA-Ibu) in Indonesia's JKN, BPJS Sample Data
## ENGINE v2 (gold-standard rebuild, 2026-06-22)
## ---------------------------------------------------------------------------
## SAMPLING DESIGN (hardened rule):
##   * `reguler` (true 1% household sample) = BASE for ALL temporal trends,
##     population/served rates, equity, household frame, and the 2024 view.
##   * `kia_ibu` (enriched, seeded ~2018-2022 cohort) = CROSS-SECTIONAL DEPTH
##     only (morbidity prevalence, Robson, ANC/PNC per-episode, cost mix) where
##     statistical power matters. Every cohort-derived figure is LABELLED
##     "kohort terlayani (snapshot lintas-seksi), bukan tren".
## ---------------------------------------------------------------------------
## CASE DEFINITION (maternal encounter):
##   ICD-10 O00-O99 (kehamilan, persalinan, nifas) di FKL15A/FKL16/FKL17A/FKL18
##   atau SDX, OR pengawasan kehamilan Z34/Z3A/Z32-37/Z39, OR delivery INA-CBG
##   (O-6-1x / O-7-1x), OR poli Obgyn (FKL11=6). FKTP: FKP15/FKP14A.
##   KB (Z30/Z31) & bayi (Z38) DIKECUALIKAN. Denominator = WRA (perempuan 15-49).
## COST = FKL48 (biaya verifikasi / verified-paid). Weighted by PSTV15.
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(dplyr); library(tidyr); library(lubridate); library(bit64)
})
OUT <- Sys.getenv("ARC_ENGINE_OUT", "."); if(!dir.exists(OUT)) dir.create(OUT, recursive=TRUE)   # run from analysis/: the bundle and engine.log are written there
LOG <- file.path(OUT,"engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql)
ex <- function(sql) dbExecute(con, sql)
lg("connected")

YEARS_LO <- 2015L; YEARS_HI <- 2024L

## ===========================================================================
## THEME LAYER: maternal ICD code resolver, subgroups, INA-CBG delivery -------
## ===========================================================================
## 3-char resolver: keep O00-O99 + pregnancy-supervision Z (Z32-37, Z39, Z3A).
mcz <- function(col) sprintf(
  "CASE WHEN upper(left(trim(%1$s),3)) ~ '^O[0-9]' OR upper(left(trim(%1$s),3)) ~ '^Z3[2-79]'
        OR upper(left(trim(%1$s),3)) = 'Z3A' THEN upper(left(trim(%1$s),3)) END", col)
MCODE_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s)", mcz('"FKL15A"'), mcz('"FKL16"'), mcz('"FKL17A"'), mcz('"FKL18"'))
## FKP15 = sole FKTP dx field (codebook); FKP14A absent in fktp_2015_2016, so do not rely on it.
MCODE_FKTP  <- mcz('"FKP15"')

## delivery INA-CBG (the reliable delivery/CS signal): O-6-1x + O-7-1x.
## caesarean = O-6-10 / O-7-10 ; vaginal = O-6-11/12/13 / O-7-11/13.
CBG_DELIV  <- "(upper(trim(\"FKL19\")) ~ '^O-[67]-1')"
CBG_CS     <- "(upper(trim(\"FKL19\")) IN ('O-6-10','O-7-10'))"
CBG_VAG    <- "(upper(trim(\"FKL19\")) ~ '^O-[67]-1' AND upper(trim(\"FKL19\")) NOT IN ('O-6-10','O-7-10'))"

## maternal-visit definition (FKRTL): O-code in any dx slot OR SDX OR delivery CBG OR obgyn poli
MASUK_O  <- sprintf("(%s IS NOT NULL OR %s IS NOT NULL)", mcz('"FKL15A"'), mcz('"FKL16"'))
PRIMER_O <- sprintf("(%s IS NOT NULL OR %s IS NOT NULL)", mcz('"FKL17A"'), mcz('"FKL18"'))
SDX_O    <- "(upper(\"SDX\") ~ '(^|[^A-Z])O[0-9]')"
POLI_OBG <- "(\"FKL11\" = 6)"
MAT_FKRTL <- sprintf("(%s OR %s OR %s OR %s OR %s)", MASUK_O, PRIMER_O, SDX_O, CBG_DELIV, POLI_OBG)
MAT_STRICT <- sprintf("(%s OR %s)", MASUK_O, PRIMER_O)

## diagnostic severity rank (lower = clinically more severe; min() per woman = primary group)
grank <- function(code) sprintf("CASE
    WHEN %1$s ~ '^O1[145]' THEN 1
    WHEN %1$s IN ('O44','O45','O46','O67','O72') THEN 2
    WHEN %1$s ~ '^O1[0236]' THEN 3
    WHEN %1$s ~ '^O8[5-9]' OR %1$s IN ('O90','O91','O98') THEN 4
    WHEN %1$s ~ '^O0[0-8]' THEN 5
    WHEN %1$s ~ '^O6' OR %1$s ~ '^O7[0-7]' THEN 6
    WHEN %1$s ~ '^O8[0-4]' OR %1$s = 'O09' OR %1$s ~ '^Z3' THEN 8
    WHEN %1$s ~ '^O' THEN 7 ELSE 9 END", code)
RANK_LAB <- c("Eklampsia & PE Berat (O11,O14,O15)","Perdarahan Obstetrik (O44-46,O67,O72)",
  "Hipertensi Gestasional/PE Ringan (O10,O12,O13,O16)","Sepsis & Komplikasi Puerperium (O85-91,O98)",
  "Kehamilan Abortif/Ektopik (O00-O08)","Persalinan Macet & Komplikasi Intrapartum (O60-O77)",
  "Komplikasi Kehamilan Lain (O20-O48,O92-99)","Persalinan & ANC (O80-84,O09,Z3x)")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=8, RANK_LAB[r], "Lainnya")

## episode typology (clinical)
VTYPE <- "CASE
   WHEN code ~ '^O8[0-4]' THEN 'Persalinan (O80-O84)'
   WHEN code = 'Z39' OR code ~ '^O8[5-9]' OR code IN ('O90','O91','O92') THEN 'Pascapersalinan/Nifas'
   WHEN code ~ '^Z3' OR code = 'O09' THEN 'ANC/Pengawasan kehamilan'
   WHEN code ~ '^O' THEN 'Komplikasi kehamilan (ante/intrapartum)' END"

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## PART 1 - REGULER BASE (trends, served-rate, equity, household, 2024) =======
## ===========================================================================
## discover reguler fktp partitions
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
                WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("reguler fktp partitions:", paste(fktp_tabs, collapse=", "))
fktp_union <- paste(sprintf(
  "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
          \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab,
          EXTRACT(YEAR FROM date_kap)::int yr, date_kap::date d, %s code
   FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN %d AND %d AND %s IS NOT NULL",
   MCODE_FKTP, fktp_tabs, YEARS_LO, YEARS_HI, MCODE_FKTP), collapse="\n  UNION ALL\n  ")

lg("building reguler maternal universe rmh ...")
ex("DROP TABLE IF EXISTS rmh")
ex(sprintf("
CREATE TEMP TABLE rmh AS
WITH fk AS (
  SELECT (\"PSTV01\")::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab,
    year::int yr, \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL09\"::int htype, \"FKL07\"::int own, \"FKL11\"::int poli, \"FKL23\"::int sev,
    upper(trim(\"FKL19\")) cbg, 'FKRTL' src,
    %s code, %s is_cs, %s is_vag, %s is_deliv_cbg
  FROM reguler.fkrtl WHERE year BETWEEN %d AND %d AND %s
)
SELECT pid,w,sex,birth,seg,kelas,prov,kab,yr,d,dis,lvl,cost,fkl14,htype,own,poli,sev,cbg,src,code,
       is_cs,is_vag,is_deliv_cbg FROM fk
UNION ALL
SELECT pid,w,sex,birth,seg,kelas,prov,kab,yr,d,d dis,'fktp' lvl, NULL::numeric cost, NULL::int fkl14,
       NULL::int htype, NULL::int own, NULL::int poli, NULL::int sev, NULL::text cbg, 'FKTP' src,
       code, false, false, false
FROM ( %s ) z",
  MCODE_FKRTL, CBG_CS, CBG_VAG, CBG_DELIV, YEARS_LO, YEARS_HI, MAT_FKRTL, fktp_union))
ex("CREATE INDEX ON rmh(pid)"); ex("CREATE INDEX ON rmh(pid,d)"); ex("ANALYZE rmh")
nr <- q("SELECT count(*) n, count(DISTINCT pid) p FROM rmh")
lg("rmh rows:", as.character(nr$n), " pid:", as.character(nr$p))

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME): reguler (base) + kia_ibu (cross-sectional depth)",
  case_def="O00-O99 di FKL15A/16/17A/18/SDX ATAU Z34/Z3A/Z32-37/Z39 ATAU delivery INA-CBG (O-6-1x/O-7-1x) ATAU poli Obgyn (FKL11=6); FKTP: FKP15/FKP14A. KB(Z30/31)+bayi(Z38) dikecualikan.",
  years=sprintf("%d-%d (2025 spillover dikecualikan)", YEARS_LO, YEARS_HI),
  weight="PSTV15", cost_field="FKL48 (biaya verifikasi)", denom="WRA perempuan 15-49 (reguler)",
  rank_lab=RANK_LAB)

## ---- WRA denominator per year (reguler women 15-49) -------------------------
lg("WRA denom per year (reguler)")
ex("DROP TABLE IF EXISTS wra")
ex("CREATE TEMP TABLE wra AS
   SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
     \"PSTV15\"::numeric w, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
     \"PSTV10\"::int kab, (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member WHERE \"PSTV05\"::int=2
     AND (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date)) BETWEEN 15 AND 49
   ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE wra")
A$wra_denom <- q("SELECT count(*) raw, round(sum(w)) wt FROM wra")
A$wra_prov  <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM wra WHERE prov IS NOT NULL GROUP BY prov")
A$wra_seg   <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM wra WHERE seg IN (1,2,3,4,5) GROUP BY seg")

## ---- reguler served maternal-care users per year (unbiased trend) ----------
lg("reguler served per year + per 1000 WRA")
A$reg_served_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM rmh GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")
A$reg_served_year$rate_per1000_wra <- round(A$reg_served_year$wt_pts /
  as.numeric(A$wra_denom$wt) * 1000, 1)

## ---- reguler deliveries per year (INA-CBG) + CS rate trend ------------------
A$reg_deliv_year <- q(sprintf("SELECT yr,
   count(*) FILTER(WHERE is_deliv_cbg) raw_deliv, round(sum(w) FILTER(WHERE is_deliv_cbg)) wt_deliv,
   count(*) FILTER(WHERE is_cs) raw_cs, round(sum(w) FILTER(WHERE is_cs)) wt_cs,
   round(100.0*count(*) FILTER(WHERE is_cs)/NULLIF(count(*) FILTER(WHERE is_deliv_cbg),0),1) cs_pct,
   round(100.0*sum(w) FILTER(WHERE is_cs)/NULLIF(sum(w) FILTER(WHERE is_deliv_cbg),0),1) cs_pct_wt
   FROM rmh WHERE src='FKRTL' GROUP BY yr ORDER BY yr"))

## ---- reguler maternal vs non-maternal claim volume (cohort physical burden) -
A$reg_util_year <- q("SELECT yr, lvl, count(*) raw, round(sum(w)) wt FROM rmh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))

## ---- 2024 LATEST-YEAR executive snapshot (reguler) -------------------------
lg("2024 executive snapshot")
A$exec_2024 <- q(sprintf("
  WITH d24 AS (SELECT * FROM rmh WHERE yr=2024)
  SELECT
   (SELECT count(DISTINCT pid) FROM d24) served_pts_raw,
   (SELECT round(sum(w)) FROM (SELECT DISTINCT pid, max(w) w FROM d24 GROUP BY pid) z) served_pts_wt,
   (SELECT round(sum(w)) FROM d24 WHERE is_deliv_cbg) deliv_wt,
   (SELECT round(100.0*sum(w) FILTER(WHERE is_cs)/NULLIF(sum(w) FILTER(WHERE is_deliv_cbg),0),1) FROM d24) cs_pct,
   (SELECT round(sum(cost*w)/1e9,1) FROM d24 WHERE cost IS NOT NULL) cost_bil,
   (SELECT count(*) FILTER(WHERE fkl14=3) FROM d24) deaths_raw"))

## ---- equity: served per 1000 WRA by province & segment (reguler ÷ reguler) --
lg("equity served-rate reguler")
A$reg_served_prov <- q("SELECT prov, count(DISTINCT pid) raw, round(sum(w)) wt FROM (
    SELECT pid, prov, max(w) w FROM rmh GROUP BY pid, prov) z WHERE prov IS NOT NULL GROUP BY prov") |>
  left_join(A$wra_prov |> select(prov, wra_wt=wt), by="prov") |>
  left_join(prov_lu, by="prov") |>
  filter(!is.na(wra_wt) & wra_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per1000=round(wt/wra_wt*1000,1)) |> arrange(desc(rate_per1000))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
A$reg_served_seg <- q("SELECT seg, count(DISTINCT pid) raw, round(sum(w)) wt FROM (
    SELECT pid, seg, max(w) w FROM rmh GROUP BY pid, seg) z WHERE seg IN (1,2,3,4,5) GROUP BY seg") |>
  left_join(A$wra_seg |> select(seg, wra_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)], pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(wt/wra_wt*1000,1)) |> arrange(desc(rate_per1000))

## ---- reguler design diagnostics (household sample proof) --------------------
A$design_reg <- q("SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) indiv,
   count(DISTINCT (\"PSTV02\"::bigint)::text) hh FROM reguler.member") |>
   mutate(indiv_per_hh=round(indiv/hh,2))

## ===========================================================================
## PART 2 - KIA_IBU COHORT (cross-sectional depth) ===========================
## ===========================================================================
lg("building kia_ibu maternal universe mh (FKRTL only; cohort has no fktp table)")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("
CREATE TEMP TABLE mh AS
SELECT (\"PSTV01\")::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
  \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab,
  \"PSTV18\"::int dyear, year::int yr, 'FKRTL' src,
  CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
  \"FKL03\"::date d, \"FKL04\"::date dis,
  CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
  \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19\")) cbg,
  \"FKL23\"::int sev, %s code, %s mat_strict, %s is_cs, %s is_vag, %s is_deliv_cbg
FROM kia_ibu.fkrtl WHERE year BETWEEN %d AND %d AND %s",
  MCODE_FKRTL, MAT_STRICT, CBG_CS, CBG_VAG, CBG_DELIV, YEARS_LO, YEARS_HI, MAT_FKRTL))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)")
ex("ALTER TABLE mh ADD COLUMN vtype text"); ex(sprintf("UPDATE mh SET vtype = %s", VTYPE))
ex("ALTER TABLE mh ADD COLUMN grank int"); ex(sprintf("UPDATE mh SET grank = %s", grank("code")))
ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", as.character(nmh$n), " pid:", as.character(nmh$p))
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")
A$meta$mh_rows <- as.numeric(nmh$n); A$meta$mh_pids <- as.numeric(nmh$p)

## kia_ibu design diagnostics + seed
A$design_cohort <- q("SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) indiv,
   count(DISTINCT (\"PSTV02\"::bigint)::text) hh,
   min(\"PSTV16\") seed_lo, max(\"PSTV16\") seed_hi FROM kia_ibu.member") |>
   mutate(indiv_per_hh=round(indiv/hh,2))
A$seed_dist <- q("SELECT \"PSTV16\" seed, count(*) n FROM kia_ibu.member GROUP BY 1 ORDER BY 1")

## ---- cohort flow (STROBE) --------------------------------------------------
A$cohort_flow <- q("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM kia_ibu.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\")::text) FROM kia_ibu.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh) mat_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort")

## ---- patient-level backbone (cohort) ---------------------------------------
lg("cohort patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  sum(cost) total_cost, min(grank) primary_rank,
  bool_or(is_deliv_cbg) ever_delivery, bool_or(is_cs) ever_csection, bool_or(is_vag) ever_vaginal
  FROM mh GROUP BY pid")
lg("cohort patients:", nrow(pt))
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<10|age>60,NA,age),
  age_kat=cut(age,c(-Inf,19,24,29,34,39,Inf),labels=c("<20","20-24","25-29","30-34","35-39",">=40")),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fkrtl=(n_rjtl+n_ritl)>0)
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")

A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- geography (cohort cross-section) ---------------------------------------
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts)) |> head(20)
A$age_dist <- pt |> filter(!is.na(age_kat)) |> count(age_kat, wt=w, name="wt") |>
  left_join(count(filter(pt,!is.na(age_kat)),age_kat,name="raw"),by="age_kat") |>
  mutate(pct=round(100*wt/sum(wt),1))

## ===========================================================================
## PILLAR B - FKTP (primary, REGULER - cohort lacks fktp) ====================
## ===========================================================================
lg("Pillar B FKTP (reguler)")
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM rmh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
A$fktp_dx <- q(sprintf("SELECT %s grank, count(*) raw, round(sum(w)) wt FROM rmh WHERE src='FKTP'
   GROUP BY 1 ORDER BY wt DESC", grank("code"))) |> mutate(grp=factor(glab(grank),levels=RANK_LAB))
ptc <- q("WITH p AS (SELECT pid, bool_or(src='FKTP') f, bool_or(src='FKRTL') r FROM rmh GROUP BY pid)
   SELECT CASE WHEN f AND r THEN 'FKTP + FKRTL' WHEN f THEN 'FKTP saja' WHEN r THEN 'FKRTL saja' END grpc,
   count(*) raw FROM p GROUP BY 1")
A$coverage <- ptc |> mutate(pct=round(100*raw/sum(raw),1)) |> arrange(desc(raw))

## ===========================================================================
## PILLAR C - FKRTL (referral/hospital, cohort depth) ========================
## ===========================================================================
lg("Pillar C FKRTL")
A$visit_rate <- pt |> group_by(grp) |>
  summarise(n_pts=n(), mean_rjtl=round(mean(n_rjtl),1), mean_ritl=round(mean(n_ritl),2),
    mean_total=round(mean(visits_total),1), pct_ever_inp=round(100*mean(any_inp),1), .groups="drop") |>
  arrange(desc(n_pts))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND mat_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 120) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$care_setting <- q("SELECT CASE WHEN htype BETWEEN 1 AND 12 THEN 'RS Umum' WHEN htype=25 THEN 'Klinik'
    WHEN htype IN (13,14,15,16,17,19,20,21,22,23,24,26) THEN 'RS Khusus' ELSE 'Lainnya' END setting,
    count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC") |>
  mutate(pct=round(100*wt/sum(wt),1))
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC") |>
  mutate(pct=round(100*wt/sum(wt),1))
A$cs_by_class <- q(sprintf("SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lainnya' END kelas_rs,
   count(*) FILTER(WHERE %s) cs, count(*) FILTER(WHERE %s) deliv,
   round(100.0*count(*) FILTER(WHERE %s)/NULLIF(count(*) FILTER(WHERE %s),0),1) cs_pct
   FROM mh WHERE src='FKRTL' AND %s GROUP BY 1 HAVING count(*) FILTER(WHERE %s)>=50 ORDER BY deliv DESC",
   "is_cs","is_deliv_cbg","is_cs","is_deliv_cbg","is_deliv_cbg","is_deliv_cbg"))

## ===========================================================================
## PILLAR D - referral & connectivity (cohort) ===============================
## ===========================================================================
lg("Pillar D referral")
A$referral_rate_year <- q(sprintf("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM kia_ibu.fkrtl WHERE year BETWEEN %d AND %d GROUP BY yr ORDER BY yr", YEARS_LO, YEARS_HI))
A$referrer_type <- q(sprintf("SELECT \"FKL28\"::int code, count(*) raw FROM kia_ibu.fkrtl
   WHERE year BETWEEN %d AND %d AND \"FKL10\"=2 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC", YEARS_LO, YEARS_HI)) |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Bidan/Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q(sprintf("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM kia_ibu.fkrtl WHERE year BETWEEN %d AND %d AND \"FKL10\"=2 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98", YEARS_LO, YEARS_HI))
## obstetric-emergency referral pathway: % of inpatient maternal admissions via FKTP referral
A$emerg_referral <- q(sprintf("SELECT
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp,
   count(*) n_inp_mat
   FROM kia_ibu.fkrtl WHERE year BETWEEN %d AND %d AND \"FKL10\"=2 AND %s", YEARS_LO, YEARS_HI, MAT_STRICT))

## ===========================================================================
## PILLAR E - member <-> facility geography (cohort) =========================
## ===========================================================================
lg("Pillar E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM kia_ibu.member WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM kia_ibu.member WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=100") |>
  left_join(prov_lu, by="prov") |> filter(!is.na(prov_name)) |> arrange(pct_same_kab)

lg("PART1+2 base done; continuing to Pillar F (quality)")

## ===========================================================================
## PILLAR F - PROCESS, QUALITY & OUTCOME (maternal indicators, cohort depth) ==
## ===========================================================================
N_MAT <- nrow(pt); A$n_mat_pts <- N_MAT
lg("Pillar F: typology")
A$visit_typology <- q("SELECT vtype, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' AND vtype IS NOT NULL GROUP BY vtype ORDER BY wt DESC") |>
  mutate(pct=round(100*wt/sum(wt),1))

## --- F1 delivery mode & CS rate (INA-CBG; cross-sectional cohort) -----------
lg("Pillar F: delivery mode + CS")
A$delivery_mode <- q(sprintf("SELECT CASE WHEN %s THEN 'Sesar (O-6-10/O-7-10)' ELSE 'Vaginal (O-6-11/12/13)' END mode,
   count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' AND is_deliv_cbg GROUP BY 1 ORDER BY wt DESC", "is_cs")) |>
  mutate(pct=round(100*wt/sum(wt),1))
A$cs_overall <- q(sprintf("SELECT count(*) FILTER(WHERE %s) cs, count(*) FILTER(WHERE %s) deliv,
   round(100.0*count(*) FILTER(WHERE %s)/NULLIF(count(*) FILTER(WHERE %s),0),1) cs_pct,
   round(100.0*sum(w) FILTER(WHERE %s)/NULLIF(sum(w) FILTER(WHERE %s),0),1) cs_pct_wt
   FROM mh WHERE src='FKRTL'", "is_cs","is_deliv_cbg","is_cs","is_deliv_cbg","is_cs","is_deliv_cbg"))
A$cs_by_segment <- q(sprintf("SELECT CASE WHEN seg IN (2,3) THEN 'PBI (Disubsidi)' WHEN seg IN (1,4,5) THEN 'Non-PBI' ELSE 'Missing' END segmen,
   count(*) FILTER(WHERE %s) cs, count(*) FILTER(WHERE %s) deliv,
   round(100.0*sum(w) FILTER(WHERE %s)/NULLIF(sum(w) FILTER(WHERE %s),0),1) cs_pct_wt
   FROM mh WHERE src='FKRTL' AND %s GROUP BY 1 ORDER BY cs_pct_wt DESC",
   "is_cs","is_deliv_cbg","is_cs","is_deliv_cbg","is_deliv_cbg")) |> filter(segmen!="Missing")
A$cs_by_kelas <- q(sprintf("SELECT \"kelas_lab\" kelas, cs, deliv, cs_pct_wt FROM (
   SELECT CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' ELSE 'Missing' END kelas_lab,
     count(*) FILTER(WHERE %s) cs, count(*) FILTER(WHERE %s) deliv,
     round(100.0*sum(w) FILTER(WHERE %s)/NULLIF(sum(w) FILTER(WHERE %s),0),1) cs_pct_wt
   FROM mh WHERE src='FKRTL' AND %s GROUP BY 1) z WHERE kelas_lab<>'Missing' ORDER BY cs_pct_wt DESC",
   "is_cs","is_deliv_cbg","is_cs","is_deliv_cbg","is_deliv_cbg"))
A$cs_by_prov <- q(sprintf("SELECT prov, count(*) FILTER(WHERE %s) cs, count(*) FILTER(WHERE %s) deliv,
   round(100.0*sum(w) FILTER(WHERE %s)/NULLIF(sum(w) FILTER(WHERE %s),0),1) cs_pct_wt
   FROM mh WHERE src='FKRTL' AND %s GROUP BY prov HAVING count(*) FILTER(WHERE %s)>=100",
   "is_cs","is_deliv_cbg","is_cs","is_deliv_cbg","is_deliv_cbg","is_deliv_cbg")) |>
  left_join(prov_lu, by="prov") |> filter(!is.na(prov_name)) |> arrange(desc(cs_pct_wt))

## --- F2 obstetric morbidity prevalence among maternal cohort ----------------
lg("Pillar F: morbidity (FKL15A+SDX scan)")
A$morbidity <- q(sprintf("
  WITH s AS (SELECT (f.\"PSTV01\")::text pid,
       upper(left(trim(f.\"FKL15A\"),3)) c1, upper(left(trim(f.\"FKL16\"),4)) c2,
       upper(left(trim(f.\"FKL17A\"),3)) c3, upper(f.\"SDX\") sx
     FROM kia_ibu.fkrtl f JOIN mhpid p ON (f.\"PSTV01\")::text=p.pid WHERE f.year BETWEEN %d AND %d)
  SELECT
   count(DISTINCT CASE WHEN c1 IN ('O11','O14','O15') OR c3 IN ('O11','O14','O15') OR sx ~ '(^|[^A-Z])O1[145]' THEN pid END) severe_pe,
   count(DISTINCT CASE WHEN c1='O15' OR c3='O15' OR sx ~ '(^|[^A-Z])O15' THEN pid END) eclampsia,
   count(DISTINCT CASE WHEN c1 ~ '^O1[0-6]' OR c3 ~ '^O1[0-6]' OR sx ~ '(^|[^A-Z])O1[0-6]' THEN pid END) htn_preg,
   count(DISTINCT CASE WHEN c1='O13' OR c3='O13' OR sx ~ '(^|[^A-Z])O13' THEN pid END) gest_htn,
   count(DISTINCT CASE WHEN c1 IN ('O67','O72') OR c3 IN ('O67','O72') OR sx ~ '(^|[^A-Z])O(67|72)' THEN pid END) pph,
   count(DISTINCT CASE WHEN c1 IN ('O44','O45','O46') OR c3 IN ('O44','O45','O46') OR sx ~ '(^|[^A-Z])O4[456]' THEN pid END) aph,
   count(DISTINCT CASE WHEN c1='O85' OR c3='O85' OR sx ~ '(^|[^A-Z])O85' THEN pid END) sepsis,
   count(DISTINCT CASE WHEN c1 ~ '^O8[5-9]' OR c1 IN ('O90','O91') OR c3 ~ '^O8[5-9]' OR sx ~ '(^|[^A-Z])O8[5-9]' THEN pid END) puerperal,
   count(DISTINCT CASE WHEN c1 ~ '^O6[3-6]' OR c3 ~ '^O6[3-6]' OR sx ~ '(^|[^A-Z])O6[3-6]' THEN pid END) obstructed,
   count(DISTINCT CASE WHEN c1 ~ '^O0[3-6]' OR c3 ~ '^O0[3-6]' OR sx ~ '(^|[^A-Z])O0[3-6]' THEN pid END) abortion,
   count(DISTINCT CASE WHEN c1='O00' OR c3='O00' OR sx ~ '(^|[^A-Z])O00' THEN pid END) ectopic,
   count(DISTINCT CASE WHEN c1='O990' OR c2='O990' OR c1='D50' OR c3='O990' OR sx ~ '(^|[^A-Z])(O990|D50)' THEN pid END) anaemia,
   count(DISTINCT CASE WHEN c1='O24' OR c3='O24' OR sx ~ '(^|[^A-Z])O24' THEN pid END) gdm,
   count(DISTINCT CASE WHEN c1='O60' OR c3='O60' OR sx ~ '(^|[^A-Z])O60' THEN pid END) preterm,
   count(DISTINCT CASE WHEN c1='O42' OR c3='O42' OR sx ~ '(^|[^A-Z])O42' THEN pid END) prom
   FROM s", YEARS_LO, YEARS_HI)) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(kondisi=recode(key,
    severe_pe="Pre-eklampsia berat/eklampsia (O11,O14,O15)", eclampsia="Eklampsia (O15)",
    htn_preg="Hipertensi dalam kehamilan (O10-16)", gest_htn="Hipertensi gestasional/PE (O13)",
    pph="Perdarahan pascasalin (O67,O72)", aph="Perdarahan antepartum (O44-46)",
    sepsis="Sepsis maternal (O85)", puerperal="Komplikasi puerperium (O85-91)",
    obstructed="Persalinan macet (O63-66)", abortion="Abortus/keguguran (O03-06)",
    ectopic="Kehamilan ektopik (O00)", anaemia="Anemia dalam kehamilan (O99.0/D50)",
    gdm="Diabetes gestasional (O24)", preterm="Persalinan preterm (O60)",
    prom="Ketuban pecah dini (O42)"),
    pct=round(100*n_pts/N_MAT,1)) |> arrange(desc(n_pts)) |> select(kondisi,n_pts,pct)

## --- F3 ANC per delivery episode (anchor on FKRTL delivery-CBG) -------------
lg("Pillar F: ANC per episode + trimester")
ex("DROP TABLE IF EXISTS delep")
ex(sprintf("CREATE TEMP TABLE delep AS
   SELECT pid, d ddate, max(dis) ddis, max(w) w, max(seg) seg, max(prov) prov
   FROM mh WHERE is_deliv_cbg AND src='FKRTL' AND d IS NOT NULL GROUP BY pid, d"))
ex("CREATE INDEX ON delep(pid)"); ex("CREATE INDEX ON delep(pid,ddate)"); ex("ANALYZE delep")
A$delep_n <- q("SELECT count(*) n_ep, count(DISTINCT pid) n_women FROM delep")
ANCP <- "WITH anc AS (
   SELECT e.pid, e.ddate, e.w, e.seg, e.prov,
     count(DISTINCT m.d) nanc,
     count(DISTINCT m.d) FILTER (WHERE (e.ddate-m.d) BETWEEN 189 AND 300) t1,
     count(DISTINCT m.d) FILTER (WHERE (e.ddate-m.d) BETWEEN 92 AND 188)  t2,
     count(DISTINCT m.d) FILTER (WHERE (e.ddate-m.d) BETWEEN 1 AND 91)    t3,
     max(e.ddate-m.d) first_dbd
   FROM delep e LEFT JOIN mh m ON m.pid=e.pid
     AND (m.vtype='ANC/Pengawasan kehamilan' OR m.code ~ '^O')
     AND m.d < e.ddate AND m.d >= e.ddate-300
   GROUP BY e.pid, e.ddate, e.w, e.seg, e.prov)"
A$anc_ind <- q(paste0(ANCP, "
   SELECT count(*) n_ep, round(avg(nanc)::numeric,1) mean_anc,
     percentile_cont(0.5) WITHIN GROUP (ORDER BY nanc) med_anc,
     round(100.0*count(*) FILTER(WHERE nanc>=1)/count(*),1) k1,
     round(100.0*count(*) FILTER(WHERE nanc>=4)/count(*),1) k4,
     round(100.0*count(*) FILTER(WHERE nanc>=6)/count(*),1) k6,
     round(100.0*count(*) FILTER(WHERE nanc=0)/count(*),1) zero,
     round(100.0*count(*) FILTER(WHERE first_dbd>=189)/count(*),1) early_t1,
     round(avg(t1)::numeric,2) mean_t1, round(avg(t2)::numeric,2) mean_t2, round(avg(t3)::numeric,2) mean_t3
   FROM anc"))
A$anc_dist <- q(paste0(ANCP, "
   SELECT CASE WHEN nanc=0 THEN '0' WHEN nanc BETWEEN 1 AND 3 THEN '1-3'
     WHEN nanc BETWEEN 4 AND 5 THEN '4-5' WHEN nanc BETWEEN 6 AND 7 THEN '6-7' ELSE '8+' END anc_grp,
   count(*) n_women FROM anc GROUP BY 1")) |> mutate(pct=round(100*n_women/sum(n_women),1))
A$anc_trim <- data.frame(trimester=c("Trimester 1","Trimester 2","Trimester 3"),
   mean_contacts=c(A$anc_ind$mean_t1, A$anc_ind$mean_t2, A$anc_ind$mean_t3), who_target=c(1,2,5))
A$anc_by_seg <- q(paste0(ANCP, "
   SELECT CASE WHEN seg IN (2,3) THEN 'PBI (Disubsidi)' WHEN seg IN (1,4,5) THEN 'Non-PBI' ELSE 'Missing' END segmen,
     count(*) n_ep, round(avg(nanc)::numeric,1) mean_anc,
     round(100.0*count(*) FILTER(WHERE nanc>=4)/count(*),1) k4,
     round(100.0*count(*) FILTER(WHERE first_dbd>=189)/count(*),1) early_t1
   FROM anc GROUP BY 1")) |> filter(segmen!="Missing") |> arrange(desc(k4))

## --- F4 PNC contact within 42d post-discharge ------------------------------
lg("Pillar F: PNC")
A$pnc_ind <- q("WITH pnc AS (
   SELECT e.pid, e.ddate,
     count(DISTINCT m.d) npnc,
     count(DISTINCT m.d) FILTER (WHERE (m.d-e.ddis) BETWEEN 0 AND 7)  w_7d,
     count(DISTINCT m.d) FILTER (WHERE (m.d-e.ddis) BETWEEN 8 AND 28) w_28d,
     count(DISTINCT m.d) FILTER (WHERE (m.d-e.ddis) BETWEEN 29 AND 42) w_42d
   FROM delep e LEFT JOIN mh m ON m.pid=e.pid
     AND (m.code='Z39' OR m.vtype='Pascapersalinan/Nifas')
     AND e.ddis IS NOT NULL AND m.d > e.ddis AND m.d <= e.ddis+42
   GROUP BY e.pid, e.ddate)
   SELECT count(*) n_ep,
     round(100.0*count(*) FILTER(WHERE npnc>=1)/count(*),1) any_pnc,
     round(100.0*count(*) FILTER(WHERE w_7d>=1)/count(*),1)  pnc_7d,
     round(100.0*count(*) FILTER(WHERE w_28d>=1)/count(*),1) pnc_8_28d,
     round(100.0*count(*) FILTER(WHERE w_42d>=1)/count(*),1) pnc_29_42d
   FROM pnc")

## --- F5 maternal mortality proxy + near-miss -------------------------------
lg("Pillar F: mortality + near-miss")
A$mat_death_overall <- q("SELECT count(*) raw_deaths, round(sum(w)) wt_deaths, count(DISTINCT pid) pts_died
   FROM mh WHERE src='FKRTL' AND fkl14=3")
A$mat_death_year <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
   WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mmr_proxy <- q(sprintf("SELECT
   (SELECT count(*) FROM mh WHERE src='FKRTL' AND fkl14=3) deaths,
   (SELECT count(*) FROM mh WHERE src='FKRTL' AND %s) deliveries", "is_deliv_cbg"))
A$death_cause <- q("SELECT grank, count(*) raw FROM mh WHERE src='FKRTL' AND fkl14=3 GROUP BY grank ORDER BY raw DESC") |>
  mutate(grp=glab(grank))
A$near_miss <- q(sprintf("SELECT
   count(*) FILTER(WHERE lvl='fkrtl_inp' AND grank IN (1,2,4) AND (sev=4 OR fkl14=3)) near_miss,
   count(*) FILTER(WHERE src='FKRTL' AND %s) deliveries FROM mh", "is_deliv_cbg"))

## --- F6 Robson tergeneralisasi (proxy, woman-level) -------------------------
lg("Pillar F: Robson proxy")
A$robson <- q(sprintf("
WITH d AS (
  SELECT (f.\"PSTV01\")::text pid,
    bool_or(%s) is_cs,
    bool_or(upper(left(trim(f.\"FKL16\"),4)) ~ '^O342' OR upper(f.\"SDX\") ~ '(^|[^A-Z])O342') prev_cs,
    bool_or(upper(left(trim(f.\"FKL15A\"),3)) IN ('O30','O84') OR upper(left(trim(f.\"FKL16\"),3))='O30'
       OR upper(f.\"SDX\") ~ '(^|[^A-Z])O30') multiple,
    bool_or(upper(left(trim(f.\"FKL16\"),4)) ~ '^O321' OR upper(left(trim(f.\"FKL15A\"),3))='O32'
       OR upper(f.\"SDX\") ~ '(^|[^A-Z])O32') breech,
    bool_or(upper(left(trim(f.\"FKL15A\"),3))='O60' OR upper(f.\"SDX\") ~ '(^|[^A-Z])O60') preterm
  FROM kia_ibu.fkrtl f JOIN mhpid p ON (f.\"PSTV01\")::text=p.pid
  WHERE f.year BETWEEN %d AND %d AND %s GROUP BY 1),
g AS (SELECT CASE
    WHEN multiple THEN 'R8 Kehamilan multipel'
    WHEN breech THEN 'R6-7-9 Sungsang/presentasi abnormal'
    WHEN preterm THEN 'R10 Preterm (sefalik tunggal)'
    WHEN prev_cs THEN 'R5 Bekas sesar'
    ELSE 'R1-4 Term sefalik tunggal (tanpa scar)' END robson, is_cs FROM d)
SELECT robson, count(*) n_deliv, count(*) FILTER(WHERE is_cs) n_cs,
   round(100.0*count(*) FILTER(WHERE is_cs)/count(*),1) cs_pct,
   round(100.0*count(*)/sum(count(*)) OVER (),1) grp_share
FROM g GROUP BY robson ORDER BY n_deliv DESC", CBG_CS, YEARS_LO, YEARS_HI, CBG_DELIV))

## ===========================================================================
## PILLAR G - comorbidity / physical burden (cohort) ========================
## ===========================================================================
lg("Pillar G comorbidity")
A$comorbid <- q(sprintf("SELECT
   count(DISTINCT CASE WHEN c ~ '^E1[0-4]' OR sx ~ '(^|[^A-Z])E1[0-4]' THEN pid END) dm,
   count(DISTINCT CASE WHEN c ~ '^I1[0-5]' OR sx ~ '(^|[^A-Z])I1[0-5]' THEN pid END) ht,
   count(DISTINCT CASE WHEN c ~ '^D5' OR sx ~ '(^|[^A-Z])D5' THEN pid END) anemia,
   count(DISTINCT CASE WHEN c ~ '^A1[5-9]' OR sx ~ '(^|[^A-Z])A1[5-9]' THEN pid END) tb,
   count(DISTINCT CASE WHEN c ~ '^B2[0-4]' OR sx ~ '(^|[^A-Z])B2[0-4]' THEN pid END) hiv,
   count(DISTINCT CASE WHEN c ~ '^N' OR sx ~ '(^|[^A-Z])N[0-9]' THEN pid END) gu,
   count(DISTINCT CASE WHEN c ~ '^F' OR sx ~ '(^|[^A-Z])F[0-9]' THEN pid END) mental
  FROM (SELECT (f.\"PSTV01\")::text pid, upper(left(trim(f.\"FKL15A\"),3)) c, upper(f.\"SDX\") sx
        FROM kia_ibu.fkrtl f JOIN mhpid p ON (f.\"PSTV01\")::text=p.pid
        WHERE f.year BETWEEN %d AND %d) z", YEARS_LO, YEARS_HI)) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, dm="Diabetes (E10-14)", ht="Hipertensi kronik (I10-15)",
    anemia="Anemia (D50-D59)", tb="Tuberkulosis (A15-19)", hiv="HIV (B20-24)",
    gu="Genitourinari (N)", mental="Gangguan jiwa (F)"),
    pct=round(100*n_pts/N_MAT,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)

## ===========================================================================
## PILLAR H - economics (cohort, FKL48) ======================================
## ===========================================================================
lg("Pillar H cost (FKL48)")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_delivery <- q(sprintf("SELECT CASE WHEN %s THEN 'Sesar' WHEN %s THEN 'Vaginal' END mode,
   count(*) n_claims, round(avg(cost)) mean_cost,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost,
   round(sum(cost*w)/1e9,2) total_bil_idr
   FROM mh WHERE src='FKRTL' AND is_deliv_cbg AND cost IS NOT NULL GROUP BY 1 ORDER BY mean_cost DESC",
   "is_cs","is_vag")) |> filter(!is.na(mode))
A$cost_group <- q("SELECT grank, CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
  count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY grank,setting ORDER BY grank,setting") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY n_claims DESC LIMIT 15")
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
## CS cost share of all delivery cost
csh <- A$cost_delivery
A$cs_cost_share <- if(nrow(csh)==2) round(100*csh$total_bil_idr[csh$mode=="Sesar"]/sum(csh$total_bil_idr),1) else NA

## ===========================================================================
## Table 1 - characteristics (FKTP · FKRTL · Overall · WRA general pop) ======
## ===========================================================================
lg("Table 1 + general pop dist (WRA)")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Kelompok Usia' chr, CASE WHEN age<20 THEN '<20' WHEN age<25 THEN '20-24' WHEN age<30 THEN '25-29'
       WHEN age<35 THEN '30-34' WHEN age<40 THEN '35-39' ELSE '>=40' END level FROM wra
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM wra WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM wra WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM wra WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE) |> rename(Overall=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- fr |> full_join(o,by=c("char","level")) |> full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(A$wra_denom$wt)),
  raw=c(sum(pt$any_fkrtl), nrow(pt), as.numeric(A$wra_denom$raw)))

## ===========================================================================
## PILLAR I - equity & representation vs WRA =================================
## ===========================================================================
lg("Pillar I equity")
A$equity_segment <- pt |> filter(pbi!="Missing") |> group_by(pbi) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_visits=round(mean(visits_total),1),
    pct_inp=round(100*mean(any_inp),1), pct_cs=round(100*mean(ever_csection),1),
    median_cost=round(median(total_cost,na.rm=TRUE)), .groups="drop")
A$equity_island <- pt |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_visits=round(mean(visits_total),1),
    pct_inp=round(100*mean(any_inp),1), pct_cs=round(100*mean(ever_csection),1), .groups="drop") |>
  arrange(desc(wt_pts))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0 & !is.na(Overall)) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)

## ===========================================================================
## finalize: save bundle ONCE ================================================
## ===========================================================================
A$pt <- pt
saveRDS(A, file.path(OUT,"maternal_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n"); print(A$cohort_flow)
cat("\nCS rate overall (cohort):\n"); print(A$cs_overall)
cat("\nReguler CS trend:\n"); print(A$reg_deliv_year[,c("yr","cs_pct_wt")])
cat("\n2024 exec:\n"); print(A$exec_2024)
cat("\nMorbidity top:\n"); print(head(A$morbidity,6))
cat("\nANC:\n"); print(A$anc_ind[,c("mean_anc","k1","k4","k6")])
cat("\nMaternal deaths:\n"); print(A$mat_death_overall); print(A$mmr_proxy)
cat("\nServed/1000 WRA by year:\n"); print(A$reg_served_year)
cat("DONE\n")
