# Step 8. The number register: every number quoted in the text of the paper is computed here once and read in the text as N$key$text. The numbers
# come from the aggregate tables of list A (R/05_load.R), from the patient table pt, or, for numbers of the literature, from the source named in the
# comment of the line. Reads list A and the helpers of R/07_text_helpers.R; writes nothing (outputs/_numbers.csv is written at the end of the render).

reg <- function(key, value, text) invisible(num(key, value, text))
get1 <- function(df, col, ...) { w <- Reduce(`&`, list(...), TRUE); w[is.na(w)] <- FALSE; v <- df[[col]][w]; stopifnot(length(v) == 1); v }
cnt <- function(key, x) reg(key, x, nf(x, 0))                   # a count
shr <- function(key, x, d = 1) reg(key, x, pc(x, d))            # a share, x already in per cent
dec <- function(key, x, d = 1) reg(key, x, nf(x, d))            # a number with d decimals

## ---- cohort, samples and checks ----------------------------------------------------------------------------------------
cnt("n_cohort", A$cohort_flow$analytic_cohort); cnt("n_member_cohort", A$cohort_flow$member_cohort); cnt("n_fkrtl_any", A$cohort_flow$any_fkrtl_claim)
cnt("w_cohort", A$table1_n$wt[A$table1_n$kolom == "Overall"]); cnt("n_wra_raw", A$table1_n$raw[A$table1_n$kolom == "GeneralPop"])
cnt("reg_indiv", A$design_reg$indiv); cnt("reg_hh", A$design_reg$hh); dec("reg_per_hh", A$design_reg$indiv_per_hh, 1); dec("coh_per_hh", A$design_cohort$indiv_per_hh, 1)
sd_ <- A$seed_dist; shr("seed_share", 100 * sum(sd_$n[sd_$seed >= 2018 & sd_$seed <= 2022]) / sum(sd_$n))
mf <- read.csv("data/hospital_claims_manifest.csv", stringsAsFactors = FALSE); cnt("raw_rows", mf$rows[1])
cnt("g23_diff", nrow(A$g23_changes))
cnt("g23_excess", A$g23_nullrule$conditions_excess_in_3plus)
cnt("cond_total", sum(A$comorbid$n_pts))
mmr <- A$multimorbidity; cnt("cond_counted3", sum(mmr$raw[mmr$cc == "1"]) + 2 * sum(mmr$raw[mmr$cc == "2"]) + 3 * sum(mmr$raw[mmr$cc == "3+"]))
cnt("val_ok", sum(A$validator$status == "OK")); cnt("val_n", nrow(A$validator))
cnt("wra_total", A$wra_denom$wt)
cnt("wra_papeg", A$service_deserts$member_wt[A$service_deserts$prov_name == "Papua Pegunungan"])
reg("rate_papeg", A$service_deserts$per_1000[A$service_deserts$prov_name == "Papua Pegunungan"], nf(A$service_deserts$per_1000[A$service_deserts$prov_name == "Papua Pegunungan"], 0))

## ---- RQ1: mothers served, deliveries, caesarean ratio ---------------------------------------------------------------------
sy <- A$reg_served_year
for (y in c(15, 19, 21, 22, 24)) cnt(paste0("w", y), get1(sy, "wt_pts", sy$yr == 2000 + y))
cnt("raw15", get1(sy, "raw_pts", sy$yr == 2015)); cnt("raw24", get1(sy, "raw_pts", sy$yr == 2024))
dec("w_fold", N$w24$value / N$w15$value, 1); shr("pand_drop", 100 * (1 - N$w21$value / N$w19$value))
dec("rate15", get1(sy, "rate_per1000_wra", sy$yr == 2015), 1); dec("rate24", get1(sy, "rate_per1000_wra", sy$yr == 2024), 1)
dy <- A$reg_deliv_year
cnt("deliv17", get1(dy, "wt_deliv", dy$yr == 2017)); cnt("deliv24", get1(dy, "wt_deliv", dy$yr == 2024)); dec("deliv_fold", N$deliv24$value / N$deliv17$value, 1)
for (y in c(17, 18, 22, 23, 24)) shr(paste0("cs", y), get1(dy, "cs_pct_wt", dy$yr == 2000 + y))
shr("cs_growth", 100 * (get1(dy, "wt_cs", dy$yr == 2024) - get1(dy, "wt_cs", dy$yr == 2017)) / (N$deliv24$value - N$deliv17$value))
cnt("deaths24", A$exec_2024$deaths_raw)

## ---- RQ2: profile and geography ------------------------------------------------------------------------------------------
t1 <- A$table1
t1v <- function(ch, lv, col) get1(t1, col, t1$char == ch, t1$level == lv)
ag <- "Kelompok Usia"; sg_ <- "Segmentasi (Membership)"; kl <- "Kelas Rawat"; pu <- "Pulau"
shr("age2534", t1v(ag, "25-29", "Overall") + t1v(ag, "30-34", "Overall")); shr("age2534_wra", t1v(ag, "25-29", "GeneralPop") + t1v(ag, "30-34", "GeneralPop"))
shr("age40", t1v(ag, ">=40", "Overall")); shr("age40_wra", t1v(ag, ">=40", "GeneralPop")); shr("age2529", t1v(ag, "25-29", "Overall")); shr("age_u20", t1v(ag, "<20", "Overall"))
shr("age35p", t1v(ag, "35-39", "Overall") + t1v(ag, ">=40", "Overall"))
shr("ppu_c", t1v(sg_, "PPU", "Overall")); shr("ppu_w", t1v(sg_, "PPU", "GeneralPop")); shr("pbpu_c", t1v(sg_, "PBPU (Mandiri)", "Overall")); shr("pbpu_w", t1v(sg_, "PBPU (Mandiri)", "GeneralPop"))
shr("sub_c", t1v(sg_, "PBI APBN", "Overall") + t1v(sg_, "PBI APBD", "Overall")); shr("sub_w", t1v(sg_, "PBI APBN", "GeneralPop") + t1v(sg_, "PBI APBD", "GeneralPop"))
shr("c3_c", t1v(kl, "Kelas III", "Overall")); shr("c3_w", t1v(kl, "Kelas III", "GeneralPop"))
shr("java_w", t1v(pu, "Jawa", "GeneralPop")); shr("mp_w", t1v(pu, "Maluku-Papua", "GeneralPop"))
gi <- A$geo_island; gip <- function(i) get1(gi, "pct", gi$island == i)
shr("java_c", gip("Jawa")); shr("mp_c", gip("Maluku-Papua")); shr("sum_c", gip("Sumatera")); shr("sul_c", gip("Sulawesi")); shr("kal_c", gip("Kalimantan")); shr("bnt_c", gip("Bali-Nusra"))
gp <- A$geo_prov; shr("java3", 100 * sum(gp$wt_pts[gp$prov_name %in% c("Jawa Barat", "Jawa Tengah", "Jawa Timur")]) / sum(gp$wt_pts))
cnt("java_districts", sum(substr(as.character(A$district_prev$kab), 1, 1) == "3"))

## ---- RQ3: pathway --------------------------------------------------------------------------------------------------------
cv <- A$coverage; cvp <- function(g) get1(cv, "pct", cv$grpc == g)
shr("cov_both", cvp("FKTP + FKRTL")); shr("cov_fkrtl", cvp("FKRTL saja")); shr("cov_fktp", cvp("FKTP saja")); shr("cov_one", cvp("FKRTL saja") + cvp("FKTP saja"))
fy <- A$fktp_year; cnt("fktp15", get1(fy, "wt", fy$yr == 2015)); cnt("fktp24", get1(fy, "wt", fy$yr == 2024))
uy <- A$reg_util_year; u <- function(l, y) get1(uy, "wt", uy$lvl == l, uy$yr == y)
dec("fktp_fold", u("fktp", 2024) / u("fktp", 2015), 1); dec("out_fold", u("fkrtl_out", 2024) / u("fkrtl_out", 2015), 1); dec("inp_fold", u("fkrtl_inp", 2024) / u("fkrtl_inp", 2015), 1)
rt <- A$referrer_type; rtp <- function(p) get1(rt, "pct", rt$perujuk == p)
shr("ref_hosp", rtp("Rumah Sakit")); shr("ref_pusk", rtp("Puskesmas")); shr("ref_klinik", rtp("Klinik Pratama")); cnt("ref_tot", sum(rt$raw))
reg("ref_inp_fktp", A$emerg_referral$pct_via_fktp, pc(A$emerg_referral$pct_via_fktp, 0)); cnt("ref_inp_n", A$emerg_referral$n_inp_mat)
rr <- A$referral_rate_year; for (y in c(15, 16, 18, 24)) shr(paste0("refyr", y), get1(rr, "pct_via_fktp", rr$yr == 2000 + y))
rg_ <- A$referral_geo; shr("refgeo_same", 100 * rg_$same_kab / rg_$tot); shr("refgeo_kab", 100 * rg_$cross_kab / rg_$tot); shr("refgeo_prov", 100 * rg_$cross_prov / rg_$tot)
shr("res_same", A$geo_resfac$pct_same_kab); shr("res_cross_kab", A$geo_resfac$pct_cross_kab); shr("res_cross_prov", A$geo_resfac$pct_cross_prov)
od <- A$geo_outdistrict; odp <- function(i) get1(od, "pct_cross_prov", od$island == i)
shr("out_mp", odp("Maluku-Papua")); shr("out_java", odp("Jawa")); shr("out_sum", odp("Sumatera")); shr("out_sul", odp("Sulawesi")); shr("out_kal", odp("Kalimantan")); shr("out_bnt", odp("Bali-Nusra"))
dec("out_ratio", N$out_mp$value / N$out_java$value, 1)
shr("mf_kab", A$mf_geo$same_kab); shr("mf_prov", A$mf_geo$same_prov); cnt("mf_tot", A$mf_geo$tot)
mfp <- A$mf_geo_prov; shr("mf_papua", get1(mfp, "pct_same_kab", mfp$prov_name == "Papua")); shr("mf_dki", get1(mfp, "pct_same_kab", mfp$prov_name == "DKI Jakarta"))

## ---- RQ4: reasons for care -----------------------------------------------------------------------------------------------
st <- A$strata_patient; stp <- function(p) get1(st, "pct_w", as.character(st$grp) == p)
shr("st_other", stp("Komplikasi Kehamilan Lain (O20-O48,O92-99)")); shr("st_deliv", stp("Persalinan & ANC (O80-84,O09,Z3x)")); shr("st_obstr", stp("Persalinan Macet & Komplikasi Intrapartum (O60-O77)"))
shr("st_eclamp", stp("Eklampsia & PE Berat (O11,O14,O15)")); shr("st_haem", stp("Perdarahan Obstetrik (O44-46,O67,O72)"))
shr("st_two", N$st_other$value + N$st_deliv$value); shr("st_eh", N$st_eclamp$value + N$st_haem$value)
vt <- A$visit_typology; vtp <- function(p) get1(vt, "pct", vt$vtype == p)
shr("typ_comp", vtp("Komplikasi kehamilan (ante/intrapartum)")); shr("typ_anc", vtp("ANC/Pengawasan kehamilan")); shr("typ_deliv", vtp("Persalinan (O80-O84)")); shr("typ_puer", vtp("Pascapersalinan/Nifas"))
cs_ <- A$care_setting; ow <- A$ownership
shr("set_gen", get1(cs_, "pct", cs_$setting == "RS Umum")); shr("set_spec", get1(cs_, "pct", cs_$setting == "RS Khusus")); shr("own_priv", get1(ow, "pct", ow$owner == "Swasta")); shr("own_pub", get1(ow, "pct", ow$owner == "Publik"))
lo <- A$los; lp <- function(p) get1(lo, "mean_los", as.character(lo$grp) == p)
dec("los_lo", min(lo$mean_los), 1); dec("los_hi", max(lo$mean_los), 1)
stopifnot(lp("Kehamilan Abortif/Ektopik (O00-O08)") == min(lo$mean_los), lp("Sepsis & Komplikasi Puerperium (O85-91,O98)") == max(lo$mean_los))   # the groups named in the text
dec("los_ecl", lp("Eklampsia & PE Berat (O11,O14,O15)"), 1); dec("los_deliv", lp("Persalinan & ANC (O80-84,O09,Z3x)"), 1); dec("los_obstr", lp("Persalinan Macet & Komplikasi Intrapartum (O60-O77)"), 1)

## ---- RQ5: delivery, antenatal and postnatal care -------------------------------------------------------------------------
shr("cs_coh", A$cs_overall$cs_pct_wt); shr("cs_coh_s", A$cs_overall$cs_pct)
dmo <- A$delivery_mode; cnt("dm_cs_w", dmo$wt[grepl("^Sesar", dmo$mode)]); cnt("dm_vag_w", dmo$wt[grepl("^Vaginal", dmo$mode)])
cs_s <- A$cs_by_segment; shr("cs_nonpbi", get1(cs_s, "cs_pct_wt", cs_s$segmen == "Non-PBI")); shr("cs_pbi", get1(cs_s, "cs_pct_wt", cs_s$segmen == "PBI (Disubsidi)"))
cs_k <- A$cs_by_kelas; shr("cs_k1", get1(cs_k, "cs_pct_wt", cs_k$kelas == "Kelas I")); shr("cs_k2", get1(cs_k, "cs_pct_wt", cs_k$kelas == "Kelas II"))
stopifnot(get1(cs_k, "cs_pct_wt", cs_k$kelas == "Kelas II") == get1(cs_k, "cs_pct_wt", cs_k$kelas == "Kelas III"))   # the text writes classes II and III together
cc <- A$cs_by_class; shr("csc_b", get1(cc, "cs_pct", cc$kelas_rs == "RS Kelas B")); shr("csc_sp", get1(cc, "cs_pct", cc$kelas_rs == "RS Khusus/Lainnya"))
cp <- A$cs_by_prov
shr("csp_lo", min(cp$cs_pct_wt)); shr("csp_hi", max(cp$cs_pct_wt)); cnt("csp_n", nrow(cp)); cnt("csp_n70", sum(cp$cs_pct_wt > 70))
stopifnot(cp$prov_name[which.min(cp$cs_pct_wt)] == "Papua Barat", cp$prov_name[which.max(cp$cs_pct_wt)] == "Sumatera Utara")
rb <- A$robson; rbv <- function(p, col) get1(rb, col, rb$robson == p)
shr("rob_r5_share", rbv("R5 Bekas sesar", "grp_share")); shr("rob_r5_cs", rbv("R5 Bekas sesar", "cs_pct"))
shr("rob_r679_share", rbv("R6-7-9 Sungsang/presentasi abnormal", "grp_share")); shr("rob_r679_cs", rbv("R6-7-9 Sungsang/presentasi abnormal", "cs_pct"))
shr("rob_r14_share", rbv("R1-4 Term sefalik tunggal (tanpa scar)", "grp_share")); shr("rob_r14_cs", rbv("R1-4 Term sefalik tunggal (tanpa scar)", "cs_pct"))
ai <- A$anc_ind; dec("anc_mean", ai$mean_anc, 1); shr("anc_k4", ai$k4); shr("anc_k6", ai$k6); shr("anc_zero", ai$zero); shr("anc_early", ai$early_t1); cnt("anc_n", ai$n_ep)
ad <- A$anc_dist; adp <- function(g) get1(ad, "pct", ad$anc_grp == g)
shr("anc_1_3", adp("1-3")); shr("anc_4_5", adp("4-5")); shr("anc_6_7", adp("6-7")); shr("anc_8p", adp("8+"))
dec("anc_t1", ai$mean_t1, 2); dec("anc_t2", ai$mean_t2, 2); dec("anc_t3", ai$mean_t3, 2)
ab <- A$anc_by_seg; abv <- function(sgm, col) get1(ab, col, ab$segmen == sgm)
dec("ancs_np_mean", abv("Non-PBI", "mean_anc"), 1); dec("ancs_pbi_mean", abv("PBI (Disubsidi)", "mean_anc"), 1)
shr("ancs_np_k4", abv("Non-PBI", "k4")); shr("ancs_pbi_k4", abv("PBI (Disubsidi)", "k4")); shr("ancs_np_early", abv("Non-PBI", "early_t1")); shr("ancs_pbi_early", abv("PBI (Disubsidi)", "early_t1"))
pn <- A$pnc_ind; shr("pnc_any", pn$any_pnc); shr("pnc_7d", pn$pnc_7d); shr("pnc_wk24", pn$pnc_8_28d); shr("pnc_wk56", pn$pnc_29_42d)

## ---- RQ6: complications, comorbidity, deaths ------------------------------------------------------------------------------
mb <- A$morbidity; mbp <- function(p) get1(mb, "pct", mb$kondisi == p)
shr("morb_obstr", mbp("Persalinan macet (O63-66)")); shr("morb_prom", mbp("Ketuban pecah dini (O42)")); shr("morb_htn", mbp("Hipertensi dalam kehamilan (O10-16)"))
shr("morb_spe", mbp("Pre-eklampsia berat/eklampsia (O11,O14,O15)")); shr("morb_abort", mbp("Abortus/keguguran (O03-06)")); shr("morb_pph", mbp("Perdarahan pascasalin (O67,O72)")); shr("morb_anaemia", mbp("Anemia dalam kehamilan (O99.0/D50)"))
cm <- A$comorbid; cmp <- function(p) get1(cm, "pct", cm$komorbid == p)
shr("cm_gu", cmp("Genitourinari (N)")); shr("cm_ht", cmp("Hipertensi kronik (I10-15)")); shr("cm_tb", cmp("Tuberkulosis (A15-19)")); shr("cm_mh", cmp("Gangguan jiwa (F)")); shr("cm_dm", cmp("Diabetes (E10-14)"))
mmp <- function(k) 100 * get1(mmr, "wt", mmr$cc == k) / sum(mmr$wt)
shr("mm0", mmp("0")); shr("mm1", mmp("1")); shr("mm2", mmp("2")); shr("mm3", mmp("3+")); shr("mm_any", 100 - mmp("0"))
co <- A$cooccur; shr("pair_ht_gu", get1(co, "both_pct", co$row == "Chronic hypertension", co$col == "Genitourinary"))
shr("pair_03", get1(co, "both_pct", co$row == "Chronic hypertension", co$col == "Diabetes"))
stopifnot(get1(co, "both_pct", co$row == "Diabetes", co$col == "Genitourinary") == N$pair_03$value, get1(co, "both_pct", co$row == "Genitourinary", co$col == "Tuberculosis") == N$pair_03$value)   # the text gives three more pairs with the same share
cnt("death_n", A$mat_death_overall$raw_deaths); cnt("nm_n", A$near_miss$near_miss); cnt("nm_del", A$near_miss$deliveries)
cnt("death_ratio", round(A$mat_death_overall$raw_deaths / A$mmr_proxy$deliveries * 1e5)); dec("nm_rate", A$near_miss$near_miss / A$near_miss$deliveries * 1000, 1)

## ---- RQ7: spending -------------------------------------------------------------------------------------------------------
cy <- A$cost_year_reg; cnt("cost15", get1(cy, "cost_bil_proj", cy$yr == 2015)); cnt("cost24", get1(cy, "cost_bil_proj", cy$yr == 2024))
dec("cost15s", get1(cy, "cost_bil_insample", cy$yr == 2015), 1); dec("cost24s", get1(cy, "cost_bil_insample", cy$yr == 2024), 1)
dec("cost_fold", N$cost24$value / N$cost15$value, 1); shr("cost_jump23", 100 * (get1(cy, "cost_bil_proj", cy$yr == 2023) / get1(cy, "cost_bil_proj", cy$yr == 2022) - 1))
cd <- A$cost_delivery; cnt("cost_cs_mean", cd$mean_cost[cd$mode == "Sesar"]); cnt("cost_vag_mean", cd$mean_cost[cd$mode == "Vaginal"])
dec("cost_ratio", cd$mean_cost[cd$mode == "Sesar"] / cd$mean_cost[cd$mode == "Vaginal"], 1); shr("cs_cost_share", A$cs_cost_share)
cg <- A$cost_group; cg <- aggregate(total_bil_idr ~ grp, cg[!is.na(cg$grp), ], sum); cgp <- function(p) cg$total_bil_idr[as.character(cg$grp) == p]
reg("cg_deliv", cgp("Persalinan & ANC (O80-84,O09,Z3x)"), bil(cgp("Persalinan & ANC (O80-84,O09,Z3x)"), 0))
reg("cg_other", cgp("Komplikasi Kehamilan Lain (O20-O48,O92-99)"), bil(cgp("Komplikasi Kehamilan Lain (O20-O48,O92-99)"), 0))
reg("cg_obstr", cgp("Persalinan Macet & Komplikasi Intrapartum (O60-O77)"), bil(cgp("Persalinan Macet & Komplikasi Intrapartum (O60-O77)"), 0))
shr("cg_top2", 100 * (cgp("Persalinan & ANC (O80-84,O09,Z3x)") + cgp("Komplikasi Kehamilan Lain (O20-O48,O92-99)")) / sum(cg$total_bil_idr))
pa <- A$pareto; for (k in c(1, 5, 10, 20)) shr(paste0("par", k), get1(pa, "spend_share", pa$top_pct == k))
cb <- A$cbg_top; cnt("cbg_cs_claims", get1(cb, "n_claims", cb$cbg == "O-6-10-I")); cnt("cbg_cs_mean", get1(cb, "mean_cost", cb$cbg == "O-6-10-I")); cnt("cbg_top_mean", get1(cb, "mean_cost", cb$cbg == "Z-3-25-0"))
stopifnot(cb$cbg[1] == "Z-3-25-0")   # the group with the most claims named in the text

## ---- RQ8: inequality ----------------------------------------------------------------------------------------------------
rp <- A$reg_served_prov; rpv <- function(p) get1(rp, "rate_per1000", rp$prov_name == p)
dec("sr_aceh", rpv("Aceh"), 1); dec("sr_papua", rpv("Papua"), 1); dec("sr_maluku", rpv("Maluku"), 1); dec("sr_malut", rpv("Maluku Utara"), 1); dec("sr_kalteng", rpv("Kalimantan Tengah"), 1)
dec("papua_aceh", rpv("Aceh") / rpv("Papua"), 1)
sdd <- A$service_deserts; dec("ratio_pp", get1(sdd, "ratio_vs_best", sdd$prov_name == "Papua"), 1)
low4 <- head(rp$prov_name[order(rp$rate_per1000)], 4); stopifnot(identical(low4, c("Papua", "Maluku", "Maluku Utara", "Kalimantan Tengah")))   # the provinces named in the text
rs <- A$reg_served_seg; rsv <- function(p) get1(rs, "rate_per1000", rs$segmen == p)
dec("seg_pbpu", rsv("PBPU (Mandiri)"), 1); dec("seg_ppu", rsv("PPU"), 1); dec("seg_apbd", rsv("PBI APBD"), 1); dec("seg_apbn", rsv("PBI APBN"), 1); dec("seg_nw", rsv("Bukan Pekerja"), 1)
dec("seg_ratio", rsv("PBPU (Mandiri)") / rsv("PBI APBD"), 1)
es_ <- A$equity_segment; esv <- function(p, col) get1(es_, col, es_$pbi == p)
shr("eq_cs_np", esv("Non-PBI", "pct_cs")); shr("eq_cs_pbi", esv("PBI (Disubsidi)", "pct_cs")); dec("eq_vis_np", esv("Non-PBI", "mean_visits"), 1); dec("eq_vis_pbi", esv("PBI (Disubsidi)", "mean_visits"), 1)
cnt("eq_med_np", esv("Non-PBI", "median_cost")); cnt("eq_med_pbi", esv("PBI (Disubsidi)", "median_cost"))
ei_ <- A$equity_island; shr("isl_cs_lo", min(ei_$pct_cs)); shr("isl_cs_hi", max(ei_$pct_cs))
stopifnot(ei_$island[which.min(ei_$pct_cs)] == "Maluku-Papua", ei_$island[which.max(ei_$pct_cs)] == "Sumatera")
ri <- A$repr_index; riv <- function(ch, lv) get1(ri, "repr", ri$char == ch, ri$level == lv)
dec("ri_pbpu", riv(sg_, "PBPU (Mandiri)"), 2); dec("ri_ppu", riv(sg_, "PPU"), 2); dec("ri_nw", riv(sg_, "Bukan Pekerja"), 2); dec("ri_apbn", riv(sg_, "PBI APBN"), 2); dec("ri_apbd", riv(sg_, "PBI APBD"), 2); dec("ri_mp", riv(pu, "Maluku-Papua"), 2)
dec("ci_vis", A$ci_visits$CI, 3); dec("ci_inp", A$ci_inp$CI, 3); dec("ci_cs", A$ci_cs$CI, 3)
si <- A$ses_gradient_inp; shr("ses_inp_lo", min(si$table$pct_pos), 1); shr("ses_inp_hi", max(si$table$pct_pos), 1); dec("ses_inp_v", si$cramers_v, 3)
sc <- A$ses_gradient_cs; dec("ses_cs_v", sc$cramers_v, 3); cnt("ses_cs_chi", sc$chisq); cnt("ses_cs_df", sc$df)
shr("ses_cs_lo", sc$table$pct_pos[sc$table$seg == "PBI APBN"]); shr("ses_cs_hi", sc$table$pct_pos[sc$table$seg == "PBPU (Mandiri)"])
stopifnot(min(sc$table$pct_pos) == sc$table$pct_pos[sc$table$seg == "PBI APBN"], max(sc$table$pct_pos) == sc$table$pct_pos[sc$table$seg == "PBPU (Mandiri)"])
dec("std_lo", min(A$age_std_seg$std_ratio[A$age_std_seg$group != "Missing"]), 3); dec("std_hi", max(A$age_std_seg$std_ratio[A$age_std_seg$group != "Missing"]), 3)

## ---- numbers of the literature (source in the comment of each line; the source is in references.bib) ----------------------------------
reg("say_haem", 27.1, "27.1%"); reg("say_hyp", 14.0, "14.0%"); reg("say_sepsis", 10.7, "10.7%")            # Say 2014, abstract (maternal deaths worldwide 2003 to 2009)
reg("betran_cs", 21.1, "21.1%")                                                                         # Betran 2021, abstract (154 countries, 2010 to 2018)
reg("stevens_anaemia", 38, "38%")                                                                       # Stevens 2013, abstract (pregnant women worldwide, 2011)
reg("marthias_aor", 1.81, "1.81")                                                                       # Marthias 2022, abstract (crude antenatal care coverage, adjusted odds ratio)
reg("lee_hosp", 17.0, "17.0%")                                                                          # Lee 2023, abstract (more likely to deliver at hospitals, insured against uninsured)
reg("anindya_anc4", 7.4, "7.4%")                                                                        # Anindya 2020, abstract (four or more antenatal visits, 95% confidence interval 4.8 to 9.39)
reg("putri_cs", 66, "66%")                                                                              # Putri 2026, abstract (caesarean rate in claims 2022 and 2023)
reg("moy_all", 37, "37%")                                                                               # Moynihan 2021, abstract (median reduction in services)
