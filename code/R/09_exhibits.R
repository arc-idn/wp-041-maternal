# Step 9. The exhibits of the paper: every figure and every table of the earlier edition, built once, in the order of the earlier edition, and kept in the
# lists FIG (figures) and TAB (tables) under the id that the text uses. The code of each exhibit is the code of the earlier edition; only the title,
# the subtitle and the source line moved from inside the exhibit into its caption in the text. The numbers behind each exhibit are written to
# outputs/tables/<name>.csv by addXL() (R/06_house.R). Reads list A and the helpers of R/05_load.R and R/06_house.R; writes outputs/tables/*.csv.
FIG <- list(); TAB <- list()

# ---- exec-2024 (headline cards, id exec-cards)
# Executive summary cards, 2024: five headline numbers of the reguler base.
# Reads A$exec_2024 (bundle).
e <- A$exec_2024
cards <- sprintf('<div class="exec-grid">
<div class="exec-card"><div class="v">%s</div><div class="l">Mothers served for maternal care (national projection, 2024)</div></div>
<div class="exec-card"><div class="v">%s</div><div class="l">JKN-served deliveries (projection, 2024)</div></div>
<div class="exec-card"><div class="v">%s%%</div><div class="l">Caesarean ratio among JKN deliveries (2024)</div></div>
<div class="exec-card"><div class="v">Rp %s T</div><div class="l">Maternal FKRTL claims spending (2024)</div></div>
<div class="exec-card"><div class="v">%s</div><div class="l">Recorded in-hospital maternal deaths (sample, 2024)</div></div>
</div>',
  fmt(e$served_pts_wt), fmt(e$deliv_wt), e$cs_pct, formatC(e$cost_bil/1000, format="f", digits=2), fmt(e$deaths_raw))
EXEC_CARDS <- htmltools::HTML(cards)

# ---- l0-cohort (table, id cohort-flow)
TAB[["cohort-flow"]] <- {
# Table L0.1: Cohort Construction Flow (STROBE) (Unit: Unique mothers (sample)).
# Reads A$cohort_flow (bundle); writes outputs/tables/L0_cohort_flow.csv.
cf <- A$cohort_flow
flow <- data.frame(
  Stage=c("KIA-Ibu cohort (sampled members)","Has >=1 FKRTL claim (any cause)",
          "Mothers with >=1 maternal claim (FKRTL)","ANALYTIC COHORT (cross-sectional depth)"),
  `Mothers (raw sample)`=as.numeric(c(cf$member_cohort,cf$any_fkrtl_claim,cf$mat_pts,cf$analytic_cohort)),
  check.names=FALSE)
addXL("L0_cohort_flow", flow)
gt::gt(flow) |>
  gt::tab_header(title=gt::md("**Table L0.1, Cohort Construction Flow (STROBE)** _Unit: Unique mothers (sample)_"),
    subtitle=gt::md("_kia_ibu cohort = cross-sectional depth base (anchored ~2018-2022)_")) |>
  gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=2, colors=scales::col_numeric(c("#EBD5DC",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP)) |> gfmt()
}

# ---- plt-maternal-cohort-construction-flow (figure, id cohort-flow)
FIG[["cohort-flow"]] <- {
# Figure: Maternal Cohort Construction Flow (STROBE) (Unit: unique mothers (sample)).
# Reads A$cohort_flow (bundle).
cf <- A$cohort_flow
sf <- data.frame(
  tahap=factor(c("KIA-Ibu cohort","FKRTL claim (any cause)","Maternal claim (FKRTL)","Analytic cohort"),
    levels=rev(c("KIA-Ibu cohort","FKRTL claim (any cause)","Maternal claim (FKRTL)","Analytic cohort"))),
  n=as.numeric(c(cf$member_cohort,cf$any_fkrtl_claim,cf$mat_pts,cf$analytic_cohort)))
ggplot(sf, aes(n, tahap, fill=tahap)) + geom_col(width=.66) +
  geom_text(aes(label=fmt(n)), hjust=-0.05, size=3.1, color=NAVY, fontface="bold") +
  scale_fill_manual(values=colorRampPalette(c(TEAL,NAVY))(4), guide="none") +
  scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.18))) +
  labs(title="Maternal Cohort Construction Flow (STROBE) Unit: unique mothers (sample)",
       subtitle="Filtering from the sampled cohort to mothers with a maternal claim.",
       x="Mothers (sample)", y=NULL, caption=CAP) + th()
}

# ---- plt-served-maternal-burden-by-primary (figure, id strata)
FIG[["strata"]] <- {
# Figure: Served Maternal Burden by Primary Diagnostic Group (Unit: unique mothers (cohort)).
# Reads A$strata_patient (bundle); writes outputs/tables/L0_strata_patient.csv.
sp <- A$strata_patient |> mutate(grp=en_lab(dplyr::coalesce(as.character(grp),"Lainnya (kode tak spesifik)")))
addXL("L0_strata_patient", sp)
sp2 <- sp |> mutate(grp=fct_reorder(grp, weighted))
ggplot(sp2, aes(weighted, grp, fill=weighted)) + geom_col(width=.72) +
  geom_text(aes(label=paste0(fmt(weighted)," (",pct_w,"%)")), hjust=-0.04, size=2.7, color=NAVY) +
  scale_fill_gradient(low=TEAL, high=NAVY, guide="none") +
  scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.22)), limits=c(0,NA)) +
  labs(title="Served Maternal Burden by Primary Diagnostic Group Unit: unique mothers (cohort)",
       subtitle="Each mother in her most severe group. Cross-sectional cohort.",
       x="Mothers (weighted)", y=NULL, caption=CAP_COH) + th()
}

# ---- l0-strata-tab (table, id strata)
TAB[["strata"]] <- {
# Table L0.3: Distribution of Primary Diagnostic Groups (Unit: unique mothers (cohort)).
# Reads objects prepared in the chunks above.
gt::gt(sp) |>
  gt::cols_label(grp="Primary Diagnostic Group", weighted="Mothers (weighted)", raw="Mothers (sample)", pct_w="Proportion (%)") |>
  gt::tab_header(title=gt::md("**Table L0.3, Distribution of Primary Diagnostic Groups** _Unit: unique mothers (cohort)_")) |>
  gt::fmt_number(columns=c(weighted,raw), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=weighted, colors=scales::col_numeric(c("#EBD5DC",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- l0-design (table, id design)
TAB[["design"]] <- {
# Table L0.2: Sample Design Validation (Why the base is split).
# Reads A$design_reg, A$design_cohort (bundle); writes outputs/tables/L0_design_validation.csv.
dr <- A$design_reg; dc <- A$design_cohort
des <- data.frame(
  Sample=c("reguler (trend/rate base)","kia_ibu (depth base)"),
  `Individuals`=c(dr$indiv, dc$indiv),
  `Families`=c(dr$hh, dc$hh),
  `Individuals per family`=c(dr$indiv_per_hh, dc$indiv_per_hh),
  `Seed (frame year)`=c("continuous (household)", paste0(dc$seed_lo,"-",dc$seed_hi)),
  check.names=FALSE)
addXL("L0_design_validation", des)
gt::gt(des |> mutate(Sample=c("Regular sample (trend and rate base)","Maternal cohort (depth base)"))) |>
  gt::tab_header(title=gt::md("**Table L0.2, Sample Design Validation** _Why the base is split_")) |>
  gt::fmt_number(columns=c(Individuals,Families), decimals=0, use_seps=TRUE) |>
  gt::tab_source_note(gt::md("Individuals per family are about 2.4 in the regular sample (full households) and about 1 in the maternal cohort (individuals drawn for enrichment), so the cohort is not a household sample.")) |> gfmt()
}

# ---- l0-design-fig (figure, id seed)
FIG[["seed"]] <- {
# Figure: kia_ibu Cohort Seed-Year Distribution (PSTV16) (Unit: cohort members).
# Reads A$seed_dist (bundle); writes outputs/tables/L0_seed_distribution.csv.
sd <- A$seed_dist |> mutate(seed=as.integer(seed))
addXL("L0_seed_distribution", sd)
ggplot(sd, aes(seed, n)) +
  geom_col(fill=AMBER, width=.7) + geom_text(aes(label=fmt(n)), vjust=-0.4, size=3, color=NAVY) +
  scale_x_continuous(breaks=sd$seed) +
  scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.12))) +
  labs(title="kia_ibu Cohort Seed-Year Distribution (PSTV16) Unit: cohort members",
       subtitle="The 2018-2022 pile-up confirms the cohort is seeded on a frame year; per-year counts are not an incidence trend.",
       x="Seed year (PSTV16)", y="Cohort members (sample)", caption=CAP_COH) + th()
}

# ---- l0-table1 (table, id table1)
TAB[["table1"]] <- {
# Table 1: Characteristics of Served Mothers vs WRA Population (Unit: unique mothers (weighted), % per column).
# Reads A$table1_n, A$table1 (bundle).
n1 <- A$table1_n
table1_en <- A$table1 |> mutate(char=en_lab(char), level=en_lab(level))
gt::gt(table1_en, groupname_col="char", rowname_col="level") |>
  gt::tab_header(title=gt::md("**Table 1, Characteristics of Served Mothers vs WRA Population** _Unit: unique mothers (weighted), % per column_"),
    subtitle=gt::md(sprintf("_FKRTL n=%s, Overall n=%s, WRA n=%s (sample)_",
      formatC(n1$raw[n1$kolom=="FKRTL"],format="d",big.mark=","),
      formatC(n1$raw[n1$kolom=="Overall"],format="d",big.mark=","),
      formatC(n1$raw[n1$kolom=="GeneralPop"],format="d",big.mark=",")))) |>
  gt::cols_label(FKRTL="FKRTL %", Overall="Overall %", GeneralPop="Women 15-49 %") |>
  gt::fmt_number(columns=c(FKRTL,Overall,GeneralPop), decimals=1) |>
  gt::sub_missing(columns=everything(), missing_text="-") |>
  gt::data_color(columns=Overall, colors=scales::col_numeric(c("#F7EEF1",ARC[["NAVY"]]),domain=NULL)) |>
  gt::data_color(columns=GeneralPop, colors=scales::col_numeric(c("#E6F0E6",ARC[["GREEN"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP,"| WRA = women of reproductive age (15 to 49 years) in the regular sample; Overall = the maternal cohort"))) |> gfmt()
}

# ---- chunk-11 (data only, id table1-repr)
# Companion data of Table 1: representation index by characteristic.
# Reads A$repr_index (bundle); writes outputs/tables/I_table1.csv, outputs/tables/I_repr_index.csv.
addXL("I_table1", table1_en); addXL("I_repr_index", A$repr_index |> mutate(char=en_lab(char), level=en_lab(level)))

# ---- a-served-year (figure, id served-year)
FIG[["served-year"]] <- {
# Figure: Mothers Served for Maternal Care per Year (national projection) (Unit: unique mothers/year).
# Reads A$reg_served_year (bundle); writes outputs/tables/A_served_year_reguler.csv.
sy <- A$reg_served_year
addXL("A_served_year_reguler", sy)
## A6: annotate the 2020-21 COVID utilisation dip explicitly
covid_peak <- max(sy$wt_pts, na.rm=TRUE)
ggplot(sy, aes(yr, wt_pts)) +
  annotate("rect", xmin=2019.5, xmax=2021.5, ymin=0, ymax=covid_peak*1.14, fill=AMBER, alpha=.12) +
  annotate("text", x=2020.5, y=covid_peak*1.10, label="COVID-19 disruption\n(2020-2021)", color=AMBER, size=2.9, fontface="italic", lineheight=.9) +
  geom_col(fill=BLUE, width=.7) + geom_text(aes(label=fmt(wt_pts)), vjust=-0.5, size=2.8, color=NAVY) +
  yrx() + scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.16))) +
  labs(title="Mothers Served for Maternal Care per Year (national projection) Unit: unique mothers/year",
       subtitle=sprintf("Reguler base. Mothers served fell from %s (2019) to %s (2020) and %s (2021), a COVID-era utilisation dip, then recovered above pre-pandemic levels in 2022-2024.",
         fmt(sy$wt_pts[sy$yr==2019]), fmt(sy$wt_pts[sy$yr==2020]), fmt(sy$wt_pts[sy$yr==2021])),
       x=NULL, y="Mothers served (weighted)", caption=CAP_REG) + th()
}

# ---- a-served-rate-tab (table, id served-year)
TAB[["served-year"]] <- {
# Table A.1: Mothers Served for Maternal Care per Year & Rate per 1,000 WRA (Unit: unique mothers (reguler)).
# Reads A$reg_served_year (bundle).
gt::gt(A$reg_served_year) |>
  gt::cols_label(yr="Year", raw_pts="Mothers (sample)", wt_pts="Mothers (weighted)", rate_per1000_wra="per 1,000 women 15-49") |>
  gt::tab_header(title=gt::md("**Table A.1, Mothers Served for Maternal Care per Year & Rate per 1,000 WRA** _Unit: unique mothers (reguler)_")) |>
  gt::fmt_number(columns=c(raw_pts,wt_pts), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=rate_per1000_wra, colors=scales::col_numeric(c("#F7EEF1",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_REG,"| denominator = women aged 15 to 49 years in the regular sample (unique count)"))) |> gfmt()
}

# ---- a-cs-trend (figure, id cs-trend)
FIG[["cs-trend"]] <- {
# Figure: Caesarean Ratio among JKN-Served Deliveries per Year (Unit: % of deliveries).
# Reads A$reg_deliv_year (bundle); writes outputs/tables/A_delivery_cs_year_reguler.csv.
dy <- A$reg_deliv_year
addXL("A_delivery_cs_year_reguler", dy)
ggplot(dy, aes(yr, cs_pct_wt)) +
  annotate("rect", xmin=2014.5, xmax=2024.5, ymin=10, ymax=15, fill=GREEN, alpha=.12) +
  annotate("text", x=2016, y=13, label="Reference range 10-15%", color=GREEN, size=3, fontface="italic") +
  geom_line(color=RED, linewidth=1.1) + geom_point(color=RED, size=2.6) +
  geom_text(aes(label=paste0(cs_pct_wt,"%")), vjust=-0.9, size=2.9, color=RED, fontface="bold") +
  yrx() + scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.12))) +
  labs(title="Caesarean Ratio among JKN-Served Deliveries per Year Unit: % of deliveries",
       subtitle="Reguler base. Numerator = INA-CBG caesarean (O-6-10/O-7-10); denominator = all INA-CBG deliveries. Ratio among JKN deliveries, not a population ratio.",
       x=NULL, y="Caesarean ratio (%)", caption=CAP_REG) + th()
}

# ---- a-deliv-vol (figure, id deliv-vol)
FIG[["deliv-vol"]] <- {
# Figure: Volume of JKN-Served Deliveries per Year (reguler) (Unit: deliveries/year).
# Reads A$reg_deliv_year (bundle).
dv <- A$reg_deliv_year |> select(yr, wt_deliv, wt_cs) |>
  tidyr::pivot_longer(c(wt_deliv,wt_cs), names_to="seri", values_to="v") |>
  mutate(seri=recode(seri, wt_deliv="Total JKN deliveries", wt_cs="Of which: caesarean"))
ggplot(dv, aes(yr, v, fill=seri)) + geom_col(position="identity", width=.7, alpha=.92) +
  scale_fill_manual(values=c("Total JKN deliveries"=BLUE,"Of which: caesarean"=RED), name=NULL) +
  yrx() + scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.12))) +
  labs(title="Volume of JKN-Served Deliveries per Year (reguler) Unit: deliveries/year",
       subtitle="Total INA-CBG deliveries vs of which caesarean (national projection). Normal vaginal deliveries at FKTP/midwives are not in INA-CBG.",
       x=NULL, y="Deliveries (weighted)", caption=CAP_REG) + th()
}

# ---- a-geo-prov (figure, id geo-prov)
FIG[["geo-prov"]] <- {
# Figure: Top 20 Provinces by Mothers Served for Maternal Care (Unit: unique mothers (cohort)).
# Reads A$geo_prov (bundle); writes outputs/tables/A_geo_provinsi.csv.
gp <- A$geo_prov |> filter(prov_name!="Tidak diketahui") |> head(20) |> mutate(prov_name=fct_reorder(prov_name,wt_pts))
addXL("A_geo_provinsi", A$geo_prov |> filter(prov_name!="Tidak diketahui"))
ggplot(gp, aes(wt_pts, prov_name, fill=island)) +
  geom_col(width=.75) +
  geom_text(aes(label=paste0(fmt(wt_pts)," (",pct,"%)")), hjust=-0.04, size=2.6, color=NAVY) +
  scale_fill_manual(values=ISL_COLS, name=NULL) +
  scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.20)), limits=c(0,NA)) +
  labs(title="Top 20 Provinces by Mothers Served for Maternal Care Unit: unique mothers (cohort)",
       subtitle="kia_ibu cohort base (cross-sectional snapshot). Absolute counts are influenced by provincial population.",
       x="Mothers served (weighted)", y=NULL, caption=CAP_COH) + th()
}

# ---- tab-a-2 (table, id geo-island)
TAB[["geo-island"]] <- {
# Table A.2: Distribution of Served Mothers by Island (Unit: unique mothers (cohort)).
# Reads A$geo_island (bundle).
gt::gt(A$geo_island |> mutate(island=en_lab(island))) |>
  gt::cols_label(island="Island", wt_pts="Mothers (weighted)", raw_pts="Mothers (sample)", pct="%") |>
  gt::tab_header(title=gt::md("**Table A.2, Distribution of Served Mothers by Island** _Unit: unique mothers (cohort)_")) |>
  gt::fmt_number(columns=c(wt_pts,raw_pts), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=wt_pts, colors=scales::col_numeric(c("#EBD5DC",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- a-age (figure, id age)
FIG[["age"]] <- {
# Figure: Age Structure of Mothers Served for Maternal Care (Unit: unique mothers (cohort)).
# Reads A$age_dist (bundle); writes outputs/tables/A_age_distribution.csv.
ag <- A$age_dist
addXL("A_age_distribution", ag)
ggplot(ag, aes(age_kat, wt, fill=age_kat)) +
  geom_col(width=.7) + geom_text(aes(label=paste0(pct,"%")), vjust=-0.4, size=3, color=NAVY) +
  scale_fill_manual(values=colorRampPalette(c(TEAL,NAVY))(nrow(ag)), guide="none") +
  scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.12))) +
  labs(title="Age Structure of Mothers Served for Maternal Care Unit: unique mothers (cohort)",
       subtitle="Age at first maternal contact. Age extremes (<20, >=35) mark high-risk pregnancies.",
       x="Age group", y="Mothers (weighted)", caption=CAP_COH) + th()
}

# ---- a-kab-tab (table, id districts)
TAB[["districts"]] <- {
# Table A.3: Top 20 Districts/Cities (served burden) (Unit: unique mothers (cohort)).
# Reads A$district_prev (bundle); writes outputs/tables/A_kabupaten_top20.csv.
kb <- A$district_prev |> mutate(kab=as.character(kab))
addXL("A_kabupaten_top20", kb)
gt::gt(kb) |>
  gt::cols_label(kab="District/City code (BPS)", wt_pts="Mothers (weighted)", raw_pts="Mothers (sample)") |>
  gt::tab_header(title=gt::md("**Table A.3, Top 20 Districts/Cities (served burden)** _Unit: unique mothers (cohort)_")) |>
  gt::fmt_number(columns=c(wt_pts,raw_pts), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=wt_pts, colors=scales::col_numeric(c("#EBD5DC",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| districts are named by the BPS code"))) |> gfmt()
}

# ---- b-fktp-year (figure, id fktp-year)
FIG[["fktp-year"]] <- {
# Figure: Maternal Contacts at FKTP per Year (reguler) (Unit: contacts/year).
# Reads A$fktp_year (bundle); writes outputs/tables/B_fktp_year_reguler.csv.
fy <- A$fktp_year
addXL("B_fktp_year_reguler", fy)
ggplot(fy, aes(yr, wt)) +
  geom_col(fill=TEAL, width=.7) + geom_text(aes(label=fmt(wt)), vjust=-0.5, size=2.7, color=NAVY) +
  yrx() + scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.12))) +
  labs(title="Maternal Contacts at FKTP per Year (reguler) Unit: contacts/year",
       subtitle="FKTP capitation under-captures part of ANC; much real ANC occurs outside claims.",
       x=NULL, y="FKTP maternal contacts (weighted)", caption=CAP_REG) + th()
}

# ---- tab-b-1 (table, id coverage)
TAB[["coverage"]] <- {
# Table B.1: Service Coverage: FKTP only vs FKRTL only vs both (Unit: unique mothers (reguler)).
# Reads A$coverage (bundle); writes outputs/tables/B_coverage_levels.csv.
cv <- A$coverage |> filter(!is.na(grpc)) |> mutate(grpc=en_lab(grpc))
addXL("B_coverage_levels", cv)
gt::gt(cv) |>
  gt::cols_label(grpc="Utilisation pattern", raw="Mothers (sample)", pct="%") |>
  gt::tab_header(title=gt::md("**Table B.1, Service Coverage: FKTP only vs FKRTL only vs both** _Unit: unique mothers (reguler)_")) |>
  gt::fmt_number(columns=raw, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=raw, colors=scales::col_numeric(c("#D6E9EC",ARC[["TEAL"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_REG)) |> gfmt()
}

# ---- plt-maternal-service-utilisation-patte (figure, id coverage)
FIG[["coverage"]] <- {
# Figure: Maternal Service Utilisation Pattern: FKTP, FKRTL, or Both (Unit: unique mothers (reguler)).
# Reads A$coverage (bundle).
cvf <- A$coverage |> filter(!is.na(grpc)) |> mutate(grpc=fct_reorder(en_lab(grpc), raw))
ggplot(cvf, aes(pct, grpc, fill=grpc)) + geom_col(width=.6) +
  geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3.1, color=NAVY) +
  scale_fill_manual(values=c("FKTP + FKRTL"=NAVY,"FKRTL only"=BLUE,"FKTP only"=TEAL), guide="none") +
  scale_x_continuous(expand=expansion(mult=c(0,.14)), limits=c(0,NA)) +
  labs(title="Maternal Service Utilisation Pattern: FKTP, FKRTL, or Both Unit: unique mothers (reguler)",
       subtitle="Mothers with primary-only vs referral-only vs tiered contact. Many mothers appear at only one level.",
       x="% of mothers", y=NULL, caption=CAP_REG) + th()
}

# ---- plt-maternal-visit-contact-volume-per (figure, id util-year)
FIG[["util-year"]] <- {
# Figure: Maternal Visit/Contact Volume per Year & Care Level (Unit: visits).
# Reads A$reg_util_year (bundle); writes outputs/tables/C_util_year_reguler.csv.
uy <- A$reg_util_year |> mutate(level=factor(en_lab(level), levels=c("FKTP (Primary)","FKRTL Outpatient","FKRTL Inpatient")))
addXL("C_util_year_reguler", uy)
ggplot(uy, aes(yr, wt, color=level)) +
  geom_line(linewidth=1) + geom_point(size=2) +
  scale_color_manual(values=LVL_COLS, name=NULL) +
  yrx() + scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), limits=c(0,NA)) +
  labs(title="Maternal Visit/Contact Volume per Year & Care Level Unit: visits",
       subtitle="Reguler base. Split into FKTP (primary) vs FKRTL outpatient vs inpatient.",
       x=NULL, y="Visits (weighted)", caption=CAP_REG) + th()
}

# ---- plt-fkrtl-maternal-care-setting (figure, id setting)
FIG[["setting"]] <- {
# Figure: FKRTL Maternal Care Setting.
# Reads A$care_setting, A$ownership (bundle); writes outputs/tables/C_care_setting.csv,
# outputs/tables/C_ownership.csv.
cs <- A$care_setting |> mutate(setting=en_lab(setting)); ow <- A$ownership |> mutate(owner=en_lab(owner))
addXL("C_care_setting", cs); addXL("C_ownership", ow)
p1 <- ggplot(cs, aes(reorder(setting,wt), wt, fill=setting)) + geom_col(width=.7) +
  geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3, color=NAVY) + coord_flip() +
  scale_fill_manual(values=c("General hospital"=NAVY,"Clinic"=TEAL,"Specialty hospital"=PURPLE,"Other"=GREY), guide="none") +
  scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.20))) +
  labs(title="FKRTL Maternal Care Setting", subtitle="Unit: visits (cohort)", x=NULL, y="Visits (weighted)") + th0(10)
p2 <- ggplot(ow, aes(reorder(owner,wt), wt, fill=owner)) + geom_col(width=.6) +
  geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3, color=NAVY) + coord_flip() +
  scale_fill_manual(values=c("Public"=BLUE,"Private"=AMBER,"Other"=GREY), guide="none") +
  scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.20))) +
  labs(title="Facility Ownership", subtitle="Unit: visits (cohort)", x=NULL, y="Visits (weighted)") + th0(10)
(p1 | p2) + patchwork::plot_annotation(theme=theme(plot.caption=element_text(color=GREY,size=8,hjust=1)))
}

# ---- tab-c-2 (table, id setting)
TAB[["setting"]] <- {
# Table C.2: Maternal Care Setting & Facility Ownership (Unit: visits (cohort)).
# Reads A$care_setting, A$ownership (bundle).
ct <- bind_rows(A$care_setting |> transmute(Dimension="Care setting", Category=en_lab(setting), `Visits (weighted)`=wt, `%`=pct),
                A$ownership   |> transmute(Dimension="Ownership", Category=en_lab(owner), `Visits (weighted)`=wt, `%`=pct))
gt::gt(ct, groupname_col="Dimension") |>
  gt::tab_header(title=gt::md("**Table C.2, Maternal Care Setting & Facility Ownership** _Unit: visits (cohort)_")) |>
  gt::fmt_number(columns=`Visits (weighted)`, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=`%`, colors=scales::col_numeric(c("#F7EEF1",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- plt-mean-maternal-inpatient-length-of (figure, id los)
FIG[["los"]] <- {
# Figure: Mean Maternal Inpatient Length of Stay by Diagnostic Group (Unit: inpatient episodes).
# Reads A$los (bundle); writes outputs/tables/C_los_by_group.csv.
los <- A$los |> mutate(grp=en_lab(as.character(grp)))
addXL("C_los_by_group", los)
ggplot(los, aes(reorder(grp,mean_los), mean_los, fill=mean_los)) +
  geom_col(width=.7) + geom_text(aes(label=paste0(mean_los," d")), hjust=-0.1, size=2.9, color=NAVY) +
  coord_flip() + scale_fill_gradient(low=TEAL, high=RED, guide="none") +
  scale_y_continuous(expand=expansion(mult=c(0,.15)), limits=c(0,NA)) +
  labs(title="Mean Maternal Inpatient Length of Stay by Diagnostic Group Unit: inpatient episodes",
       subtitle="Cohort base, maternal admissions (FKL15A/17A). Severe complications keep mothers longer.",
       x=NULL, y="Mean LOS (days)", caption=CAP_COH) + th()
}

# ---- tab-c-3 (table, id los)
TAB[["los"]] <- {
# Table C.3: Maternal Inpatient Length of Stay by Diagnostic Group (Unit: inpatient episodes (cohort)).
# Reads A$los (bundle).
lt <- A$los |> mutate(grp=en_lab(as.character(grp))) |> select(grp, n_inp, mean_los, median_los, q1, q3)
gt::gt(lt) |>
  gt::cols_label(grp="Diagnostic group", n_inp="Inpatient episodes (sample)", mean_los="Mean LOS (d)",
                 median_los="Median LOS", q1="Q1", q3="Q3") |>
  gt::tab_header(title=gt::md("**Table C.3, Maternal Inpatient Length of Stay by Diagnostic Group** _Unit: inpatient episodes (cohort)_")) |>
  gt::fmt_number(columns=n_inp, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=mean_los, colors=scales::col_numeric(c("#D6E9EC",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- tab-c-1 (table, id cs-class)
TAB[["cs-class"]] <- {
# Table C.1: Caesarean Ratio by Hospital Class (Unit: delivery episodes (cohort)).
# Reads A$cs_by_class (bundle); writes outputs/tables/C_cs_by_class.csv.
cscl <- A$cs_by_class |> mutate(kelas_rs=en_lab(kelas_rs))
addXL("C_cs_by_class", cscl)
gt::gt(cscl) |>
  gt::cols_label(kelas_rs="Hospital class", cs="Caesarean (sample)", deliv="Deliveries (sample)", cs_pct="Caesarean ratio (%)") |>
  gt::tab_header(title=gt::md("**Table C.1, Caesarean Ratio by Hospital Class** _Unit: delivery episodes (cohort)_")) |>
  gt::fmt_number(columns=c(cs,deliv), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=cs_pct, colors=scales::col_numeric(c("#EBD5DC",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- plt-referring-facility-type-for-matern (figure, id referrer)
FIG[["referrer"]] <- {
# Figure: Referring Facility Type for Maternal Inpatient Admissions (Unit: inpatient claims (cohort)).
# Reads A$referrer_type (bundle); writes outputs/tables/D_referrer_type.csv.
rt <- A$referrer_type |> head(8) |> mutate(perujuk=en_lab(perujuk))
addXL("D_referrer_type", A$referrer_type |> mutate(perujuk=en_lab(perujuk)))
ggplot(rt, aes(reorder(perujuk,raw), raw, fill=perujuk)) + geom_col(width=.7) +
  geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3, color=NAVY) + coord_flip() +
  scale_fill_manual(values=colorRampPalette(COLS6)(nrow(rt)), guide="none") +
  scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.18))) +
  labs(title="Referring Facility Type for Maternal Inpatient Admissions Unit: inpatient claims (cohort)",
       subtitle="Puskesmas & midwives = primary pathway; referral from another hospital = inter-hospital referral.",
       x=NULL, y="Claims (sample)", caption=CAP_COH) + th()
}

# ---- tab-d-2 (table, id referrer)
TAB[["referrer"]] <- {
# Table D.2: Referring Facility Type for Maternal Inpatient Admissions (Unit: inpatient claims (cohort)).
# Reads A$referrer_type (bundle).
gt::gt(A$referrer_type |> head(9) |> mutate(perujuk=en_lab(perujuk))) |>
  gt::cols_label(perujuk="Referrer type", raw="Claims (sample)", pct="%") |>
  gt::cols_hide(columns=code) |>
  gt::tab_header(title=gt::md("**Table D.2, Referring Facility Type for Maternal Inpatient Admissions** _Unit: inpatient claims (cohort)_")) |>
  gt::fmt_number(columns=raw, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=pct, colors=scales::col_numeric(c("#F7EEF1",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- d-geo (table, id referral-geo)
TAB[["referral-geo"]] <- {
# Table D.1: Geography of Maternal Inpatient Referral (Unit: inpatient claims (cohort)).
# Reads A$referral_geo, A$emerg_referral (bundle); writes outputs/tables/D_referral_geo.csv.
rg <- A$referral_geo
geo <- data.frame(
  Type=c("Within same district/city","Cross-district (within province)","Cross-province"),
  Claims=c(rg$same_kab, rg$cross_kab, rg$cross_prov),
  `%`=round(100*c(rg$same_kab, rg$cross_kab, rg$cross_prov)/rg$tot,1), check.names=FALSE)
addXL("D_referral_geo", geo)
em <- A$emerg_referral
gt::gt(geo) |>
  gt::tab_header(title=gt::md("**Table D.1, Geography of Maternal Inpatient Referral** _Unit: inpatient claims (cohort)_"),
    subtitle=gt::md(sprintf("_Inpatient obstetric referral via FKTP: %s%% of %s maternal inpatient admissions_",
      em$pct_via_fktp, fmt(em$n_inp_mat)))) |>
  gt::fmt_number(columns=Claims, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=`%`, colors=scales::col_numeric(c("#F7EEF1",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| a high share across regions marks a travel burden and the concentration of complex obstetric care"))) |> gfmt()
}

# ---- d-geo-fig (figure, id referral-geo)
FIG[["referral-geo"]] <- {
# Figure: Geography of Maternal Inpatient Referral (Unit: inpatient claims (cohort)).
# Reads objects prepared in the chunks above.
geofig <- data.frame(
  Type=factor(c("Within same district/city","Cross-district (within province)","Cross-province"),
    levels=c("Cross-province","Cross-district (within province)","Within same district/city")),
  pct=round(100*c(rg$same_kab, rg$cross_kab, rg$cross_prov)/rg$tot,1))
ggplot(geofig, aes(pct, Type, fill=Type)) + geom_col(width=.6) +
  geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3.2, color=NAVY) +
  scale_fill_manual(values=c("Within same district/city"=GREEN,"Cross-district (within province)"=AMBER,"Cross-province"=RED), guide="none") +
  scale_x_continuous(expand=expansion(mult=c(0,.12)), limits=c(0,100)) +
  labs(title="Geography of Maternal Inpatient Referral Unit: inpatient claims (cohort)",
       subtitle="Cross-region referral = mother's travel burden & centralisation of complex obstetric care.",
       x="% of maternal inpatient admissions", y=NULL, caption=CAP_COH) + th()
}

# ---- e-geo (figure, id member-faskes)
FIG[["member-faskes"]] <- {
# Figure: share of members whose registered facility lies in their district/city and province of residence.
# Reads A$mf_geo (bundle).
mg <- A$mf_geo
mgp <- A$mf_geo_prov |> filter(!is.na(prov_name)) |> head(20) |> mutate(prov_name=fct_reorder(prov_name, pct_same_kab))
addXL("E_member_faskes_overall", mg); addXL("E_member_faskes_prov", A$mf_geo_prov)
ggplot(mgp, aes(pct_same_kab, prov_name, fill=pct_same_kab)) +
  geom_col(width=.75) + geom_text(aes(label=paste0(pct_same_kab,"%")), hjust=-0.1, size=2.7, color=NAVY) +
  scale_fill_gradient(low=AMBER, high=NAVY, guide="none") +
  scale_x_continuous(expand=expansion(mult=c(0,.12)), limits=c(0,100)) +
  labs(title=sprintf("Match Between Residence & Registered Facility District/City (national %s%%) Unit: members", mg$same_kab),
       subtitle="20 provinces with the lowest match. Low = registered facility outside the district/city of residence (a primary-access barrier).",
       x="% members with facility in district/city of residence", y=NULL, caption=CAP_COH) + th()
}

# ---- plt-mother-residence-vs-serving-facili (figure, id resfac)
FIG[["resfac"]] <- {
# Figure: Mother Residence vs Serving-Facility District for Maternal Care (E2) (Unit: FKRTL episodes (reguler)).
# Reads A$geo_resfac (frozen from the published edition); writes outputs/tables/E_geo_resfac_out_of_district.csv.
erf <- data.frame(
  Flow=factor(c("Served in district/city of residence","Cross-district (same province)","Cross-province"),
    levels=c("Cross-province","Cross-district (same province)","Served in district/city of residence")),
  pct=c(A$geo_resfac$pct_same_kab, A$geo_resfac$pct_cross_kab, A$geo_resfac$pct_cross_prov))
addXL("E_geo_resfac_out_of_district", erf)
ggplot(erf, aes(pct, Flow, fill=Flow)) + geom_col(width=.6) +
  geom_text(aes(label=paste0(pct,"%")), hjust=-0.05, size=3.1, color=NAVY) +
  scale_fill_manual(values=c("Served in district/city of residence"=GREEN,"Cross-district (same province)"=AMBER,"Cross-province"=RED), guide="none") +
  scale_x_continuous(limits=c(0,100), expand=expansion(mult=c(0,.12))) +
  labs(title="Mother Residence vs Serving-Facility District for Maternal Care (E2) Unit: FKRTL episodes (reguler)",
       subtitle="Serving facility (FKL05/06) compared to member residence (PSTV09/10). Reguler base (household frame).",
       x="% maternal FKRTL episodes", y=NULL, caption=CAP_REG) + th()
}

# ---- plt-cross-province-maternal-service-se (figure, id outprov)
FIG[["outprov"]] <- {
# Figure: Cross-Province Maternal Service Seeking, by Island of Residence (E2) (Unit: FKRTL episodes (reguler)).
# Reads A$geo_outdistrict (frozen from the published edition); writes
# outputs/tables/E_out_of_district_by_island.csv.
eod <- A$geo_outdistrict |> filter(!is.na(island)) |> mutate(island=fct_reorder(island, pct_cross_prov))
addXL("E_out_of_district_by_island", A$geo_outdistrict)
ggplot(eod, aes(pct_cross_prov, island, fill=island)) + geom_col(width=.68) +
  geom_text(aes(label=paste0(pct_cross_prov,"%")), hjust=-0.06, size=3, color=NAVY) +
  scale_fill_manual(values=ISL_COLS, guide="none") +
  scale_x_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.16))) +
  labs(title="Cross-Province Maternal Service Seeking, by Island of Residence (E2) Unit: FKRTL episodes (reguler)",
       subtitle="% of maternal episodes served in a province different from residence. Eastern region (Maluku-Papua) leaves province most, a signal of local obstetric-capacity gaps.",
       x="% episodes served cross-province", y=NULL, caption=CAP_REG) + th()
}

# ---- tab-e-1 (table, id outprov)
TAB[["outprov"]] <- {
# Table E.1: Cross-Province Maternal Service by Island (E2) (Unit: FKRTL episodes (reguler)).
# Reads A$geo_outdistrict (frozen from the published edition).
gt::gt(A$geo_outdistrict |> filter(!is.na(island)) |> select(island, n, cross_prov, pct_cross_prov)) |>
  gt::cols_label(island="Island of residence", n="Episodes", cross_prov="Cross-province", pct_cross_prov="% cross-province") |>
  gt::tab_header(title=gt::md("**Table E.1, Cross-Province Maternal Service by Island (E2)** _Unit: FKRTL episodes (reguler)_")) |>
  gt::fmt_number(columns=c(n,cross_prov), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=pct_cross_prov, colors=scales::col_numeric(c("#EBD5DC",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_REG,"| serving facility (FKL05 and FKL06) against residence (PSTV09 and PSTV10)"))) |> gfmt()
}

# ---- plt-maternal-service-deserts-12-provin (figure, id deserts)
FIG[["deserts"]] <- {
# Figure: Maternal Service Deserts: 12 Provinces with Lowest Served-rate (E3) (Unit: per 1,000 WRA (reguler)).
# Reads A$service_deserts (rebuilt in R/02_rebuilt_objects.R); writes outputs/tables/E_service_deserts.csv.
ed <- A$service_deserts |> filter(!is.na(prov_name) & !is.na(per_1000) & per_1000>0) |> arrange(per_1000) |> head(12) |>
  mutate(prov_name=fct_reorder(prov_name, -per_1000))
addXL("E_service_deserts", A$service_deserts)
ggplot(ed, aes(per_1000, prov_name, fill=per_1000)) + geom_col(width=.72) +
  scale_fill_gradient(low=RED, high=AMBER, guide="none") +
  geom_text(aes(label=paste0(formatC(per_1000,format="f",digits=1)," (",formatC(ratio_vs_best,format="f",digits=1),"x)")), hjust=-0.04, size=2.7, color=NAVY) +
  scale_x_continuous(expand=expansion(mult=c(0,.3))) +
  labs(title="Maternal Service Deserts: 12 Provinces with Lowest Served-rate (E3) Unit: per 1,000 WRA (reguler)",
       subtitle="Mothers served for maternal care per 1,000 provincial WRA. Bracket = ratio vs the best-served province. Eastern region lags most.",
       x="Mothers served per 1,000 provincial women 15-49", y=NULL, caption=CAP_REG) + th()
}

# ---- tab-e-2 (table, id deserts)
TAB[["deserts"]] <- {
# Table E.2: Maternal Service Deserts (12 lowest provinces, E3) (Unit: per 1,000 WRA (reguler)).
# Reads A$service_deserts (rebuilt in R/02_rebuilt_objects.R).
gt::gt(A$service_deserts |> filter(!is.na(prov_name) & !is.na(per_1000) & per_1000>0) |> arrange(per_1000) |> head(12) |>
       select(prov_name, island, served_wt, member_wt, per_1000, ratio_vs_best)) |>
  gt::cols_label(prov_name="Province", island="Island", served_wt="Served (weighted)",
                 member_wt="Women 15-49 (weighted)", per_1000="per 1,000 women 15-49", ratio_vs_best="Ratio vs best") |>
  gt::tab_header(title=gt::md("**Table E.2, Maternal Service Deserts (12 lowest provinces, E3)** _Unit: per 1,000 WRA (reguler)_")) |>
  gt::fmt_number(columns=c(served_wt,member_wt), decimals=0, use_seps=TRUE) |>
  gt::fmt_number(columns=c(per_1000,ratio_vs_best), decimals=1) |>
  gt::data_color(columns=per_1000, colors=scales::col_numeric(c(ARC[["RED"]],"#E6F0E6"),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_REG,"| a service desert is a province in the lowest quartile of the served rate per 1,000 women 15-49; ratio = served rate of the province with the highest rate divided by the served rate of this province"))) |> gfmt()
}

# ---- plt-fkrtl-maternal-episode-typology (figure, id typology)
FIG[["typology"]] <- {
# Figure: FKRTL Maternal Episode Typology (Unit: visits (cohort)).
# Reads A$visit_typology (bundle); writes outputs/tables/F_visit_typology.csv.
vt <- A$visit_typology |> mutate(vtype=en_lab(vtype))
addXL("F_visit_typology", vt)
ggplot(vt, aes(reorder(vtype,wt), wt, fill=vtype)) + geom_col(width=.7) +
  geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3, color=NAVY) + coord_flip() +
  scale_fill_manual(values=colorRampPalette(COLS6)(nrow(vt)), guide="none") +
  scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.18))) +
  labs(title="FKRTL Maternal Episode Typology Unit: visits (cohort)",
       subtitle="Delivery, pregnancy supervision (ANC), puerperium, complications.",
       x=NULL, y="Visits (weighted)", caption=CAP_COH) + th()
}

# ---- f-anc-dist (figure, id anc-dist)
FIG[["anc-dist"]] <- {
# Figure: Distribution of Antenatal Contacts per Delivery Episode (Unit: delivery episodes (cohort)).
# Reads A$anc_dist, A$anc_ind (bundle); writes outputs/tables/F_anc_distribution.csv.
ad <- A$anc_dist |> mutate(anc_grp=factor(anc_grp, levels=c("0","1-3","4-5","6-7","8+")))
addXL("F_anc_distribution", ad)
ggplot(ad, aes(anc_grp, pct, fill=anc_grp)) + geom_col(width=.7) +
  geom_text(aes(label=paste0(pct,"%")), vjust=-0.4, size=3, color=NAVY) +
  scale_fill_manual(values=c("0"=RED,"1-3"=ORANGE,"4-5"=AMBER,"6-7"=TEAL,"8+"=GREEN), guide="none") +
  scale_y_continuous(expand=expansion(mult=c(0,.12))) +
  labs(title="Distribution of Antenatal Contacts per Delivery Episode Unit: delivery episodes (cohort)",
       subtitle=sprintf("Mean %s contacts; K4 (>=4) %s%%, K6 (>=6) %s%% (claims proxy, under-estimate).",
         A$anc_ind$mean_anc, A$anc_ind$k4, A$anc_ind$k6),
       x="Number of antenatal contacts (proxy)", y="% of episodes", caption=CAP_COH) + th()
}

# ---- f-anc-trim (figure, id anc-trim)
FIG[["anc-trim"]] <- {
# Figure: Antenatal Contacts per Trimester, Observed (claims) vs WHO Target (Unit: contacts/episode).
# Reads A$anc_trim (bundle); writes outputs/tables/F_anc_trimester.csv.
at <- A$anc_trim |> tidyr::pivot_longer(c(mean_contacts,who_target), names_to="seri", values_to="v") |>
  mutate(seri=recode(seri, mean_contacts="Observed mean (claims)", who_target="WHO 2016 target"))
addXL("F_anc_trimester", A$anc_trim)
ggplot(at, aes(trimester, v, fill=seri)) + geom_col(position="dodge", width=.7) +
  geom_text(aes(label=round(v,1)), position=position_dodge(.7), vjust=-0.4, size=3, color=NAVY) +
  scale_fill_manual(values=c("Observed mean (claims)"=BLUE,"WHO 2016 target"=GREEN), name=NULL) +
  scale_y_continuous(expand=expansion(mult=c(0,.12))) +
  labs(title="Antenatal Contacts per Trimester, Observed (claims) vs WHO Target Unit: contacts/episode",
       subtitle="WHO 2016 targets 8 contacts (1 in T1, 2 in T2, 5 in T3). The claims shortfall is partly ANC at midwives/puskesmas without claims.",
       x=NULL, y="Mean contacts", caption=CAP_COH) + th()
}

# ---- f-anc-seg (table, id anc-seg)
TAB[["anc-seg"]] <- {
# Table F.1: Antenatal Contacts by Membership Segment (Unit: delivery episodes (cohort)).
# Reads A$anc_by_seg (bundle); writes outputs/tables/F_anc_by_segment.csv.
addXL("F_anc_by_segment", A$anc_by_seg)
gt::gt(A$anc_by_seg |> mutate(segmen=en_lab(segmen))) |>
  gt::cols_label(segmen="Segment", n_ep="Episodes (sample)", mean_anc="Mean contacts", k4="K4 (%)", early_t1="Early ANC T1 (%)") |>
  gt::tab_header(title=gt::md("**Table F.1, Antenatal Contacts by Membership Segment** _Unit: delivery episodes (cohort)_")) |>
  gt::fmt_number(columns=n_ep, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=k4, colors=scales::col_numeric(c("#EBD5DC",ARC[["GREEN"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| early ANC = first contact in the first trimester (claims proxy)"))) |> gfmt()
}

# ---- chunk-43 (figure, id delivery-mode)
FIG[["delivery-mode"]] <- {
# Figure: mode of JKN-served delivery, caesarean ratio of the cohort (Unit: delivery episodes (cohort)).
# Reads A$delivery_mode, A$cs_overall (bundle); writes outputs/tables/F_delivery_mode.csv.
dm <- A$delivery_mode |> mutate(mode=en_lab(mode))
addXL("F_delivery_mode", dm)
ggplot(dm, aes(reorder(mode,wt), wt, fill=mode)) + geom_col(width=.55) +
  geom_text(aes(label=paste0(fmt(wt)," (",pct,"%)")), hjust=-0.05, size=3, color=NAVY) + coord_flip() +
  scale_fill_manual(values=c("Caesarean (O-6-10/O-7-10)"=RED,"Vaginal (O-6-11/12/13)"=GREEN), guide="none") +
  scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.24))) +
  labs(title=sprintf("Mode of JKN-Served Delivery, Caesarean Ratio %s%% Unit: delivery episodes (cohort)", A$cs_overall$cs_pct_wt),
       subtitle="Based on INA-CBG delivery codes (reliable). FKRTL deliveries skew toward referral, so the ratio is an upper bound.",
       x=NULL, y="Deliveries (weighted)", caption=CAP_COH) + th()
}

# ---- plt-caesarean-ratio-by-membership-segm (figure, id cs-segment)
FIG[["cs-segment"]] <- {
# Figure: Caesarean Ratio by Membership Segment & Ward Class (Unit: delivery episodes (cohort)).
# Reads A$cs_by_segment, A$cs_by_kelas (bundle); writes outputs/tables/F_cs_by_segment.csv,
# outputs/tables/F_cs_by_kelas.csv.
csg <- A$cs_by_segment |> transmute(dim="Segment", lab=en_lab(segmen), v=cs_pct_wt)
csk <- A$cs_by_kelas |> transmute(dim="Ward Class", lab=en_lab(kelas), v=cs_pct_wt)
csc <- bind_rows(csg, csk)
addXL("F_cs_by_segment", A$cs_by_segment); addXL("F_cs_by_kelas", A$cs_by_kelas)
ggplot(csc, aes(reorder(lab,v), v, fill=dim)) + geom_col(width=.65) +
  geom_text(aes(label=paste0(v,"%")), hjust=-0.1, size=3, color=NAVY) + coord_flip() +
  facet_wrap(~dim, scales="free_y") +
  scale_fill_manual(values=c("Segment"=BLUE,"Ward Class"=PURPLE), guide="none") +
  scale_y_continuous(expand=expansion(mult=c(0,.18)), limits=c(0,NA)) +
  labs(title="Caesarean Ratio by Membership Segment & Ward Class Unit: delivery episodes (cohort)",
       subtitle="A socioeconomic gradient in caesarean = a signal that ability-to-pay/preference influences mode of delivery.",
       x=NULL, y="Caesarean ratio (%)", caption=CAP_COH) + th()
}

# ---- f-cs-prov (figure, id cs-prov)
FIG[["cs-prov"]] <- {
# Figure: Caesarean Ratio by Province (JKN deliveries) (Unit: delivery episodes (cohort)).
# Reads A$cs_by_prov (bundle); writes outputs/tables/F_cs_by_provinsi.csv.
cpv <- A$cs_by_prov |> mutate(prov_name=fct_reorder(prov_name, cs_pct_wt))
addXL("F_cs_by_provinsi", A$cs_by_prov)
ggplot(cpv, aes(cs_pct_wt, prov_name, fill=cs_pct_wt)) +
  geom_col(width=.75) + geom_text(aes(label=paste0(cs_pct_wt,"%")), hjust=-0.1, size=2.6, color=NAVY) +
  geom_vline(xintercept=15, linetype="dashed", color=GREEN) +
  scale_fill_gradient(low=AMBER, high=RED, guide="none") +
  scale_x_continuous(expand=expansion(mult=c(0,.12)), limits=c(0,NA)) +
  labs(title="Caesarean Ratio by Province (JKN deliveries) Unit: delivery episodes (cohort)",
       subtitle="Green line = WHO 15% upper bound. Provincial variation reflects practice & availability of surgical capacity.",
       x="Caesarean ratio (%)", y=NULL, caption=CAP_COH) + th()
}

# ---- f-robson (table, id robson)
TAB[["robson"]] <- {
# Table F.2: Generalised Robson Classification (proxy) (Unit: delivering mothers (cohort)).
# Reads A$robson (bundle); writes outputs/tables/F_robson.csv.
if(!is.null(A$robson)){
  robT <- A$robson |> mutate(robson=en_lab(robson))
  addXL("F_robson", robT)
  gt::gt(robT) |>
    gt::cols_label(robson="Robson group (proxy)", n_deliv="Deliveries (sample)", n_cs="Caesarean (sample)",
                   cs_pct="Caesarean ratio (%)", grp_share="Group share (%)") |>
    gt::tab_header(title=gt::md("**Table F.2, Generalised Robson Classification (proxy)** _Unit: delivering mothers (cohort)_")) |>
    gt::fmt_number(columns=c(n_deliv,n_cs), decimals=0, use_seps=TRUE) |>
    gt::data_color(columns=cs_pct, colors=scales::col_numeric(c("#EBD5DC",ARC[["RED"]]),domain=NULL)) |>
    gt::tab_source_note(gt::md(paste(CAP_COH,"| mother-level proxy: parity and onset of labour are not coded and groups 1 to 4 are merged, so the table is not a validated Robson table per delivery"))) |> gfmt()
} else cat("Robson not available in this bundle.")
}

# ---- plt-generalised-robson-classification (figure, id robson)
FIG[["robson"]] <- {
# Figure: Generalised Robson Classification (proxy), Group Share & Caesarean Ratio (Unit: delivering mothers
# (cohort)).
# Reads A$robson (bundle).
if(!is.null(A$robson)){
  rb <- A$robson |> mutate(robson=fct_reorder(en_lab(robson), grp_share))
  ggplot(rb, aes(grp_share, robson)) +
    geom_col(aes(fill="Group share"), width=.6) +
    geom_point(aes(x=cs_pct, color="Group caesarean ratio (%)"), size=3) +
    scale_fill_manual(values=c("Group share"=BLUE), name=NULL) +
    scale_color_manual(values=c("Group caesarean ratio (%)"=RED), name=NULL) +
    geom_text(aes(grp_share, label=paste0(grp_share,"%")), hjust=-0.15, size=2.8, color=NAVY) +
    geom_text(aes(cs_pct, label=paste0("CS ",cs_pct,"%")), vjust=-1, size=2.6, color=RED) +
    scale_x_continuous(expand=expansion(mult=c(0,.18)), limits=c(0,NA)) +
    labs(title="Generalised Robson Classification (proxy), Group Share & Caesarean Ratio Unit: delivering mothers (cohort)",
         subtitle="Bars = group share; red points = within-group caesarean ratio. Previous caesarean & malpresentation drive caesarean.",
         x="% / caesarean ratio", y=NULL, caption=CAP_COH) + th()
}
}

# ---- plt-obstetric-morbidity-among-served-m (figure, id morbidity)
FIG[["morbidity"]] <- {
# Figure: Obstetric Morbidity Among Served Mothers (Unit: unique mothers (cohort, FKL15A+SDX scan)).
# Reads A$morbidity (bundle); writes outputs/tables/F_morbidity.csv.
mb <- A$morbidity |> head(15) |> mutate(kondisi=fct_reorder(en_lab(kondisi), n_pts))
addXL("F_morbidity", A$morbidity |> mutate(kondisi=en_lab(kondisi)))
ggplot(mb, aes(n_pts, kondisi, fill=pct)) +
  geom_col(width=.74) + geom_text(aes(label=paste0(fmt(n_pts)," (",pct,"%)")), hjust=-0.04, size=2.5, color=NAVY) +
  scale_fill_gradient(low=AMBER, high=RED, guide="none") +
  scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.24)), limits=c(0,NA)) +
  labs(title="Obstetric Morbidity Among Served Mothers Unit: unique mothers (cohort, FKL15A+SDX scan)",
       subtitle="% of the served maternal cohort. Scan of admission/primary/secondary diagnoses (under-capture when not claimed).",
       x="Mothers (sample)", y=NULL, caption=CAP_COH) + th()
}

# ---- tab-f-6 (table, id morbidity)
TAB[["morbidity"]] <- {
# Table F.6: Obstetric Morbidity Among Served Mothers (Unit: unique mothers (cohort, FKL15A+SDX scan)).
# Reads A$morbidity, A$n_mat_pts (bundle).
gt::gt(A$morbidity |> mutate(kondisi=en_lab(kondisi))) |>
  gt::cols_label(kondisi="Obstetric condition", n_pts="Mothers (sample)", pct="% of cohort") |>
  gt::tab_header(title=gt::md("**Table F.6, Obstetric Morbidity Among Served Mothers** _Unit: unique mothers (cohort, FKL15A+SDX scan)_")) |>
  gt::fmt_number(columns=n_pts, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=pct, colors=scales::col_numeric(c("#F5EBD3",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| counts are mothers in the sample, not weighted; shares are of the", fmt(A$n_mat_pts), "mothers of the cohort; code O66 (other obstructed labour) is over-coded; lower bound for complications that are not claimed"))) |> gfmt()
}

# ---- f-pnc (figure, id pnc)
FIG[["pnc"]] <- {
# Figure: Postnatal Care (PNC) Contacts per Delivery Episode, within 42 Days (Unit: episodes (cohort)).
# Reads A$pnc_ind (bundle); writes outputs/tables/F_pnc.csv.
pn <- A$pnc_ind
pncd <- data.frame(
  Window=c("Any postnatal contact (0-42 d)","Week 1 (0-7 d)","Weeks 2-4 (8-28 d)","Weeks 5-6 (29-42 d)"),
  pct=c(pn$any_pnc, pn$pnc_7d, pn$pnc_8_28d, pn$pnc_29_42d))
addXL("F_pnc", pncd)
ggplot(pncd, aes(reorder(Window,pct), pct, fill=pct)) + geom_col(width=.62) +
  geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3, color=NAVY) + coord_flip() +
  scale_fill_gradient(low=RED, high=GREEN, guide="none") +
  scale_y_continuous(expand=expansion(mult=c(0,.15)), limits=c(0,NA)) +
  labs(title="Postnatal Care (PNC) Contacts per Delivery Episode, within 42 Days Unit: episodes (cohort)",
       subtitle="Claims proxy: Z39/puerperium-coded visits after discharge. WHO recommends contacts on day 3, days 7-14, & 6 weeks.",
       x=NULL, y="% of episodes with a contact", caption=CAP_COH) + th()
}

# ---- f-pnc-tab (table, id pnc)
TAB[["pnc"]] <- {
# Table F.5: Postnatal Care (PNC) Contacts by Time Window (Unit: delivery episodes (cohort)).
# Reads objects prepared in the chunks above.
gt::gt(pncd) |>
  gt::cols_label(Window="Postnatal time window", pct="% of episodes with a contact") |>
  gt::tab_header(title=gt::md("**Table F.5, Postnatal Care (PNC) Contacts by Time Window** _Unit: delivery episodes (cohort)_")) |>
  gt::fmt_number(columns=pct, decimals=1) |>
  gt::data_color(columns=pct, colors=scales::col_numeric(c("#EBD5DC",ARC[["GREEN"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| claims proxy from code Z39 and puerperium diagnoses; an under-estimate because much postnatal care is given by midwives and at puskesmas without a claim"))) |> gfmt()
}

# rule of 10: 2016 records fewer than 10 deaths in hospital, so the deaths by year pool 2016 to 2018 (figure and workbook)
pool_death_year <- function(d) {
  d <- d |> mutate(yr = as.integer(yr), period = ifelse(yr <= 2018, "2016-2018", as.character(yr))) |>
    group_by(period) |> summarise(raw_deaths = sum(raw_deaths), .groups = "drop")
  if (any(d$raw_deaths > 0 & d$raw_deaths < 10)) stop("a period holds fewer than 10 deaths: pool it further", call. = FALSE)
  d
}

# ---- f-mortality (table, id mortality)
TAB[["mortality"]] <- {
# Table F.3: Maternal Mortality & Near-miss (claims proxy) (Unit: episodes/mothers (cohort)).
# Reads A$mat_death_overall, A$mmr_proxy, A$near_miss, A$mat_death_year (bundle); writes
# outputs/tables/F_mortality_proxy.csv, outputs/tables/F_mortality_year.csv.
md <- A$mat_death_overall; mp <- A$mmr_proxy; nm <- A$near_miss
mmr_per100k <- round(md$raw_deaths / mp$deliveries * 100000)
nm_per1000  <- round(nm$near_miss / nm$deliveries * 1000, 1)
mort <- data.frame(
  Indicator=c("In-hospital maternal deaths (sample)","JKN deliveries (sample, denominator)",
              "Proxy death ratio per 100,000 JKN deliveries","Near-miss proxy per 1,000 JKN deliveries"),
  Value=c(fmt(md$raw_deaths), fmt(mp$deliveries), fmt(mmr_per100k), nm_per1000))
addXL("F_mortality_proxy", mort)
addXL("F_mortality_year", pool_death_year(A$mat_death_year))
gt::gt(mort) |>
  gt::cols_label(Indicator="Indicator", Value="Value") |>
  gt::tab_header(title=gt::md("**Table F.3, Maternal Mortality & Near-miss (claims proxy)** _Unit: episodes/mothers (cohort)_")) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| an undercount: deaths in hospital on maternal admissions only, and not a maternal mortality ratio"))) |> gfmt()
}

# ---- f-mort-fig (figure, id deaths)
FIG[["deaths"]] <- {
# Figure: Recorded In-Hospital Maternal Deaths per Year (proxy, undercount) (Unit: deaths (sample, cohort)).
# Reads A$mat_death_year (bundle).
my <- pool_death_year(A$mat_death_year)
ggplot(my, aes(period, raw_deaths)) + geom_col(fill=RED, width=.7) +
  geom_text(aes(label=raw_deaths), vjust=-0.4, size=3, color=NAVY) +
  scale_y_continuous(expand=expansion(mult=c(0,.13)), limits=c(0,NA)) +
  labs(title="Recorded In-Hospital Maternal Deaths per Year (proxy, undercount) Unit: deaths (sample, cohort)",
       subtitle="In-hospital deaths on maternal admissions only (FKL14=3). Not the MMR; ignores deaths at home/in transit/outside JKN.",
       x=NULL, y="Recorded deaths (sample)", caption=CAP_COH) + th()
}

# ---- f-riskesdas (table, id triangulation)
TAB[["triangulation"]] <- {
# Table F.4: Riskesdas/SKI Triangulation vs JKN-Served (Coverage/treatment gap).
# Reads A$anc_ind, A$morbidity (bundle); writes outputs/tables/F_riskesdas_triangulation.csv.
anc_k4_jkn <- A$anc_ind$k4; anc_k6_jkn <- A$anc_ind$k6
anaemia_jkn <- A$morbidity$pct[A$morbidity$kondisi=="Anemia dalam kehamilan (O99.0/D50)"]
tri <- tibble::tibble(
  Indicator=c("ANC >=4 contacts (K4)","ANC >=6 contacts (K6/new standard)","Facility-based delivery","Anaemia in pregnancy (measured Hb)"),
  `Community (Riskesdas/SKI)`=c("~88-90% (SKI 2023)","~63% (SKI 2023, 6x standard)","~91% (SKI 2023)","~48.9% (Riskesdas 2018, Hb<11)"),
  `JKN-served / recorded`=c(paste0(anc_k4_jkn,"% (claims proxy)"), paste0(anc_k6_jkn,"% (claims proxy)"),
     "mostly referral deliveries (Pillar A/F)", paste0(anaemia_jkn,"% (claims code)")),
  Interpretation=c("Claims ANC < survey: most ANC at midwives/puskesmas without claims",
                 "New 6x standard; even the survey achievement is still low",
                 "Facility birth high in survey; JKN finances most referral deliveries",
                 "Large coding gap vs measured Hb: anaemia under-detected/under-coded in claims"))
addXL("F_riskesdas_triangulation", tri)
gt::gt(tri) |>
  gt::tab_header(title=gt::md("**Table F.4, Riskesdas/SKI Triangulation vs JKN-Served** _Coverage/treatment gap_")) |>
  gt::tab_source_note(gt::md("Community values from the Basic Health Research (Riskesdas) 2018 and the Indonesia Health Survey (SKI) 2023 of the Ministry of Health, taken from an earlier calculation; the values were not read again from the survey reports for this paper. JKN values are claims proxies. Definitions and denominators differ between the two sources, so the table shows the direction of the gap and not a precise difference.")) |> gfmt()
}

# ---- plt-comorbidity-in-mothers-served-for (figure, id comorbid)
FIG[["comorbid"]] <- {
# Figure: Comorbidity in Mothers Served for Maternal Care (Unit: unique mothers (cohort, FKL15A+SDX scan)).
# Reads A$comorbid (bundle); writes outputs/tables/G_comorbidity.csv.
cm <- A$comorbid |> mutate(komorbid=fct_reorder(en_lab(komorbid), n_pts))
addXL("G_comorbidity", A$comorbid |> mutate(komorbid=en_lab(komorbid)))
ggplot(cm, aes(n_pts, komorbid, fill=pct)) + geom_col(width=.7) +
  geom_text(aes(label=paste0(fmt(n_pts)," (",pct,"%)")), hjust=-0.04, size=2.7, color=NAVY) +
  scale_fill_gradient(low=TEAL, high=NAVY, guide="none") +
  scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.24)), limits=c(0,NA)) +
  labs(title="Comorbidity in Mothers Served for Maternal Care Unit: unique mothers (cohort, FKL15A+SDX scan)",
       subtitle="Anaemia, chronic hypertension, diabetes, TB, HIV, mental health, genitourinary. % of the mother cohort.",
       x="Mothers (sample)", y=NULL, caption=CAP_COH) + th()
}

# ---- tab-g-1 (table, id comorbid)
TAB[["comorbid"]] <- {
# Table G.1: Comorbidity in Mothers Served for Maternal Care (Unit: unique mothers (cohort, FKL15A+SDX scan)).
# Reads A$comorbid, A$n_mat_pts (bundle).
gt::gt(A$comorbid |> mutate(komorbid=en_lab(komorbid))) |>
  gt::cols_label(komorbid="Comorbidity", n_pts="Mothers (sample)", pct="% of cohort") |>
  gt::tab_header(title=gt::md("**Table G.1, Comorbidity in Mothers Served for Maternal Care** _Unit: unique mothers (cohort, FKL15A+SDX scan)_")) |>
  gt::fmt_number(columns=n_pts, decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=pct, colors=scales::col_numeric(c("#D6E9EC",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| counts are mothers in the sample (not weighted); % of the cohort of", fmt(A$n_mat_pts), "mothers with a maternal hospital claim, whose hospital claims were all scanned in FKL15A (admission diagnosis) and SDX (secondary diagnoses); lower bound"))) |> gfmt()
}

# ---- plt-distribution-of-non-obstetric-como (figure, id multimorbidity)
FIG[["multimorbidity"]] <- {
# Figure: Distribution of Non-Obstetric Comorbidity Count per Mother (G2) (Unit: unique mothers (cohort)).
# Reads A$multimorbidity (the published table, or the recount from data/hospital_claims.rds when that file exists); writes outputs/tables/G_multimorbidity.csv.
mm <- A$multimorbidity |> mutate(cc=factor(cc, levels=c("0","1","2","3+"))) |> filter(!is.na(cc))
addXL("G_multimorbidity", A$multimorbidity)
ggplot(mm, aes(cc, pct, fill=cc)) + geom_col(width=.7) +
  geom_text(aes(label=paste0(pct,"%")), vjust=-0.4, size=3.1, color=NAVY) +
  scale_fill_manual(values=c("0"="#AED3D9","1"=TEAL,"2"=AMBER,"3+"=RED), guide="none") +
  scale_y_continuous(expand=expansion(mult=c(0,.13))) +
  labs(title="Distribution of Non-Obstetric Comorbidity Count per Mother (G2) Unit: unique mothers (cohort)",
       subtitle=sprintf("%s mothers (%s%%) carry >=1 non-obstetric comorbidity (hypertension/diabetes/anaemia/TB/HIV/genitourinary/mental).",
         fmt(sum(mm$wt[mm$cc!="0"])), formatC(sum(mm$pct[mm$cc!="0"]),format="f",digits=1)),
       x="Number of non-obstetric comorbidities", y="% of mothers", caption=CAP_COH) + th()
}

# ---- tab-g-2 (table, id multimorbidity)
TAB[["multimorbidity"]] <- {
# Table G.2: Non-Obstetric Multimorbidity per Mother (G2) (Unit: unique mothers (cohort)).
# Reads A$multimorbidity (the published table, or the recount from data/hospital_claims.rds when that file exists).
gt::gt(A$multimorbidity |> mutate(cc=as.character(cc)) |> filter(!is.na(cc)) |> select(cc, raw, wt, pct)) |>
  gt::cols_label(cc="Comorbidity count", raw="Mothers (sample)", wt="Mothers (weighted)", pct="% of mothers") |>
  gt::tab_header(title=gt::md("**Table G.2, Non-Obstetric Multimorbidity per Mother (G2)** _Unit: unique mothers (cohort)_")) |>
  gt::fmt_number(columns=c(raw,wt), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=pct, colors=scales::col_numeric(c("#D6E9EC",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste0(CAP_COH,"| comorbidity = three-character code in FKL15A or SDX on any hospital claim, lower bound", if (isTRUE(A$g23_recounted)) "; counted from the hospital claim rows, a missing diagnosis field counting as no diagnosis" else ""))) |> gfmt()
}

# ---- plt-maternal-comorbidity-co-occurrence (figure, id cooccur)
FIG[["cooccur"]] <- {
# Figure: Maternal Comorbidity Co-occurrence Matrix (G4) (Unit: unique mothers (cohort)).
# Reads A$cooccur (the published matrix, or the recount from data/hospital_claims.rds when that file exists); writes outputs/tables/G_cooccurrence_matrix.csv.
co <- A$cooccur |> mutate(row=en_lab(row), col=en_lab(col))
addXL("G_cooccurrence_matrix", co)
co2 <- co |> mutate(row=factor(row, levels=rev(unique(row))), col=factor(col, levels=unique(col)))
ggplot(co2, aes(col, row, fill=both_pct)) + geom_tile(color="white", linewidth=.6) +
  geom_text(aes(label=formatC(both_pct,format="f",digits=1)), size=2.9, color=ifelse(co2$both_pct>1.2,"white",NAVY)) +
  scale_fill_gradient(low="#F7EEF1", high=NAVY, name="% of mothers with both") +
  labs(title="Maternal Comorbidity Co-occurrence Matrix (G4) Unit: unique mothers (cohort)",
       subtitle="Diagonal = single-condition prevalence; other cells = % of mothers with BOTH conditions (weighted).",
       x=NULL, y=NULL, caption=CAP_COH) + th() +
  theme(axis.text.x=element_text(angle=20, hjust=1), panel.grid=element_blank(), legend.position="right")
}

# ---- tab-g-3 (table, id pairs)
TAB[["pairs"]] <- {
# Table G.3: Most Frequently Co-occurring Comorbidity Pairs (G4) (Unit: unique mothers (cohort)).
# Reads co (the co-occurrence matrix of the chunk above).
gt::gt(co |> filter(as.character(row)!=as.character(col)) |> arrange(desc(both_pct)) |> head(10)) |>
  gt::cols_label(row="Condition A", col="Condition B", both_pct="% of mothers with both", n_both="Mothers (weighted)") |>
  gt::tab_header(title=gt::md("**Table G.3, Most Frequently Co-occurring Comorbidity Pairs (G4)** _Unit: unique mothers (cohort)_")) |>
  gt::fmt_number(columns=n_both, decimals=0, use_seps=TRUE) |>
  gt::fmt_number(columns=both_pct, decimals=1) |>
  gt::data_color(columns=both_pct, colors=scales::col_numeric(c("#F7EEF1",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste0(CAP_COH,"| weighted co-occurrence; FKL15A and SDX scanned", if (isTRUE(A$g23_recounted)) "; counted from the hospital claim rows, a missing diagnosis field counting as no diagnosis" else ""))) |> gfmt()
}

# ---- plt-maternal-fkrtl-claims-spending-per (figure, id cost-year)
FIG[["cost-year"]] <- {
# Figure: Maternal FKRTL Claims Spending per Year (FKL48) (Unit: billion Rupiah (reguler)).
# Reads A$cost_year_reg (frozen from the published edition); writes outputs/tables/H_cost_year_reguler.csv.
## AUTHORITATIVE per-year cost on reguler (raw in-sample AND weighted projection), latest-year headline
cyr <- A$cost_year_reg
addXL("H_cost_year_reguler", cyr)
cyl <- cyr |> select(yr, cost_bil_insample, cost_bil_proj) |>
  tidyr::pivot_longer(c(cost_bil_insample, cost_bil_proj), names_to="basis", values_to="bil") |>
  mutate(basis=recode(basis, cost_bil_insample="Raw in-sample (~1%)", cost_bil_proj="National projection (PSTV15)"))
ggplot(cyl, aes(yr, bil, fill=basis)) +
  geom_col(position="dodge", width=.72) +
  scale_fill_manual(values=c("Raw in-sample (~1%)"=TEAL,"National projection (PSTV15)"=NAVY), name=NULL) +
  yrx() + scale_y_continuous(expand=expansion(mult=c(0,.13)), limits=c(0,NA)) +
  labs(title="Maternal FKRTL Claims Spending per Year (FKL48) Unit: billion Rupiah (reguler)",
       subtitle="Reguler base. Two scales: raw in-sample (~1% sample) and PSTV15-weighted national projection. Read each year separately.",
       x=NULL, y="Spending (billion Rp)", caption=CAP_REG) + th()
}

# ---- tab-h-1 (table, id cost-mode)
TAB[["cost-mode"]] <- {
# Table H.1: Cost by Mode of Delivery (FKL48) (Unit: delivery claims (cohort)).
# Reads A$cost_delivery, A$cs_cost_share (bundle); writes outputs/tables/H_cost_delivery.csv.
cd <- A$cost_delivery |> mutate(mode=en_lab(mode))
addXL("H_cost_delivery", cd)
gt::gt(cd) |>
  gt::cols_label(mode="Mode of delivery", n_claims="Claims (sample)", mean_cost="Mean cost (Rp)",
                 median_cost="Median cost (Rp)", total_bil_idr="Total (billion Rp)") |>
  gt::tab_header(title=gt::md("**Table H.1, Cost by Mode of Delivery (FKL48)** _Unit: delivery claims (cohort)_"),
    subtitle=gt::md(sprintf("_Caesarean absorbs ~%s%% of total delivery spending_", A$cs_cost_share))) |>
  gt::fmt_number(columns=c(n_claims,mean_cost,median_cost), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=mean_cost, colors=scales::col_numeric(c("#F5EBD3",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- plt-mean-claim-cost-by-mode-of-deliver (figure, id cost-mode)
FIG[["cost-mode"]] <- {
# Figure: Mean Claim Cost by Mode of Delivery (FKL48) (Unit: Rupiah per claim (cohort)).
# Reads A$cost_delivery, A$cs_cost_share (bundle).
cdf <- A$cost_delivery |> filter(!is.na(mode)) |> mutate(mode=fct_reorder(en_lab(mode), mean_cost))
ggplot(cdf, aes(mean_cost, mode, fill=mode)) + geom_col(width=.5) +
  geom_text(aes(label=paste0("Rp",formatC(mean_cost,format="d",big.mark=","))), hjust=-0.05, size=3, color=NAVY) +
  scale_fill_manual(values=c("Caesarean"=RED,"Vaginal"=GREEN), guide="none") +
  scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()), expand=expansion(mult=c(0,.24)), limits=c(0,NA)) +
  labs(title="Mean Claim Cost by Mode of Delivery (FKL48) Unit: Rupiah per claim (cohort)",
       subtitle=sprintf("Caesarean absorbs ~%s%% of total delivery spending; the unit cost of caesarean far exceeds vaginal.", A$cs_cost_share),
       x="Mean cost (Rp)", y=NULL, caption=CAP_COH) + th()
}

# ---- plt-claims-spending-by-maternal-diagno (figure, id cost-group)
FIG[["cost-group"]] <- {
# Figure: Claims Spending by Maternal Diagnostic Group (Unit: billion Rp (cohort)).
# Reads A$cost_group (bundle); writes outputs/tables/H_cost_group.csv.
cgp <- A$cost_group |> mutate(grp=en_lab(as.character(grp))) |> filter(!is.na(grp)) |> group_by(grp) |>
  summarise(total_bil_idr=sum(total_bil_idr), .groups="drop") |> arrange(desc(total_bil_idr)) |>
  mutate(grp=fct_reorder(grp, total_bil_idr))
addXL("H_cost_group", A$cost_group |> mutate(grp=en_lab(as.character(grp))))
ggplot(cgp, aes(total_bil_idr, grp, fill=total_bil_idr)) + geom_col(width=.72) +
  geom_text(aes(label=paste0("Rp",round(total_bil_idr,1),"B")), hjust=-0.05, size=2.7, color=NAVY) +
  scale_fill_gradient(low=TEAL, high=NAVY, guide="none") +
  scale_x_continuous(expand=expansion(mult=c(0,.22)), limits=c(0,NA)) +
  labs(title="Claims Spending by Maternal Diagnostic Group Unit: billion Rp (cohort)",
       subtitle="Severe complications & deliveries absorb the largest spending.",
       x="Spending (billion Rp)", y=NULL, caption=CAP_COH) + th()
}

# ---- h-pareto (figure, id pareto)
FIG[["pareto"]] <- {
# Figure: Maternal Spending Concentration (Pareto) (Unit: mothers (cohort)).
# Reads A$pareto (bundle); writes outputs/tables/H_pareto.csv.
pr <- A$pareto
addXL("H_pareto", pr)
ggplot(pr, aes(factor(top_pct), spend_share)) +
  geom_col(fill=AMBER, width=.6) + geom_text(aes(label=paste0(spend_share,"%")), vjust=-0.4, size=3.2, color=NAVY) +
  scale_y_continuous(expand=expansion(mult=c(0,.12)), limits=c(0,100)) +
  labs(title="Maternal Spending Concentration (Pareto) Unit: mothers (cohort)",
       subtitle="What % of total spending is absorbed by the costliest X% of mothers. High concentration = catastrophic complication burden.",
       x="% costliest mothers (top)", y="% of total spending absorbed", caption=CAP_COH) + th()
}

# ---- h-cbg (table, id cbg)
TAB[["cbg"]] <- {
# Table H.2: Top 15 INA-CBG Groups (volume) (Unit: claims (cohort)).
# Reads A$cbg_top (bundle); writes outputs/tables/H_inacbg_top.csv.
cbg <- A$cbg_top
addXL("H_inacbg_top", cbg)
gt::gt(cbg) |>
  gt::cols_label(cbg="INA-CBG code", n_claims="Claims (sample)", total_bil_idr="Total (billion Rp)", mean_cost="Mean cost (Rp)") |>
  gt::tab_header(title=gt::md("**Table H.2, Top 15 INA-CBG Groups (volume)** _Unit: claims (cohort)_")) |>
  gt::fmt_number(columns=c(n_claims,mean_cost), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=n_claims, colors=scales::col_numeric(c("#EBD5DC",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- i-served-prov (figure, id served-prov)
FIG[["served-prov"]] <- {
# Figure: Mothers Served for Maternal Care per 1,000 WRA by Province (Unit: per 1,000 WRA (reguler)).
# Reads A$reg_served_prov (bundle); writes outputs/tables/I_served_rate_prov.csv.
sp <- A$reg_served_prov |> filter(!is.na(prov_name)) |> mutate(prov_name=fct_reorder(prov_name, rate_per1000))
addXL("I_served_rate_prov", A$reg_served_prov)
ggplot(sp, aes(rate_per1000, prov_name, fill=island)) +
  geom_col(width=.75) + geom_text(aes(label=rate_per1000), hjust=-0.1, size=2.6, color=NAVY) +
  scale_fill_manual(values=ISL_COLS, name=NULL) +
  scale_x_continuous(expand=expansion(mult=c(0,.12)), limits=c(0,NA)) +
  labs(title="Mothers Served for Maternal Care per 1,000 WRA by Province Unit: per 1,000 WRA (reguler)",
       subtitle="Numerator (mothers served) & denominator (WRA 15-49) both from reguler. Low = under-served relative to women of reproductive age.",
       x="Mothers served per 1,000 women 15-49", y=NULL, caption=CAP_REG) + th()
}

# ---- plt-served-rate-per-1-000-wra-by-segme (figure, id segment-rate)
FIG[["segment-rate"]] <- {
# Figure: Served-rate per 1,000 WRA by Segment.
# Reads A$reg_served_seg, A$equity_segment (bundle); writes outputs/tables/I_served_rate_segment.csv,
# outputs/tables/I_equity_segment.csv.
ss <- A$reg_served_seg |> mutate(segmen=fct_reorder(en_lab(segmen), rate_per1000), pbi=en_lab(pbi))
addXL("I_served_rate_segment", A$reg_served_seg |> mutate(segmen=en_lab(segmen), pbi=en_lab(pbi)))
p1 <- ggplot(ss, aes(rate_per1000, segmen, fill=pbi)) + geom_col(width=.65) +
  geom_text(aes(label=rate_per1000), hjust=-0.1, size=3, color=NAVY) +
  scale_fill_manual(values=c("PBI (subsidised)"=TEAL,"Non-PBI"=AMBER), name=NULL) +
  scale_x_continuous(expand=expansion(mult=c(0,.18)), limits=c(0,NA)) +
  labs(title="Served rate per 1,000 women 15-49, by segment", subtitle="Regular sample", x="per 1,000 women 15-49", y=NULL) + th0(10)
eq <- A$equity_segment |> mutate(pbi=en_lab(pbi))
p2 <- ggplot(eq, aes(pbi, pct_cs, fill=pbi)) + geom_col(width=.5) +
  geom_text(aes(label=paste0(pct_cs,"%")), vjust=-0.4, size=3, color=NAVY) +
  scale_fill_manual(values=c("PBI (subsidised)"=TEAL,"Non-PBI"=AMBER), guide="none") +
  scale_y_continuous(expand=expansion(mult=c(0,.13)), limits=c(0,NA)) +
  labs(title="% Ever Caesarean by PBI", subtitle="Unit: mothers (cohort)", x=NULL, y="% ever caesarean") + th0(10)
# Disclosure control: the companion table counts the mothers without a recorded segment (fewer than 10 in the sample, left out of
# A$equity_segment by the engine) with non-PBI, so that its rows add up to the cohort and no group under 10 is left to subtraction.
eq_tab <- pt |> mutate(pbi = ifelse(pbi %in% c("Non-PBI", "Missing"), "Non-PBI or missing", pbi)) |> group_by(pbi) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_visits=round(mean(visits_total),1), pct_inp=round(100*mean(any_inp),1),
    pct_cs=round(100*mean(ever_csection),1), median_cost=round(median(total_cost,na.rm=TRUE)), .groups="drop") |> mutate(pbi=en_lab(pbi))
addXL("I_equity_segment", eq_tab)
(p1 | p2) + patchwork::plot_annotation(theme=theme(plot.caption=element_text(color=GREY,size=8,hjust=1)))
}

# ---- i-island (figure, id island-cs)
FIG[["island-cs"]] <- {
# Figure: % of Mothers Ever Caesarean by Island (Unit: unique mothers (cohort)).
# Reads A$equity_island (bundle); writes outputs/tables/I_equity_island.csv.
ei <- A$equity_island |> mutate(island=fct_reorder(island, pct_cs))
addXL("I_equity_island", ei)
ggplot(ei, aes(pct_cs, island, fill=island)) + geom_col(width=.66) +
  geom_text(aes(label=paste0(pct_cs,"%")), hjust=-0.1, size=3, color=NAVY) +
  scale_fill_manual(values=ISL_COLS, guide="none") +
  scale_x_continuous(expand=expansion(mult=c(0,.14)), limits=c(0,NA)) +
  labs(title="% of Mothers Ever Caesarean by Island Unit: unique mothers (cohort)",
       subtitle="Inter-island variation marks differences in access to surgical capacity & clinical practice.",
       x="% ever caesarean", y=NULL, caption=CAP_COH) + th()
}

# ---- i-island-tab (table, id island)
TAB[["island"]] <- {
# Table I.2: Utilisation & Caesarean by Island (Unit: unique mothers (cohort)).
# Reads A$equity_island (bundle).
gt::gt(A$equity_island) |>
  gt::cols_label(island="Island", n_pts="Mothers (sample)", wt_pts="Mothers (weighted)",
                 mean_visits="Mean visits", pct_inp="% ever inpatient", pct_cs="% ever caesarean") |>
  gt::tab_header(title=gt::md("**Table I.2, Utilisation & Caesarean by Island** _Unit: unique mothers (cohort)_")) |>
  gt::fmt_number(columns=c(n_pts,wt_pts), decimals=0, use_seps=TRUE) |>
  gt::data_color(columns=pct_cs, colors=scales::col_numeric(c("#EBD5DC",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(CAP_COH)) |> gfmt()
}

# ---- i-repr (table, id repr)
TAB[["repr"]] <- {
# Table I.3: Representation Index of Maternal Mothers vs WRA (Unit: unique mothers (% per column)).
# Reads A$repr_index (bundle).
ri <- A$repr_index |> filter(char=="Pulau" | char=="Segmentasi (Membership)") |>
  mutate(char=en_lab(as.character(char)), level=en_lab(level))
gt::gt(ri, groupname_col="char") |>
  gt::cols_label(level="Category", Overall="Served mothers %", GeneralPop="Women 15-49 %", repr="Representation index") |>
  gt::tab_header(title=gt::md("**Table I.3, Representation Index of Maternal Mothers vs WRA** _Unit: unique mothers (% per column)_"),
    subtitle=gt::md("_Index = % maternal mothers / % WRA. >1 = over-represented; <1 = under-represented_")) |>
  gt::fmt_number(columns=c(Overall,GeneralPop,repr), decimals=2) |>
  gt::data_color(columns=repr, colors=scales::col_numeric(c("#EBD5DC","#E6F0E6",ARC[["GREEN"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP,"| WRA = women aged 15 to 49 years in the regular sample"))) |> gfmt()
}

# ---- plt-concentration-index-of-maternal-ca (figure, id ci)
FIG[["ci"]] <- {
# Figure: Concentration Index of Maternal Care (I6, SES-rank proxy = JKN segment) (Unit: index (cohort)).
# Reads A$ci_visits, A$ci_inp, A$ci_cs (frozen from the published edition); writes
# outputs/tables/I_concentration_index.csv.
cid <- data.frame(
  Measure=c("CI utilisation (visits)","CI ever inpatient","CI ever caesarean"),
  CI=c(A$ci_visits$CI, A$ci_inp$CI, A$ci_cs$CI)) |> filter(!is.na(CI)) |> mutate(Measure=fct_reorder(Measure, CI))
addXL("I_concentration_index", cid)
ggplot(cid, aes(CI, Measure, fill=CI>0)) + geom_col(width=.6) +
  geom_vline(xintercept=0, linetype="dashed", color=GREY) +
  geom_text(aes(label=formatC(CI,format="f",digits=3), hjust=ifelse(CI>0,-0.2,1.2)), size=3, color=NAVY) +
  scale_fill_manual(values=c("TRUE"=RED,"FALSE"=TEAL), name=NULL, labels=c("TRUE"="Pro-better-off (CI>0)","FALSE"="Pro-poor (CI<0)")) +
  scale_x_continuous(expand=expansion(mult=c(.2,.2))) +
  labs(title="Concentration Index of Maternal Care (I6, SES-rank proxy = JKN segment) Unit: index (cohort)",
       subtitle="CI>0 = concentrated among 'better-off' segments (pro-rich); CI<0 = pro-poor. Values near 0 = small utilisation inequality among those already served.",
       x="Concentration Index (CI)", y=NULL, caption=CAP_COH) + th()
}

# ---- tab-i-4 (table, id ci)
TAB[["ci"]] <- {
# Table I.4: Concentration Index (I6) (Unit: index (SES proxy = JKN segment)).
# Reads objects prepared in the chunks above.
gt::gt(cid) |>
  gt::cols_label(Measure="Outcome measure", CI="Concentration Index") |>
  gt::tab_header(title=gt::md("**Table I.4, Concentration Index (I6)** _Unit: index (SES proxy = JKN segment)_")) |>
  gt::fmt_number(columns=CI, decimals=3) |>
  gt::data_color(columns=CI, colors=scales::col_numeric(c(ARC[["TEAL"]],"#f8f9fa",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| the index lies between -1 and 1; position is ranked by membership segment (PBI APBN, PBI APBD, PBPU, PPU, non-worker), not by household wealth"))) |> gfmt()
}

# ---- plt-ses-gradient-mothers-ever-inpatien (figure, id ses-inp)
FIG[["ses-inp"]] <- {
# Figure: SES Gradient: % Mothers Ever Inpatient for Maternal Care, by Segment (I5) (Unit: unique mothers
# (cohort)).
# Reads A$ses_gradient_inp (rebuilt in R/02_rebuilt_objects.R); writes outputs/tables/I_ses_gradient_inp.csv.
sg <- A$ses_gradient_inp$table |> mutate(seg=fct_reorder(en_lab(seg), pct_pos))
addXL("I_ses_gradient_inp", A$ses_gradient_inp$table |> mutate(seg=en_lab(seg)))
ggplot(sg, aes(pct_pos, seg, fill=seg)) + geom_col(width=.66) +
  geom_text(aes(label=paste0(pct_pos,"%")), hjust=-0.06, size=3, color=NAVY) +
  scale_fill_manual(values=colorRampPalette(COLS6)(nrow(sg)), guide="none") +
  scale_x_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.13))) +
  labs(title="SES Gradient: % Mothers Ever Inpatient for Maternal Care, by Segment (I5) Unit: unique mothers (cohort)",
       subtitle=sprintf("Chi-square of segment x inpatient: chi2=%s (df=%s), p=%s, Cramer V=%s. %s",
         formatC(A$ses_gradient_inp$chisq,format="f",digits=0), A$ses_gradient_inp$df,
         format(A$ses_gradient_inp$p_value,scientific=TRUE,digits=2), formatC(A$ses_gradient_inp$cramers_v,format="f",digits=3),
         ifelse(A$ses_gradient_inp$cramers_v<0.1,"Statistically significant but a very weak effect.","")),
       x="% mothers ever inpatient for maternal care (weighted)", y=NULL, caption=CAP_COH) + th()
}

# ---- tab-i-5 (table, id ses-cs)
TAB[["ses-cs"]] <- {
# Table I.5: Caesarean SES Gradient (chi-square + Cramer V, I5) (Unit: unique mothers (cohort)).
# Reads A$ses_gradient_cs (rebuilt in R/02_rebuilt_objects.R).
gt::gt(A$ses_gradient_cs$table |> mutate(seg=en_lab(seg))) |>
  gt::cols_label(seg="Segment", n="Sample", pct_pos="% ever caesarean") |>
  gt::tab_header(title=gt::md("**Table I.5, Caesarean SES Gradient (chi-square + Cramer V, I5)** _Unit: unique mothers (cohort)_"),
    subtitle=gt::md(sprintf("_Segment x ever-caesarean: chi2=%s (df=%s), p=%s, Cramer V=%s_",
      formatC(A$ses_gradient_cs$chisq,format="f",digits=0), A$ses_gradient_cs$df,
      format(A$ses_gradient_cs$p_value,scientific=TRUE,digits=2), formatC(A$ses_gradient_cs$cramers_v,format="f",digits=3)))) |>
  gt::fmt_number(columns=n, decimals=0, use_seps=TRUE) |>
  gt::fmt_number(columns=pct_pos, decimals=1) |>
  gt::data_color(columns=pct_pos, colors=scales::col_numeric(c("#F7EEF1",ARC[["NAVY"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| the test is unweighted and the weighted shares are shown; a small Cramer's V means a weak gradient"))) |> gfmt()
}

# ---- plt-age-standardised-burden-ratio-by-s (figure, id age-std)
FIG[["age-std"]] <- {
# Figure: Age-Standardised Burden Ratio by Segment (I7, SP2020 standard) (Unit: index (cohort)).
# Reads A$age_std_seg (frozen from the published edition); writes outputs/tables/I_age_std_segment.csv.
asg <- A$age_std_seg |> filter(!is.na(std_ratio) & group!="Missing") |> mutate(group=fct_reorder(en_lab(group), std_ratio))
addXL("I_age_std_segment", A$age_std_seg |> mutate(group=en_lab(group)))
ggplot(asg, aes(std_ratio, group, fill=std_ratio>1)) + geom_col(width=.66) +
  geom_vline(xintercept=1, linetype="dashed", color=GREY) +
  geom_text(aes(label=formatC(std_ratio,format="f",digits=3), hjust=ifelse(std_ratio>1,-0.2,1.2)), size=3, color=NAVY) +
  scale_fill_manual(values=c("TRUE"=RED,"FALSE"=TEAL), name=NULL, labels=c("TRUE"="Above cohort composition","FALSE"="Below cohort composition")) +
  scale_x_continuous(expand=expansion(mult=c(.14,.16))) +
  labs(title="Age-Standardised Burden Ratio by Segment (I7, SP2020 standard) Unit: index (cohort)",
       subtitle="Ratio of each segment's age composition to the overall cohort, standardised to Indonesia's 2020 population age structure. >1 = older/heavier age composition.",
       x="Age-standardised ratio (cohort=1)", y=NULL, caption=CAP_COH) + th()
}

# ---- tab-i-6 (table, id age-std)
TAB[["age-std"]] <- {
# Table I.6: Age-Standardised Ratio by Segment (I7) (Unit: index (cohort)).
# Reads A$age_std_seg (frozen from the published edition).
gt::gt(A$age_std_seg |> filter(!is.na(std_ratio) & group!="Missing") |> mutate(group=en_lab(group)) |> select(group, crude_n, std_ratio)) |>
  gt::cols_label(group="Segment", crude_n="Mothers (weighted)", std_ratio="Age-std ratio") |>
  gt::tab_header(title=gt::md("**Table I.6, Age-Standardised Ratio by Segment (I7)** _Unit: index (cohort)_")) |>
  gt::fmt_number(columns=crude_n, decimals=0, use_seps=TRUE) |>
  gt::fmt_number(columns=std_ratio, decimals=3) |>
  gt::data_color(columns=std_ratio, colors=scales::col_numeric(c(ARC[["TEAL"]],"#f8f9fa",ARC[["RED"]]),domain=NULL)) |>
  gt::tab_source_note(gt::md(paste(CAP_COH,"| direct standardisation to the age structure of the 2020 population census; ratio relative to the composition of the cohort, not an absolute rate"))) |> gfmt()
}

# ---- tab-q-1 (table, id validator)
TAB[["validator"]] <- {
# Table Q.1: Numeric Consistency Validator (Q2) (Unit: checks).
# Reads A$validator (frozen from the published edition); writes outputs/tables/Q_validator.csv.
valdf <- A$validator |> mutate(check=en_lab(check))
addXL("Q_validator", valdf)
gt::gt(valdf |> select(check, observed, expected, status)) |>
  gt::cols_label(check="Check", observed="Observed", expected="Expected", status="Status") |>
  gt::tab_header(title=gt::md("**Table Q.1, Numeric Consistency Validator (Q2)** _Unit: checks_")) |>
  gt::tab_style(style=gt::cell_text(weight="bold"), locations=gt::cells_body(columns=status)) |>
  gt::tab_source_note(gt::md("Arithmetic checks on the summary tables")) |> gfmt()
}
