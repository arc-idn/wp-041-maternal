# Step 10. Tables and the diagram of the paper that are not companions of a figure of the earlier edition: the headline table, the hypotheses and their
# reading, the reading guide, the named gaps, the referral number by year, the map of the exhibits of the earlier edition, the code map and the
# conceptual diagram. Each table function returns a pipe table that its chunk in the text prints. Reads the number register of R/08_numbers.R,
# list A and data/exhibit_map.csv; writes outputs/tables/framework_fig1.csv and D_referral_rate_year.csv through addXL().

# the eight findings that carry the paper; reads the register N
t_headline <- function() {
  d <- data.frame(
    Finding = c("Mothers served by JKN in 2024, weighted (regular sample)", "Caesarean ratio of the deliveries paid by JKN in 2024", "Share of the served mothers aged 25 to 34 years", "Delivery episodes with four or more recorded antenatal contacts",
                "Hospital spending on maternal care in 2024, IDR billion (verified amount)", "Share of the spending on delivery claims taken by caesarean delivery", "Mothers with one or more recorded non-obstetric condition", "Hospital episodes of mothers in Maluku and Papua served in another province"),
    Value = c(N$w24$text, N$cs24$text, N$age2534$text, N$anc_k4$text, N$cost24$text, N$cs_cost_share$text, N$mm_any$text, N$out_mp$text),
    Section = c("@sec-rq1-trend", "@sec-rq1-delivery", "@sec-rq2-profile", "@sec-rq5-anc", "@sec-rq7-trend", "@sec-rq7-mode", "@sec-rq6-comorbidity", "@sec-rq3-travel"),
    check.names = FALSE)
  addXL("T00_headline", d)
  tab(d, align = c("l", "r", "l"))
}

# hypotheses and the evidence missing from claims; no data
HYP <- c("H1 Served population", "H2 Profile", "H3 Pathway", "H4 Reasons for care", "H5 Delivery and antenatal care", "H6 Complications and deaths", "H7 Spending", "H8 Inequality")
t_hypotheses <- function() tab(data.frame(
  Hypothesis = HYP,
  Expectation = c(
    "The number of mothers served and of deliveries paid by JKN rises over the decade, and the pandemic lowers use in 2020 and 2021.",
    "Served mothers concentrate at the ages of highest fertility and in the segments of workers, and mothers of the east are under-represented.",
    "Most mothers appear at one level of care only, the recorded referral from primary care rises as recording improves, referral stays inside the district, and mothers of the east cross provincial borders more often.",
    "Complications and delivery account for most hospital care, and stays are longer for severe complications.",
    "The caesarean ratio is high and rises over time and is higher in the segments and ward classes that pay more, and claims record few antenatal and postnatal contacts because midwives and primary care give the contacts without a hospital claim.",
    "Obstetric complications are recorded for a large minority of mothers and other diseases for a small minority, and deaths in hospital are rare and understate maternal mortality.",
    "Spending rises over the decade, caesarean delivery takes most of the spending on deliveries, and spending concentrates in a minority of mothers.",
    "Served rates are lower in the subsidised segments and in the provinces of the east, while differences among mothers already served are small."),
  `Evidence missing from claims` = c(
    "The number of women of reproductive age in each year, women who never seek care and women outside the scheme.",
    "Household wealth: the membership segment is the only proxy of position.",
    "Referrals that the field does not record, and the supply of hospitals by district.",
    "Gestational age, the condition of the mother at admission and the unit of care, including intensive care.",
    "The clinical indication, parity and onset of labour, and the contacts at midwives and at primary care.",
    "Deaths outside hospital and their causes, and the diagnosis fields that the scans do not read.",
    "Costs paid by families, indirect costs and the cost of antenatal care at primary care under capitation.",
    "Household wealth and need: the segment is a proxy of position, and need cannot be separated from access."),
  check.names = FALSE))

# what each class of number can bear; no data
t_reading <- function() tab(data.frame(
  `Class of number` = c("Weighted counts and rupiah totals of the regular sample", "Rates per 1,000 women of reproductive age", "Weighted figures of the maternal cohort", "Shares of sampled mothers, claims or episodes", "Claims proxies (antenatal and postnatal contacts, Robson groups, near miss)",
                        "Series of 2015 and 2016 for delivery groups and diagnoses", "Comparisons between segments", "Values from an earlier calculation of the same data"),
  `What the number can bear` = c("An order of magnitude on the scale of the sample, and the ordering of groups.", "The ordering of provinces and segments and the size of a gap.", "The composition of mothers and the comparison of groups.", "A comparison within the sample, with the sampled count beside the number.",
                                  "The direction of a difference and the ordering of groups.", "Reading from 2017 onward.", "The size of a difference between recorded groups.", "The value of the earlier calculation, labelled as such."),
  `What the number cannot bear` = c("A statement of the national level.", "An annual coverage, a prevalence, or a rate on a small denominator.", "A national volume or a trend, because the cohort is seeded on a frame year.", "A national share, because the sample draws some strata at a higher rate.",
                                    "Coverage of care, a mortality ratio or a validated classification.", "A trend across 2016 and 2017.", "A statement of cause, or of access separated from need.", "A new computation or a check against the rows."),
  check.names = FALSE))

# the eight hypotheses read against the evidence; reads the register N
t_hyp_reading <- function() tab(data.frame(
  Hypothesis = HYP,
  Evidence = c(
    paste0("The weighted mothers served rose ", N$w_fold$text, "-fold from 2015 to 2024 and fell by ", N$pand_drop$text, " from 2019 to 2021, and the deliveries paid by JKN rose ", N$deliv_fold$text, "-fold from 2017 to 2024."),
    paste0("Mothers aged 25 to 34 years are ", N$age2534$text, " of the cohort against ", N$age2534_wra$text, " of women of reproductive age, the wage-earner and self-paying segments are over-represented, and Maluku and Papua hold ", N$mp_c$text, " of the cohort against ", N$mp_w$text, " of the women."),
    paste0(N$cov_one$text, " of the mothers appear at one level only, the recorded referral number rose from ", N$refyr16$text, " of the hospital claims in 2016 to ", N$refyr24$text, " in 2024, ", N$refgeo_same$text, " of referrals stay in the district, and ", N$out_mp$text, " of the episodes of Maluku and Papua are served in another province against ", N$out_java$text, " in Java."),
    paste0("Other pregnancy complications and delivery are ", N$st_two$text, " of the mothers, and the mean stay is ", N$los_hi$text, " days for sepsis and ", N$los_ecl$text, " days for eclampsia, against ", N$los_obstr$text, " days for obstructed labour."),
    paste0("The caesarean ratio rose from ", N$cs17$text, " to ", N$cs24$text, ", is ", N$cs_nonpbi$text, " in the non-PBI segments against ", N$cs_pbi$text, " in the PBI segments and ", N$cs_k1$text, " in ward class I against ", N$cs_k2$text, " in classes II and III, and ", N$anc_k4$text, " of the episodes carry four or more antenatal contacts."),
    paste0("Obstructed labour is recorded for ", N$morb_obstr$text, " of the mothers, a non-obstetric condition for ", N$mm_any$text, ", and the claims record ", N$death_n$text, " deaths in hospital, a proxy of ", N$death_ratio$text, " per 100,000 deliveries."),
    paste0("Spending rose from IDR ", N$cost15$text, " billion to IDR ", N$cost24$text, " billion, caesarean delivery takes ", N$cs_cost_share$text, " of the spending on delivery claims, and the costliest 10% of mothers absorb ", N$par10$text, "."),
    paste0("The served rate is ", N$seg_apbd$text, " per 1,000 women in PBI APBD against ", N$seg_pbpu$text, " in PBPU, the rate of Papua is ", N$sr_papua$text, " against ", N$sr_aceh$text, " in Aceh, and the concentration indices lie between ", N$ci_inp$text, " and ", N$ci_vis$text, ".")),
  Reading = c("Agrees; growth of membership and growth in the share of mothers who use care are not separated.", "Agrees; the segment is a proxy of position.", "Agrees; the two measures of referral from primary care differ.",
              "Agrees in part; stays are longest for sepsis and eclampsia, and obstructed labour has a shorter stay than delivery.", "Agrees; the claims cannot separate clinical need from practice, and the antenatal contacts are a lower bound.",
              "Agrees; the deaths are an undercount.", "Agrees; spending is projected from the sample at nominal prices.", "Agrees; need cannot be separated from access."),
  check.names = FALSE))

# the eight named gaps; no data
t_gaps <- function() tab(data.frame(
  Gap = c("Women of reproductive age in each year", "Care at midwives and Puskesmas", "Clinical detail of delivery", "Deaths outside hospital", "Referral link for admissions and before 2018", "Household wealth", "Supply by district", "Source rows of five tables kept from an earlier calculation"),
  `What is missing` = c("The weighted women aged 15 to 49 years by province, segment and age for each year, with a verified source.", "Records of antenatal care, normal delivery and postnatal care outside the hospital claims.", "Parity, onset of labour, gestational age and the indication for caesarean delivery.",
                        "Maternal deaths at home and in transit, with their causes.", "A complete referral record for admissions, and the field before 2018.", "Household wealth, to replace the membership segment as the proxy of position.",
                        "Obstetricians, midwives, beds and hospitals that can manage obstetric emergencies, by district.", "The source rows and the earlier calculation of five tables: residence against the district of the hospital, hospital care in another province, spending per year, the age-standardised ratios and the validator."),
  `What it would allow` = c("Annual served rates and a comparison with the membership.", "Coverage of antenatal and postnatal care and of normal delivery.", "A validated Robson classification and a reading of the indication.", "A maternal mortality ratio.", "A reading of tiered referral for admissions and a series before 2018.",
                            "Equity measures that do not rest on a segment.", "A reading of the served rate and of travel against supply.", "A recomputation and a check of the five tables."),
  check.names = FALSE))

# the share of hospital claims of the cohort with a recorded primary-care referral number, by year; reads A$referral_rate_year
t_referral_year <- function() {
  d <- A$referral_rate_year; names(d) <- c("Year", "Hospital claims with a referral number from primary care (%)")
  addXL("D_referral_rate_year", d)
  tab(d, align = c("l", "r"))
}

# the values that change in this edition: the means of visits per mother, as printed in edition 4 and as computed from the patient table; reads A
t_changes <- function() {
  isl <- A$equity_island; seg <- A$equity_segment
  old_isl <- c(Jawa = 3, Sumatera = 3, Sulawesi = 2, Kalimantan = 3, `Bali-Nusra` = 3, `Maluku-Papua` = 2)
  old_seg <- c(`Non-PBI` = 3, `PBI (Disubsidi)` = 2)
  d <- data.frame(Exhibit = c(rep("Mean visits per mother by island (Table of use of care and caesarean delivery by island)", nrow(isl)), rep("Mean visits per mother by segment (companion file)", nrow(seg))),
                  Row = c(isl$island, ifelse(seg$pbi == "PBI (Disubsidi)", "PBI (subsidised)", seg$pbi)),
                  `Edition 4` = c(old_isl[isl$island], old_seg[seg$pbi]), `Edition 5` = c(isl$mean_visits, seg$mean_visits), check.names = FALSE)
  addXL("T01_changed_values", d)
  tab(d, align = c("l", "l", "r", "r"))
}

# the map of the exhibits of the earlier edition; reads data/exhibit_map.csv
t_exhibit_map <- function() tab(read.csv("data/exhibit_map.csv", check.names = FALSE, stringsAsFactors = FALSE))

# the code map of the analysis folder; no data
t_code_map <- function() tab(data.frame(
  File = c("report_maternal_jkn_EN.qmd, sections/p01 to p11", "R/04_setup.R", "R/00_extract.R", "R/01_bundle.R", "R/02_rebuilt_objects.R, R/arc_equity.R", "R/g_scan.R, R/03_recount_g2_g3.R", "R/05_load.R", "R/06_house.R", "R/07_text_helpers.R, R/08_numbers.R", "R/09_exhibits.R", "R/10_tables.R", "R/11_workbook.R, R/12_revisions.R",
           "R/sql_engine/engine_maternal_jkn.R", "R/arc_style.R, R/arc_report_quarto.css, R/_arc/arc-report.scss, R/mobile_toc.html, R/apa.csl", "_quarto.yml, R/inline_css.R", "references.bib", "maternal_jkn_aggregates.rds, data/frozen/, data/exhibit_map.csv"),
  `What it does` = c("The paper: runs the steps below in order, draws its exhibits and writes its text", "Checks the packages, sets the options and the ARC style",
                     "Database step, run once by an authorised person: reads the hospital claim rows of the mothers of the cohort, raw rows only",
                     "Reads the aggregate bundle, turns 64-bit counts into ordinary numbers and the engine labels into English", "The tables that the bundle on disk lacks: six rebuilt from the bundle and five taken from the printed tables of the earlier edition (two more until the recount of R/03_recount_g2_g3.R)",
                     "The scan rule of the table of non-obstetric conditions and the recount of the number of conditions and of the pairs from the claim rows", "Reads the bundle, the rebuilt objects and the recount in order",
                     "Chart colours (MNC maroon), chart theme, number formats and the helper that writes the numbers behind every exhibit", "Number register of the text, with the figures of the literature and their sources", "Every figure of the paper and every table of the earlier edition",
                     "The tables and the conceptual diagram that are not exhibits of the earlier edition", "Companion workbook of every exhibit; the rows of the revision history", "Database engine that wrote the aggregate tables (kept for the record; not run by the paper)",
                     "Page style, contents panel, phone layout and reference style", "Quarto project: options of the page, and the step that inlines the theme stylesheets after rendering", "The sources cited in the text",
                     "The aggregate bundle, the printed tables of the earlier edition and the map of the exhibits"),
  Reads = c("The files below", "Nothing", "The database (read only)", "maternal_jkn_aggregates.rds", "List A, data/frozen/", "List A, data/hospital_claims.rds", "The three scripts above", "R/arc_style.R", "List A, the number register", "List A, the number register", "The number register, list A, data/exhibit_map.csv",
            "The record of exhibits, list A", "The database (read only)", "Nothing", "Nothing", "Nothing", "Nothing"),
  Writes = c("report_maternal_jkn_EN.html", "outputs/ (empty folders)", "data/hospital_claims.rds", "Nothing", "Nothing", "outputs/tables/\\*.csv through the helper", "Nothing", "outputs/tables/\\*.csv (through the helper)", "outputs/\\_numbers.csv (at the end of the render)", "outputs/tables/\\*.csv",
             "outputs/tables/\\*.csv", "outputs/tables\\_maternal\\_jkn.xlsx", "maternal\\_jkn\\_aggregates.rds", "Nothing", "The inlined html", "Nothing", "Nothing"),
  check.names = FALSE))

# The pathway of a mother in JKN and what claims record at each step (conceptual framework); reads nothing; writes outputs/tables/framework_fig1.csv.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Pregnancy in the community", "Antenatal contact at primary care (FKTP)", "Referral to a hospital (FKRTL)", "Delivery and hospital care (INA-CBG package)", "Outcome, payment and postnatal contact")
  seen <- c("Not recorded: only the mother who reaches a covered service appears", "Diagnosis and contact at primary care; capitation, so no fee per contact",
            "Referral number, type of the referring facility and district of referral", "Diagnoses, level of care, stay, severity, mode of delivery and INA-CBG package", "Length of stay, discharge status, verified amount and postnatal contact")
  hyp  <- c("H1, H2, H8", "H3, H5", "H3", "H4, H5, H6", "H6, H7")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: women who do not seek care, antenatal and postnatal care and normal deliveries without a claim, home births, deaths outside hospital, parity, onset of labour and gestational age, household wealth, care paid out of pocket")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}
