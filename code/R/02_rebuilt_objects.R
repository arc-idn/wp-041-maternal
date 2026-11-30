## ==========================================================================
## MNC-A-01  Objects the 3 July 2026 edition printed that the bundle on disk (22 June 2026, 68 objects) does not hold.
##
## The published edition was rendered from a later bundle that was not kept: 13 of its objects are missing, and with them
## the engine code that made them. This script makes them again so that the report prints every exhibit of the published
## edition. Six of them are rebuilt from the bundle and checked against the published table (the service deserts, the two
## gradients by segment and the three concentration indices); two are counted again from the raw hospital rows in
## R/03_recount_g2_g3.R; the other five cannot be rebuilt without database rows or code and are frozen from the published
## exhibits (the table as printed, or the labels of the published figure). Frozen values are the published values, not new estimates.
##
## Reads : A and pt (R/01_bundle.R, labels in English), data/frozen/published_2026-07-03/*.csv
## Makes : corrected                A$equity_island$mean_visits, A$equity_segment$mean_visits, A$visit_rate (means of 64-bit counts)
##         rebuilt from the bundle  A$service_deserts, A$ses_gradient_inp, A$ses_gradient_cs, A$ci_visits, A$ci_inp, A$ci_cs
##         frozen (published)       A$geo_resfac, A$geo_outdistrict, A$multimorbidity and A$cooccur (until the recount of R/03_recount_g2_g3.R),
##                                  A$cost_year_reg, A$age_std_seg, A$validator
## ==========================================================================
PUB <- file.path("data", "frozen", "published_2026-07-03")
rd <- function(f) read.csv(file.path(PUB, f), check.names = FALSE, stringsAsFactors = FALSE)
same <- function(x, y, tol = 0) stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = tol, check.attributes = FALSE)))

## ---- rebuilt from the bundle ------------------------------------------------------------------------------------------
## Service deserts: mothers served per 1,000 women of reproductive age in each province, ratio to the highest province,
## bottom quartile flagged. Both counts are in A$reg_served_prov (reguler).
sd <- A$reg_served_prov[!grepl("diketahui|unknown", A$reg_served_prov$prov_name, ignore.case = TRUE), ]
sd$served_wt <- sd$wt; sd$member_wt <- sd$wra_wt
sd$per_1000 <- sd$served_wt / sd$member_wt * 1000
sd$ratio_vs_best <- max(sd$per_1000) / sd$per_1000
sd$desert <- sd$per_1000 <= quantile(sd$per_1000, 0.25)
A$service_deserts <- sd[, c("prov_name", "island", "served_wt", "member_wt", "per_1000", "ratio_vs_best", "desert")]
chk <- A$service_deserts[A$service_deserts$per_1000 > 0, ]; chk <- chk[order(chk$per_1000), ][1:12, ]   # check: the 12 rows of published Table E.2
pubE2 <- rd("E3_service_deserts_published.csv")
stopifnot(identical(as.character(chk$prov_name), pubE2$prov_name))
same(chk$served_wt, pubE2$served_wt); same(chk$member_wt, pubE2$member_wt)
same(round(chk$per_1000, 1), pubE2$per_1000); same(round(chk$ratio_vs_best, 1), pubE2$ratio_vs_best)

## Socioeconomic gradient: share of mothers ever inpatient / ever caesarean by JKN segment (weighted), with the unweighted
## chi-square of segment x outcome and Cramer's V. "Missing" is not a segment.
seg5 <- c("Bukan Pekerja", "PBI APBD", "PBI APBN", "PBPU (Mandiri)", "PPU")      # canonical segment labels, engine spelling
p5 <- pt[pt$seg_lab %in% seg5, ]
ses_gradient <- function(flag) {
  tab <- table(factor(p5$seg_lab, levels = seg5), p5[[flag]])
  ct <- suppressWarnings(chisq.test(tab, correct = FALSE))
  tb <- do.call(rbind, lapply(seg5, function(s) { d <- p5[p5$seg_lab == s, ]
    data.frame(seg = s, n = nrow(d), pct_pos = round(100 * sum(d$w * d[[flag]]) / sum(d$w), 1)) }))
  list(table = tb, chisq = as.numeric(ct$statistic), df = as.numeric(ct$parameter), p_value = ct$p.value,
       cramers_v = sqrt(as.numeric(ct$statistic) / sum(tab)))
}
A$ses_gradient_inp <- ses_gradient("any_inp")
A$ses_gradient_cs  <- ses_gradient("ever_csection")
pubI5 <- rd("I5_ses_gradient_cs_published.csv")                 # check: published Table I.5 (labels there are already in English)
same(A$ses_gradient_cs$table$n, pubI5$n); same(A$ses_gradient_cs$table$pct_pos, pubI5$pct_pos)
same(round(A$ses_gradient_cs$chisq), 4255); same(round(A$ses_gradient_cs$cramers_v, 3), 0.104)   # as printed in the published subtitle
same(round(A$ses_gradient_inp$chisq), 1588); same(round(A$ses_gradient_inp$cramers_v, 3), 0.064)

## ---- frozen from the published exhibits -------------------------------------------------------------------------------
g <- rd("E2_geo_resfac.csv")                                    # Figure E2: where mothers are served relative to their district of residence
A$geo_resfac <- list(pct_same_kab = g$pct_same_kab, pct_cross_kab = g$pct_cross_kab, pct_cross_prov = g$pct_cross_prov)
A$geo_outdistrict <- rd("E1_geo_outdistrict.csv")               # Table E.1: cross-province service by island of residence
A$multimorbidity <- rd("G2_multimorbidity.csv")                 # Table G.2: comorbidity count per mother
A$cooccur <- rd("G4_cooccur.csv")                               # Figure G4 / Table G.3: co-occurrence of the six comorbid conditions
cy <- rd("H0_cost_year_reguler_figure.csv")                     # Figure H: FKRTL spending per year, reguler (read from the published figure to the nearest billion; 2024 as printed in the text)
A$cost_year_reg <- cy
same(cy$cost_bil_proj[cy$yr == 2024], A$exec_2024$cost_bil)    # the 2024 projection equals the executive-summary figure in the bundle
## Concentration indices (Table I.4): rebuilt from the patient table with the locked Kakwani method (R/arc_equity.R). Mothers are ranked by membership
## segment (PBI APBN, PBI APBD, PBPU, PPU, non-worker), the weighted mothers of the segment are the population weight, and the outcome is the weighted
## mean of the visits, of ever being admitted and of ever delivering by caesarean. The three values equal the printed values (checked below).
source("R/arc_equity.R")
seg_ci <- function(x) { d <- pt[pt$seg %in% 1:5, ]
  g <- do.call(rbind, lapply(1:5, function(s) { y <- d[d$seg == s, ]
    data.frame(segmen = c("Bukan Pekerja", "PBI APBN", "PBI APBD", "PBPU (Mandiri)", "PPU")[s], pop = sum(y$w), rate = weighted.mean(y[[x]], y$w)) }))
  s <- .arc_seg_norm(g$segmen); o <- order(match(s, ARC_SEG_RANK)); w <- g$pop[o] / sum(g$pop); R <- cumsum(w) - w / 2; mu <- sum(w * g$rate[o])
  list(CI = round(2 / mu * sum(w * g$rate[o] * R) - 1, 3)) }      # the helper arc_ci() refuses a mean above 1, so the visits are computed here with the same formula
A$ci_visits <- seg_ci("visits_total"); A$ci_inp <- seg_ci("any_inp"); A$ci_cs <- seg_ci("ever_csection")
ci <- rd("I4_ci_published.csv")                                 # Table I.4: concentration indices as printed (three decimals)
same(c(A$ci_visits$CI, A$ci_inp$CI, A$ci_cs$CI), ci$CI)
A$age_std_seg <- rd("I6_age_std_seg.csv")                       # Table I.6: age-standardised ratio by segment (SP2020 age weights are not in the folder)

## ---- correction of the means of visits per mother (orchestrator decision 1 of 8 November 2026) ----------------------------------
## The engine averaged 64-bit counts (visits per mother), and an average of 64-bit integers is truncated to a whole number, so the bundle holds
## mean visits of 3 and 2 where the means are 3.8 and 2.9. The means are computed again from the patient table (unweighted, one decimal, as the engine
## intended). Only the columns mean_visits of A$equity_island and A$equity_segment (shown in the paper) and of A$visit_rate (not shown) change.
mean_by <- function(key, x) tapply(x, key, mean)
ei <- mean_by(pt$island, pt$visits_total); A$equity_island$mean_visits <- round(as.numeric(ei[A$equity_island$island]), 1)
es <- mean_by(pt$pbi, pt$visits_total);    A$equity_segment$mean_visits <- round(as.numeric(es[A$equity_segment$pbi]), 1)
vr <- A$visit_rate; gk <- as.character(pt$grp); gv <- as.character(vr$grp)
A$visit_rate$mean_rjtl  <- round(as.numeric(tapply(pt$n_rjtl, gk, mean)[gv]), 1)
A$visit_rate$mean_ritl  <- round(as.numeric(tapply(pt$n_ritl, gk, mean)[gv]), 2)
A$visit_rate$mean_total <- round(as.numeric(tapply(pt$visits_total, gk, mean)[gv]), 1)

## Numerical consistency validator: the seven published checks, frozen, plus the comorbidity-denominator check added in edition 3.
v <- rd("Q1_validator_published.csv")
## Check added in edition 3: the "% of cohort" shares of Tables F.6 and G.1 are counts of mothers over the analytic cohort,
## and the hospital claims scanned for them belong to the same mothers (cohort_flow$mat_pts = cohort_flow$analytic_cohort).
den_ok <- all(abs(A$comorbid$pct - round(100 * A$comorbid$n_pts / A$n_mat_pts, 1)) < 0.05) &&
          all(abs(A$morbidity$pct - round(100 * A$morbidity$n_pts / A$n_mat_pts, 1)) < 0.05) &&
          A$n_mat_pts == A$cohort_flow$analytic_cohort
v <- rbind(v, data.frame(check = "Shares in Tables F.6 and G.1: denominator == mothers with a maternal hospital claim (the mothers whose claims are scanned)",
                         observed = format(A$n_mat_pts), expected = format(A$cohort_flow$analytic_cohort),
                         status = ifelse(den_ok, "OK", "FLAG"), stringsAsFactors = FALSE))
A$validator <- v
