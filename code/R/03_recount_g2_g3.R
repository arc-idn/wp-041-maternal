## ==========================================================================
## MNC-A-01  Tables G.2 and G.3 (and Figure G.4) counted from the raw hospital rows.
##
## Reads : A and pt (R/01_bundle.R), the two frozen objects A$multimorbidity and A$cooccur (R/02_rebuilt_objects.R),
##         data/hospital_claims.rds (made by R/00_extract.R; absent until the extract has been run)
## Makes : when the file exists: A$multimorbidity (Table G.2) and A$cooccur (Figure G.4, Table G.3) recounted from the rows,
##         A$g23_changes (every cell that differs from the published tables, old and new), A$g23_nullrule (what the NULL
##         behaviour of a SQL sum would have filed under "3+"), A$g23_revision (the edition-4 line of the revision history).
##         when the file is absent: nothing changes, the published tables stay, A$g23_recounted is FALSE.
##
## The rule (a missing diagnosis field is "no diagnosis here"): a mother has a condition when any hospital claim of hers has the
## condition code in FKL15A (first three characters) or in SDX (the published scan rule of Table G.1, R/g_scan.R). Every flag is
## TRUE or FALSE, so a mother whose claims leave the fields empty counts as having no condition and cannot be filed under "3+".
## The lost code of Tables G.2 and G.3 may have summed flags in SQL, where an empty field gives NULL and a NULL sum fell into the
## ELSE branch "3+". The recount shows both readings on the same rows (A$g23_nullrule) and says which one the published table equals.
## ==========================================================================
source("R/g_scan.R")
EDITION4_DATE <- "8 November 2026"     # date written in the edition-4 line of the revision history (set it to the day of the deposit)
A$ed3_multimorbidity <- A$multimorbidity
A$ed3_cooccur <- A$cooccur
A$g23_recounted <- FALSE
A$g23_changes <- NULL
A$g23_revision <- NULL
claims_file <- file.path("data", "hospital_claims.rds")
if (file.exists(claims_file)) {
  cl <- readRDS(claims_file)
  cl$PSTV01 <- as.character(cl$PSTV01)
  ex <- g_expected(A)
  fl <- g_check_g1(cl, ex)                       # stops unless the mothers and the Table G.1 counts come back exactly
  fl <- fl[names(ex$w), , drop = FALSE]          # one row per mother, in the order of the patient table
  w <- unname(ex$w)
  W <- sum(w)

  # ---- Table G.2: number of non-obstetric comorbidities per mother (all seven conditions of Table G.1) -----------------
  n_cond <- rowSums(fl)
  g2_bin <- ifelse(n_cond >= 3, "3+", as.character(n_cond))
  new2 <- do.call(rbind, lapply(c("0", "1", "2", "3+"), function(k) {
    s <- g2_bin == k
    data.frame(cc = k, raw = sum(s), wt = g_rnd(sum(w[s])), pct = g_rnd(100 * sum(w[s]) / W, 1), stringsAsFactors = FALSE)
  }))
  stopifnot(sum(new2$raw) == ex$mothers)

  # ---- Figure G.4 and Table G.3: co-occurrence of the six conditions, weighted --------------------------------------------
  lab6 <- G_COND$label[match(G_SIX, G_COND$key)]
  old3 <- A$cooccur
  new3 <- old3[, c("row", "col")]
  cell <- function(r, cl_) {
    i <- G_COND$key[match(r, G_COND$label)]; j <- G_COND$key[match(cl_, G_COND$label)]
    s <- fl[, i] & fl[, j]
    c(both_pct = g_rnd(100 * sum(w[s]) / W, 1), n_both = g_rnd(sum(w[s])))
  }
  v <- mapply(cell, as.character(new3$row), as.character(new3$col))
  new3$both_pct <- v["both_pct", ]
  new3$n_both <- v["n_both", ]
  stopifnot(setequal(unique(as.character(old3$row)), lab6), nrow(new3) == 36L)

  # ---- What the NULL behaviour of a SQL sum would have filed under "3+" (diagnostic, same rows) -------------------------
  cc3 <- g_code3(cl$FKL15A); sx <- g_up(cl$SDX)
  term <- sapply(seq_len(nrow(G_COND)), function(i) {
    a <- g_or3(g_rxm(G_COND$rx_c[i], cc3), g_rxm(G_COND$rx_sx[i], sx))
    any_true <- tapply(a %in% TRUE, cl$PSTV01, any)
    any_known <- tapply(!is.na(a), cl$PSTV01, any)
    ifelse(any_true, 1L, ifelse(any_known, 0L, NA_integer_))
  })
  term <- term[names(ex$w), , drop = FALSE]
  s_null <- rowSums(term)                                    # NA when any condition is unknown for the mother
  bin_null <- ifelse(is.na(s_null) | s_null >= 3, "3+", as.character(s_null))
  nullrule <- data.frame(cc = c("0", "1", "2", "3+"), raw = vapply(c("0", "1", "2", "3+"), function(k) sum(bin_null == k), numeric(1)),
                         stringsAsFactors = FALSE)
  has_field <- tapply(!is.na(cc3) | !is.na(sx), cl$PSTV01, any)[names(ex$w)]
  pub2 <- A$ed3_multimorbidity
  A$g23_nullrule <- list(
    table = nullrule,
    mothers_unknown_condition = sum(is.na(s_null)),           # filed under 3+ by the NULL rule
    mothers_without_any_diagnosis_field = sum(!has_field),     # no FKL15A and no SDX on any hospital claim
    published_equals_corrected = isTRUE(all(new2$raw == pub2$raw[match(new2$cc, pub2$cc)])),
    published_equals_nullrule = isTRUE(all(nullrule$raw == pub2$raw[match(nullrule$cc, pub2$cc)])),
    conditions_excess_in_3plus = sum(n_cond[n_cond >= 3] - 3)  # 118 when Table G.2 is unchanged (60,333 recorded - 60,215)
  )

  # ---- Every cell that differs from the published tables (old, new) ------------------------------------------------------
  chg <- list()
  # old and new are kept as text exactly as the revision history prints them: counts with thousands separators, shares with one decimal
  fm <- function(v) vapply(v, function(x) if (is.na(x)) "not shown" else formatC(x, format = "f", digits = if (abs(x) < 100 && x != round(x)) 1 else 0, big.mark = ","), "")
  col_name <- c(raw = "mothers (sample)", wt = "mothers (weighted)", pct = "% of mothers", both_pct = "% of mothers with both", n_both = "mothers (weighted)")
  add <- function(exhibit, row, column, old, new) {
    column <- col_name[[column]]
    d <- !(is.na(old) & is.na(new)) & (is.na(old) | is.na(new) | abs(as.numeric(old) - as.numeric(new)) > 1e-9)
    if (any(d)) chg[[length(chg) + 1L]] <<- data.frame(exhibit = exhibit, row = row[d], column = column, old = fm(as.numeric(old[d])),
                                                         new = fm(as.numeric(new[d])), stringsAsFactors = FALSE)
  }
  for (col in c("raw", "wt", "pct")) add("Table G.2", paste("comorbidity count", new2$cc), col, pub2[[col]][match(new2$cc, pub2$cc)], new2[[col]])
  key <- function(d) paste(d$row, d$col, sep = " / ")
  o3 <- old3[match(key(new3), key(old3)), ]
  add("Figure G.4", key(new3), "both_pct", o3$both_pct, new3$both_pct)
  has_n <- !is.na(o3$n_both)                                       # the published object holds n_both for 10 cells only
  add("Figure G.4", key(new3)[has_n], "n_both", o3$n_both[has_n], new3$n_both[has_n])
  # Table G.3 shows the ten largest pairs of the matrix: compare what is shown, position by position
  top10 <- function(d) { d <- d[as.character(d$row) != as.character(d$col), ]; d <- d[order(-d$both_pct), ]; head(d, 10) }
  t_old <- top10(old3); t_new <- top10(new3)
  for (col in c("row", "col")) {
    d <- as.character(t_old[[col]]) != as.character(t_new[[col]])
    if (any(d)) chg[[length(chg) + 1L]] <- data.frame(exhibit = "Table G.3", row = paste("rank", which(d)),
                                                       column = c(row = "condition A", col = "condition B")[[col]],
                                                       old = as.character(t_old[[col]])[d], new = as.character(t_new[[col]])[d], stringsAsFactors = FALSE)
  }
  add("Table G.3", paste("rank", seq_len(nrow(t_new))), "both_pct", t_old$both_pct, t_new$both_pct)
  add("Table G.3", paste("rank", seq_len(nrow(t_new))), "n_both", t_old$n_both, t_new$n_both)
  A$g23_changes <- if (length(chg)) do.call(rbind, chg) else data.frame(exhibit = character(), row = character(), column = character(),
                                                                          old = character(), new = character())

  # ---- Install the recounted objects and write the edition-4 line of the revision history ---------------------------------
  A$multimorbidity <- new2
  A$cooccur <- new3
  A$g23_recounted <- TRUE
  A$g23_revision <- if (nrow(A$g23_changes) == 0) {
    paste0("Tables G.2 and G.3 and Figure G.4 were counted again from the hospital claim rows of the ", format(ex$mothers, big.mark = ","),
           " mothers of the cohort, a missing diagnosis field counting as no diagnosis. Every cell equals edition 3: no count, share or pair changes. ",
           "The code that makes the two tables is now in the folder (R/00_extract.R, R/03_recount_g2_g3.R).")
  } else {
    paste0("Tables G.2 and G.3 and Figure G.4 were counted again from the hospital claim rows of the ", format(ex$mothers, big.mark = ","),
           " mothers of the cohort, a missing diagnosis field counting as no diagnosis. ", nrow(A$g23_changes),
           " cells change (old and new values are listed below this table); no other table changes. ",
           "The code that makes the two tables is now in the folder (R/00_extract.R, R/03_recount_g2_g3.R).")
  }
  message("G.2/G.3 recounted from ", nrow(cl), " hospital rows: ", nrow(A$g23_changes), " cells differ from the published tables; ",
          "published G.2 equals the corrected rule: ", A$g23_nullrule$published_equals_corrected,
          "; equals the NULL rule: ", A$g23_nullrule$published_equals_nullrule)
}
