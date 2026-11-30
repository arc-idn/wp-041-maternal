## ==========================================================================
## MNC-A-01  Pillar G scan rule and the checks on the raw hospital rows (shared by R/00_extract.R and R/03_recount_g2_g3.R).
##
## What it holds: the seven comorbid conditions of Table G.1 with the regular expressions the SQL engine used
## (R/sql_engine/engine_maternal_jkn.R, "Pillar G"), the maternal case rule of the engine (the rows that define the 390,307
## mothers), and the stop-checks that tie the raw rows back to the bundle. No file is read or written here.
##
## The published scan rule (Table G.1): for every hospital (FKRTL) claim of a mother of the cohort, 2015-2024,
##   c  = first three characters of FKL15A (admission diagnosis), upper case, leading spaces removed
##   sx = SDX (secondary diagnoses, free text with several codes), upper case
##   a mother has the condition when ANY claim has  c ~ '^<code>'  OR  sx ~ '(^|[^A-Z])<code>'.
## A claim with an empty FKL15A and an empty SDX holds no diagnosis for that mother: it counts as "no condition here"
## (FALSE), never as an unknown that could change the number of conditions.
## ==========================================================================

# The seven conditions of Table G.1 (key, English label as printed, regular expression on the 3-character FKL15A code,
# regular expression on the SDX text) and the label the SQL engine gave each one in the bundle (A$comorbid$komorbid).
G_COND <- data.frame(
  key = c("dm", "ht", "anemia", "tb", "hiv", "gu", "mental"),
  label = c("Diabetes", "Chronic hypertension", "Anaemia", "Tuberculosis", "HIV", "Genitourinary", "Mental disorder"),
  rx_c = c("^E1[0-4]", "^I1[0-5]", "^D5", "^A1[5-9]", "^B2[0-4]", "^N", "^F"),
  rx_sx = c("(^|[^A-Z])E1[0-4]", "(^|[^A-Z])I1[0-5]", "(^|[^A-Z])D5", "(^|[^A-Z])A1[5-9]", "(^|[^A-Z])B2[0-4]",
            "(^|[^A-Z])N[0-9]", "(^|[^A-Z])F[0-9]"),
  bundle_label = c("Diabetes (E10-14)", "Hipertensi kronik (I10-15)", "Anemia (D50-D59)", "Tuberkulosis (A15-19)",
                   "HIV (B20-24)", "Genitourinari (N)", "Gangguan jiwa (F)"),
  label_en = c("Diabetes (E10-14)", "Chronic hypertension (I10-15)", "Anaemia (D50-D59)", "Tuberculosis (A15-19)",
               "HIV (B20-24)", "Genitourinary (N)", "Mental disorder (F)"),
  stringsAsFactors = FALSE
)
# The six conditions of the co-occurrence matrix (Figure G.4, Table G.3): the seven without HIV, in the order of the published object.
G_SIX <- c("ht", "dm", "anemia", "gu", "tb", "mental")

# SQL upper(left(trim(x), 3)) and upper(x); an empty value stays NA so that a missing field is never matched.
g_code3 <- function(x) { x <- toupper(sub("^ +", "", as.character(x))); substr(x, 1, 3) }
g_up <- function(x) toupper(as.character(x))
# SQL three-valued logic helpers (used only for the diagnostic that reproduces the NULL behaviour of the old SQL).
g_rxm <- function(rx, x) { r <- grepl(rx, x, perl = TRUE); r[is.na(x)] <- NA; r }
g_or3 <- function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE))
# SQL round() on numeric rounds halves away from zero; R round() rounds halves to even.
g_rnd <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5 + 1e-7) / 10^d

# One logical per claim row and condition, a missing field counting as FALSE.
g_row_flags <- function(cl) {
  cc <- g_code3(cl$FKL15A)
  sx <- g_up(cl$SDX)
  m <- vapply(seq_len(nrow(G_COND)), function(i) {
    (!is.na(cc) & grepl(G_COND$rx_c[i], cc, perl = TRUE)) | (!is.na(sx) & grepl(G_COND$rx_sx[i], sx, perl = TRUE))
  }, logical(length(cc)))
  m <- matrix(m, ncol = nrow(G_COND), dimnames = list(NULL, G_COND$key))
  m
}
# One row per mother: TRUE when any claim of the mother has the condition.
g_mother_flags <- function(cl) {
  rowsum(g_row_flags(cl) * 1L, as.character(cl$PSTV01), reorder = TRUE) > 0
}

# The maternal case rule of the engine (MAT_FKRTL): an O-code (or pregnancy-supervision Z32-Z37, Z39, Z3A) in FKL15A, FKL16,
# FKL17A or FKL18, OR an O-code in SDX, OR a delivery INA-CBG (O-6-1x, O-7-1x) in FKL19, OR an obstetric clinic (FKL11 = 6).
g_case_rule <- function(cl) {
  mz <- function(x) { c3 <- g_code3(x); !is.na(c3) & (grepl("^O[0-9]", c3) | grepl("^Z3[2-79]", c3) | c3 == "Z3A") }
  sdx_o <- !is.na(cl$SDX) & grepl("(^|[^A-Z])O[0-9]", g_up(cl$SDX), perl = TRUE)
  cbg <- toupper(sub("^ +| +$", "", as.character(cl$FKL19)))
  deliv <- !is.na(cbg) & grepl("^O-[67]-1", cbg)
  poli <- cl$FKL11 %in% 6
  mz(cl$FKL15A) | mz(cl$FKL16) | mz(cl$FKL17A) | mz(cl$FKL18) | sdx_o | deliv | poli
}

# Expected counts from the bundle (A from R/01_bundle.R, or the raw bundle read with bit64 loaded).
g_expected <- function(A) {
  n <- setNames(as.numeric(A$comorbid$n_pts), as.character(A$comorbid$komorbid))
  g1 <- vapply(seq_len(nrow(G_COND)), function(i) {
    hit <- n[unique(c(G_COND$bundle_label[i], G_COND$label_en[i]))]
    hit <- hit[!is.na(hit)]
    if (length(hit) != 1) stop("Table G.1 of the bundle has no single row for ", G_COND$label[i], " (labels in A$comorbid: ", toString(names(n)), ").")
    unname(hit)
  }, numeric(1))
  list(
    mothers = nrow(A$pt), mh_rows = as.numeric(A$meta$mh_rows),
    g1 = setNames(g1, G_COND$key),
    w = setNames(as.numeric(A$pt$w), as.character(A$pt$pid)),
    n_inp = setNames(as.numeric(A$pt$n_ritl), as.character(A$pt$pid))
  )
}

# Stop-check 1 (every use of the rows): the mothers and the Table G.1 counts must come back exactly from the raw rows.
g_check_g1 <- function(cl, ex) {
  pids <- unique(as.character(cl$PSTV01))
  if (length(pids) != ex$mothers) stop("Mothers in the hospital rows: ", length(pids), ", expected ", ex$mothers, " (Table G.1 cohort).")
  if (!all(pids %in% names(ex$w))) stop("The hospital rows hold mothers that are not in the bundle's patient table.")
  fl <- g_mother_flags(cl)
  got <- colSums(fl)[G_COND$key]
  bad <- !is.na(ex$g1) & got != ex$g1
  if (any(bad)) {
    stop("Table G.1 counts from the raw hospital rows differ from the bundle: ",
         paste0(G_COND$label[bad], " ", got[bad], " read, ", ex$g1[bad], " expected", collapse = "; "))
  }
  invisible(fl)
}

# Stop-check 2 (extract only): the rows that pass the engine's case rule must be the engine's universe, mother by mother.
g_check_universe <- function(cl, ex) {
  keep <- g_case_rule(cl)
  mh <- cl[keep, ]
  if (nrow(mh) != ex$mh_rows) stop("Hospital rows that pass the maternal case rule: ", nrow(mh), ", the bundle counts ", ex$mh_rows, ".")
  if (length(unique(as.character(mh$PSTV01))) != ex$mothers) stop("Mothers with a row that passes the case rule: ",
                                                                 length(unique(as.character(mh$PSTV01))), ", expected ", ex$mothers, ".")
  # weight of a mother = the largest PSTV15 among her case rows (engine: max(w)); inpatient visits = case rows with FKL10 = 2
  w <- tapply(as.numeric(mh$PSTV15), as.character(mh$PSTV01), function(v) max(v, na.rm = TRUE))
  if (!isTRUE(all.equal(as.numeric(w[names(ex$w)]), as.numeric(ex$w), tolerance = 1e-9))) stop("PSTV15 of the mothers differs from the bundle's patient table.")
  inp <- tapply(mh$FKL10 %in% 2, as.character(mh$PSTV01), sum)
  if (!isTRUE(all.equal(as.numeric(inp[names(ex$n_inp)]), as.numeric(ex$n_inp)))) stop("Inpatient visits per mother differ from the bundle's patient table (n_ritl).")
  invisible(TRUE)
}
