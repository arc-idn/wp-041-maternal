# MNC-A-01 STEP 0: copy the raw hospital (FKRTL) claim rows of the kia_ibu mothers into data/hospital_claims.rds.
# Run only to create or refresh that file. SELECT only, one read-only snapshot. No cleaning, flags or aggregation in SQL:
# the scan rule, the counts of Tables G.2 and G.3 and the checks against the bundle are in R (R/g_scan.R,
# R/03_recount_g2_g3.R), and they run from the file.
#
# Who: the 390,307 mothers of the cohort (pt$pid in the bundle: the mothers with at least one maternal hospital claim).
# What: EVERY kia_ibu.fkrtl claim 2015-2024 of those mothers, whatever its diagnosis (Pillar G scans all claims of the mothers),
# with the raw columns the checks and Tables G.1 to G.3 need and their BPJS names:
#   PSTV01 mother, year, PSTV15 weight, FKL10 outpatient/inpatient, FKL11 clinic, FKL15A FKL16 FKL17A FKL18 SDX diagnosis fields,
#   FKL19 INA-CBG code.
# Only the hospital table and the member table of kia_ibu are needed; the cohort has no primary-care (FKTP) table here.
#
# Stops (nothing is saved) unless all of these hold:
#   - rows read = rows counted in the source, year by year;
#   - 390,307 mothers have rows;
#   - the engine's case rule applied to the rows gives 1,319,921 claim rows and the same 390,307 mothers, with the weight
#     (PSTV15) and the inpatient visits of every mother equal to the bundle's patient table;
#   - the Table G.1 counts come back exactly from the raw rows under the published scan rule (FKL15A 3-character code + SDX):
#     genitourinary 38,326; chronic hypertension 7,799; tuberculosis 5,178; mental disorder 3,481; diabetes 3,407;
#     anaemia 1,379; HIV 763.
#
# Credentials: libpq reads PGPASSWORD or ~/.pgpass; nothing is stored here. Optional: BPJS_DB_HOST, BPJS_DB_PORT,
# BPJS_DB_NAME, BPJS_DB_USER. Run from the project folder: Rscript analysis/R/00_extract.R
required <- c("DBI", "RPostgres", "bit64")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install first: install.packages(c(", paste(dQuote(missing, FALSE), collapse = ", "), "))")
suppressPackageStartupMessages(library(bit64))
ROOT <- if (dir.exists(file.path("analysis", "data"))) "analysis" else "."
DATA <- file.path(ROOT, "data")
dir.create(DATA, recursive = TRUE, showWarnings = FALSE)
source(file.path(ROOT, "R", "g_scan.R"))
A <- readRDS(file.path(ROOT, "maternal_jkn_aggregates.rds"))
ex <- g_expected(A)
pids <- names(ex$w)
if (length(pids) != 390307) stop("Mothers in the bundle: ", length(pids), ", expected 390307.")
con <- DBI::dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"),
  host = Sys.getenv("BPJS_DB_HOST", Sys.getenv("BPJS_DB_HOST")),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user = Sys.getenv("BPJS_DB_USER", Sys.getenv("BPJS_DB_USER"))
)
DBI::dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
q <- function(sql) DBI::dbGetQuery(con, sql)
rows <- list()
n_sql <- 0L
# One year at a time keeps memory small; the mothers are picked out of each year in R, the SQL only reads and counts.
for (yr in 2015:2024) {
  w_yr <- paste0("year = ", yr)
  x <- q(paste0(
    "SELECT (\"PSTV01\")::text AS \"PSTV01\", year::int AS year, \"PSTV15\"::numeric AS \"PSTV15\", \"FKL10\"::int AS \"FKL10\", ",
    "\"FKL11\"::int AS \"FKL11\", \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\", \"FKL19\" FROM kia_ibu.fkrtl WHERE ", w_yr
  ))
  n_yr <- q(paste0("SELECT count(*)::int AS n FROM kia_ibu.fkrtl WHERE ", w_yr))$n
  if (nrow(x) != n_yr) stop("Row count mismatch in ", yr, ": ", nrow(x), " read, ", n_yr, " in the source.")
  n_sql <- n_sql + n_yr
  rows[[length(rows) + 1]] <- x[x$PSTV01 %in% pids, ]
  rm(x)
}
DBI::dbExecute(con, "COMMIT")
DBI::dbDisconnect(con)
cl <- do.call(rbind, rows)
rm(rows)
# Checks against the bundle (stop = nothing saved).
invisible(g_check_g1(cl, ex))
g_check_universe(cl, ex)
saveRDS(cl, file.path(DATA, "hospital_claims.rds"), compress = "xz")
message("hospital_claims.rds: ", nrow(cl), " claim rows of ", length(unique(cl$PSTV01)), " mothers (expected ", ex$mothers, " mothers; ",
        ex$mh_rows, " rows pass the case rule); Table G.1 counts match")
f <- file.path(DATA, "hospital_claims.rds")
write.csv(data.frame(
  file = "hospital_claims.rds", rows = nrow(cl), source_rows_2015_2024 = n_sql, mothers = length(unique(cl$PSTV01)),
  expected_mothers = ex$mothers, case_rule_rows = ex$mh_rows,
  md5 = unname(tools::md5sum(f)), bytes = file.size(f), extracted = format(Sys.time())
), file.path(DATA, "hospital_claims_manifest.csv"), row.names = FALSE)
