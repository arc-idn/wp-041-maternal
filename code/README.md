# The analysis code of the paper

This folder holds the R code that produces every number, table and figure of the paper. The paper itself is the Quarto
document `paper/report_maternal_jkn_EN.qmd`; the link `paper/R` points here, so the paper runs these scripts in order.

## What each script does

| Script | Step |
|---|---|
| `R/00_extract.R` | Copies the hospital claim rows of the mothers in the maternal cohort from a PostgreSQL copy of the BPJS Kesehatan sample into `data/hospital_claims.rds` (SELECT only; connection settings from the `BPJS_DB_*` variables of `.env.example`). Run once, only to create or refresh that file. |
| `R/sql_engine/engine_maternal_jkn.R` | Builds the aggregate bundle `maternal_jkn_aggregates.rds` from the regular sample and the maternal cohort. |
| `R/01_bundle.R`, `R/02_rebuilt_objects.R`, `R/03_recount_g2_g3.R`, `R/g_scan.R`, `R/arc_equity.R` | Read the bundle and attach English labels; rebuild the objects the bundle lacks; recount the tables of conditions from the claim rows; compute the concentration indices. |
| `R/04_setup.R` to `R/12_revisions.R` | The steps of the paper: packages and options, loading, chart style, the number register (`07_text_helpers.R`, `08_numbers.R`), figures and tables (`09_exhibits.R`, `10_tables.R`), the companion workbook and the revision history. |
| `R/sdc.R` | The rule of 10: a count under 10 is never printed (see the README of the repository). |
| `R/arc_style.R`, `R/arc_report_quarto.css`, `R/_arc/`, `R/mobile_toc.html`, `R/inline_css.R`, `R/apa.csl` | The page style of the paper and the citation style. |

## How to run

1. Obtain the BPJS Kesehatan Sample Data (see the README of the repository) and fill in `.env.example` as `.Renviron`.
2. Run `R/00_extract.R` and `R/sql_engine/engine_maternal_jkn.R` once to write the claim rows and the bundle, both of
   which stay outside git.
3. Render the paper from the `paper/` folder: `quarto render report_maternal_jkn_EN.qmd`. The tables behind the
   exhibits are written to `paper/outputs/`, and the disclosure gate runs after the render.
