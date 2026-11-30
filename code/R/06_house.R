# Step 6. House look of the exhibits: the centre palette by name (MNC = maroon), the chart theme with black x and y axes, the table style, number
# formats, the source lines, and the helper addXL() that writes the numbers behind every exhibit to outputs/tables/<name>.csv and collects them
# for the workbook. Reads R/arc_style.R (through R/04_setup.R); writes outputs/tables/*.csv as the exhibits run.
CODE <- "MNC-A-01"
## ---- centre palette by name: lead (maroon), tint, accent and the fixed hues of the house palette ----------------------------
ARC <- c(NAVY = arc_palette(CODE, "lead"), BLUE = arc_palette(CODE, "tint"), TEAL = ARC_FIX[["teal"]],
         AMBER = arc_palette(CODE, "accent"), RED = ARC_FIX[["rust"]], PURPLE = ARC_FIX[["purple"]],
         GREEN = ARC_FIX[["green"]], ORANGE = ARC_FIX[["orange"]], GREY = ARC_FIX[["grey"]])
NAVY <- ARC[["NAVY"]]; BLUE <- ARC[["BLUE"]]; RED <- ARC[["RED"]]; AMBER <- ARC[["AMBER"]]
TEAL <- ARC[["TEAL"]]; GREY <- ARC[["GREY"]]; GREEN <- ARC[["GREEN"]]; PURPLE <- ARC[["PURPLE"]]; ORANGE <- ARC[["ORANGE"]]
COLS6 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE)
LVL_COLS <- c("FKTP (Primary)" = TEAL, "FKRTL Outpatient" = BLUE, "FKRTL Inpatient" = NAVY)
ISL_COLS <- c("Sumatera" = BLUE, "Jawa" = NAVY, "Bali-Nusra" = TEAL, "Kalimantan" = AMBER, "Sulawesi" = PURPLE, "Maluku-Papua" = RED)
# the title, subtitle and source of a chart are written in its caption in the text, so the chart itself carries none (th); panels of a two-panel chart keep their own titles (th0)
th  <- function(b = 12) list(theme_arc(b = 12), labs(title = NULL, subtitle = NULL, caption = NULL))
th0 <- function(b = 12) theme_arc(b = 12)
# the title of a table is its caption in the text, so the table keeps no header of its own
gfmt <- function(g) gt_arc(gt::rm_header(g))
CAP <- "Source: BPJS Kesehatan Sample Data, 2015-2024 | maternal case definition (ICD-10 O00-O99, Z34 and Z3A, INA-CBG delivery groups), weighted by PSTV15"
CAP_REG <- "Regular sample (one per cent household sample), valid for trends and population rates"
CAP_COH <- "Maternal cohort (cross-sectional snapshot seeded on 2018 to 2022), not a trend"
fmt <- function(x) formatC(as.numeric(x), format = "d", big.mark = ",")      # English format; as.numeric: a bigint count never prints as 0
yrx <- function(lo = 2015, hi = 2024) scale_x_continuous(breaks = lo:hi, labels = function(x) paste0("'", substr(x, 3, 4)))
# Every table or chart data set shown is kept for the workbook and written to outputs/tables/<name>.csv.
XL <- list()
addXL <- function(name, df) {
  XL[[name]] <<- df
  if (!is.null(df)) write.csv(df, file.path("outputs", "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(NULL)
}
