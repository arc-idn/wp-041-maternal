# Step 11. Companion workbook: every exhibit of the paper as one sheet (outputs/tables_maternal_jkn.xlsx), under the name of the table written by
# addXL(). Reads the record of exhibits XL (R/06_house.R); writes the file to outputs/.
write_workbook <- function() {
  invisible({
    sheets <- lapply(XL[!vapply(XL, is.null, logical(1))], as.data.frame)
    names(sheets) <- make.unique(substr(names(sheets), 1, 31), sep = "_")
    writexl::write_xlsx(sheets, file.path(OUT_DIR, "tables_maternal_jkn.xlsx"))
  })
}
