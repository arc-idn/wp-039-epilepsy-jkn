# Step 9. Companion workbook: every exhibit of the paper as one sheet (outputs/NCD-Y-03_report_tables.xlsx), the tables under the names T01 to T61 and the
# data of each figure under the label of the figure. Reads the record of exhibits XL (R/04_house.R); writes the file to outputs/.
write_workbook <- function() {
  invisible({
    nm <- substr(names(XL), 1, 31)
    sheets <- setNames(XL, make.unique(nm, sep = "_"))
    names(sheets) <- substr(names(sheets), 1, 31)
    writexl::write_xlsx(sheets, file.path(OUT_DIR, "NCD-Y-03_report_tables.xlsx"))
  })
}
