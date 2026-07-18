# Reproduce the supplementary-table workbook from released cell-level data.
suppressPackageStartupMessages({library(dplyr); library(readr); library(openxlsx)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])); source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))

d <- read_public("supplementary_table_items.csv")
wb <- openxlsx::createWorkbook()
for (sheet_name in unique(d$sheet)) {
  x <- d %>% filter(sheet == sheet_name)
  nr <- max(x$row); nc <- max(x$column)
  mat <- matrix(NA_character_, nrow = nr, ncol = nc)
  for (i in seq_len(nrow(x))) mat[x$row[i], x$column[i]] <- as.character(x$value[i])
  openxlsx::addWorksheet(wb, sheet_name)
  openxlsx::writeData(wb, sheet_name, mat, colNames = FALSE)
  openxlsx::setColWidths(wb, sheet_name, cols = seq_len(nc), widths = "auto")
}
dir.create(repo_file("output", "tables"), recursive = TRUE, showWarnings = FALSE)
openxlsx::saveWorkbook(wb, repo_file("output", "tables", "Supplementary_Tables.xlsx"), overwrite = TRUE)
message("Saved Supplementary_Tables.xlsx")
