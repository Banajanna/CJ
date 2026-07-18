# Reproduce Table 1 from the released cell-level source data.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readr); library(openxlsx)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))

d <- read_public("table_1_cells.csv") %>% select(row_id, cell_id, text)
wide <- d %>% mutate(column = paste0("Column_", cell_id)) %>% select(row_id, column, text) %>%
  pivot_wider(names_from = column, values_from = text) %>% arrange(row_id)
dir.create(repo_file("output", "tables"), recursive = TRUE, showWarnings = FALSE)
readr::write_csv(wide, repo_file("output", "tables", "Table_1.csv"), na = "")
openxlsx::write.xlsx(wide, repo_file("output", "tables", "Table_1.xlsx"), overwrite = TRUE)
message("Saved Table_1.csv and Table_1.xlsx")
