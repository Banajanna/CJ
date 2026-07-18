# Validate the public release without accessing private cohort data.
suppressPackageStartupMessages({library(dplyr); library(readr); library(openxlsx)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))

required_data <- c(
  "figure_1_workflow_nodes.csv", "figure_1_workflow_edges.csv", "figure_2_flow_counts.csv",
  "figure_3_category_counts.csv", "figure_3_mean_ffi.csv", "kaplan_meier_curves.csv",
  "figure_4_joint_model_results.csv", "rcs_curves.csv", "rcs_hr_points.csv", "rcs_tests.csv",
  "correlation_binned_density.csv", "correlation_statistics.csv", "table_1_cells.csv",
  "supplementary_table_items.csv"
)
missing_data <- required_data[!file.exists(file.path(repo_file("data", "public"), required_data))]
if (length(missing_data)) stop("Missing data: ", paste(missing_data, collapse = ", "))

forbidden_names <- c("id", "hhidpn", "idauniqc", "mergeid", "person_id", "participant_id")
for (name in required_data) {
  x <- read_public(name)
  if (any(tolower(names(x)) %in% forbidden_names)) stop("Identifier-like column in ", name)
}

joint <- read_public("figure_4_joint_model_results.csv")
stopifnot(!anyNA(joint$HR), !anyNA(joint$lower), !anyNA(joint$upper),
          all(joint$lower <= joint$HR), all(joint$HR <= joint$upper))
km <- read_public("kaplan_meier_curves.csv")
km_ci <- km %>% filter(is.finite(lower), is.finite(upper))
stopifnot(all(km$survival >= 0 & km$survival <= 1), all(km_ci$lower <= km_ci$survival),
          all(km_ci$survival <= km_ci$upper), all(is.na(km$lower) == is.na(km$upper)))
bins <- read_public("correlation_binned_density.csv")
stopifnot(all(bins$count >= 1), all(bins$count == as.integer(bins$count)))

figure3_counts <- read_public("figure_3_category_counts.csv")
figure3_means <- read_public("figure_3_mean_ffi.csv")
stopifnot(nrow(figure3_counts) == 312, nrow(figure3_means) == 104,
          n_distinct(figure3_counts$cohort, figure3_counts$disease) == 52,
          n_distinct(figure3_means$cohort, figure3_means$disease) == 52,
          !"disease" %in% figure3_counts$disease,
          !any(figure3_counts$cohort == "ELSA" & figure3_counts$disease == "hipe"))

flow <- read_public("figure_2_flow_counts.csv")
expected_baseline <- c(CHARLS = 23579, ELSA = 13937, HRS = 26083, SHARE = 136267)
expected_repeated <- c(CHARLS = 19205, ELSA = 10592, HRS = 17077, SHARE = 83016)
flow_baseline <- flow %>% filter(stage == "Baseline FFI available") %>%
  arrange(match(cohort, names(expected_baseline)))
flow_repeated <- flow %>% filter(stage == "Repeated FFI") %>%
  arrange(match(cohort, names(expected_repeated)))
stopifnot(identical(flow_baseline$cohort, names(expected_baseline)),
          identical(as.numeric(flow_baseline$n), unname(expected_baseline)),
          identical(as.numeric(flow_repeated$n), unname(expected_repeated)),
          !any(grepl("45", flow$stage)))

table_cells <- read_public("table_1_cells.csv")
table_headers <- table_cells %>% filter(row_id == 1, cell_id %in% c(2, 5, 8, 11)) %>% pull(text)
stopifnot(identical(table_headers, paste0(names(expected_baseline), " (n = ", unname(expected_baseline), ")")))
frailty_counts <- table_cells %>% filter(row_id == 3, cell_id >= 2, cell_id <= 13) %>%
  arrange(cell_id) %>% pull(text) %>% readr::parse_number()
stopifnot(identical(as.numeric(rowSums(matrix(frailty_counts, nrow = 4, byrow = TRUE))), unname(expected_baseline)))

cor_stats <- read_public("correlation_statistics.csv")
elsa_slope <- cor_stats %>% filter(cohort == "ELSA", index == "FFI", metric == "Slope")
stopifnot(nrow(elsa_slope) == 1, elsa_slope$n == 7266,
          abs(elsa_slope$pearson_r - 0.3944288) < 1e-6,
          elsa_slope$missing_item_limit == 6,
          all(cor_stats$missing_item_limit[!(cor_stats$cohort == "ELSA" & cor_stats$index == "FFI" & cor_stats$metric == "Slope")] == 5))
stopifnot(analysis_rules$frailty_cutpoints[["fit_upper"]] == 0.10,
          analysis_rules$frailty_cutpoints[["prefrail_upper"]] == 0.25,
          identical(as.character(classify_frailty(c(0.099999, 0.10, 0.249999, 0.25))),
                    c("Fit", "Pre-frail", "Pre-frail", "Frail")))

expected_figures <- c(sprintf("Figure_%s", 1:5), sprintf("Supplementary_Figure_S%s", 1:6))
for (stem in expected_figures) for (ext in c("pdf", "tif")) {
  if (!file.exists(repo_file("output", "figures", paste0(stem, ".", ext)))) stop("Missing output: ", stem, ".", ext)
}
expected_tables <- c("Table_1.csv", "Table_1.xlsx", "Supplementary_Tables.xlsx")
if (any(!file.exists(repo_file("output", "tables", expected_tables)))) stop("One or more table outputs are missing.")
stopifnot(length(openxlsx::getSheetNames(repo_file("output", "tables", "Supplementary_Tables.xlsx"))) == 12)

check_workbook <- function(path) {
  error_tokens <- c("#REF!", "#DIV/0!", "#VALUE!", "#N/A", "#NAME?", "#NUM!", "#NULL!")
  sheets <- openxlsx::getSheetNames(path)
  values <- unlist(lapply(sheets, function(sheet) {
    openxlsx::read.xlsx(path, sheet = sheet, colNames = FALSE,
                        skipEmptyRows = FALSE, skipEmptyCols = FALSE)
  }), recursive = TRUE, use.names = FALSE)
  stopifnot(!any(as.character(values) %in% error_tokens, na.rm = TRUE))
  xml_files <- unzip(path, list = TRUE)$Name
  xml_files <- xml_files[grepl("^xl/worksheets/.*[.]xml$", xml_files)]
  has_formula <- any(vapply(xml_files, function(xml) {
    con <- unz(path, xml); on.exit(close(con), add = TRUE)
    any(grepl("<f(?: |>)", readLines(con, warn = FALSE)))
  }, logical(1)))
  stopifnot(!has_formula)
}
check_workbook(repo_file("output", "tables", "Table_1.xlsx"))
check_workbook(repo_file("output", "tables", "Supplementary_Tables.xlsx"))

inventory <- lapply(required_data, function(name) {
  x <- read_public(name)
  data.frame(file = name, rows = nrow(x), columns = ncol(x), stringsAsFactors = FALSE)
}) %>% bind_rows()
write_csv(inventory, repo_file("docs", "SOURCE_DATA_INVENTORY.csv"))
writeLines(capture.output(sessionInfo()), repo_file("docs", "sessionInfo.txt"))
message("Release validation passed for ", length(required_data), " source-data files, ",
        length(expected_figures), " figures, and ", length(expected_tables), " table files.")
