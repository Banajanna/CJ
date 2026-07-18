# Prepare the non-participant-level source data used by every figure and table.
#
# This maintainer-only script reads the private analysis objects in the original
# project. It deliberately exports only aggregate model results, survival-curve
# coordinates, table cells, and binned correlation densities. Raw and derived
# participant-level records are never written to this public repository.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(tibble)
  library(survival)
  library(haven)
  library(officer)
  library(openxlsx)
})

this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))

private_root <- Sys.getenv("SOURCE_PROJECT_ROOT", unset = normalizePath(repo_file("..", "..", "..")))
private_file <- function(...) file.path(private_root, ...)
out_dir <- repo_file("data", "public")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

write_public <- function(x, name) {
  path <- file.path(out_dir, name)
  readr::write_csv(x, path, na = "")
  message("Wrote ", nrow(x), " rows: ", path)
  invisible(path)
}

load_env <- function(path) {
  if (!file.exists(path)) stop("Private source file not found: ", path, call. = FALSE)
  e <- new.env(parent = emptyenv())
  load(path, envir = e)
  e
}

# Figure 1: explicit workflow grammar (nodes and edges are data, not annotations hidden in code).
workflow_nodes <- tribble(
  ~section, ~node_id, ~label, ~detail, ~order,
  "A", "cohorts", "Four aging cohorts", "CHARLS | ELSA | HRS | SHARE", 1,
  "A", "harmonize", "Harmonize functional domains", "Performance | function | sensory status", 2,
  "A", "ffi", "Construct FFI", "Baseline and repeated assessments", 3,
  "B", "mixed", "Longitudinal mixed model", "Random intercept and slope", 1,
  "B", "metrics", "Derive FFI metrics", "Baseline | current value | slope", 2,
  "B", "ci", "Construct cognitive index", "Baseline | current value | slope", 3,
  "B", "rffi", "Reduced FFI sensitivity", "Exclude ADL and IADL items", 4,
  "C", "baseline", "Baseline analyses", "Distributions | Kaplan–Meier | Cox", 1,
  "C", "joint", "Joint longitudinal–survival models", "Three covariate tiers", 2,
  "C", "rcs", "Non-linear risk shape", "Restricted cubic splines", 3,
  "C", "corr", "Functional–cognitive validation", "Value and slope correlations", 4
)
workflow_edges <- tribble(
  ~from, ~to,
  "cohorts", "harmonize", "harmonize", "ffi", "ffi", "mixed", "mixed", "metrics",
  "mixed", "ci", "mixed", "rffi", "metrics", "baseline", "metrics", "joint",
  "joint", "rcs", "ci", "corr", "rffi", "corr"
)
write_public(workflow_nodes, "figure_1_workflow_nodes.csv")
write_public(workflow_edges, "figure_1_workflow_edges.csv")

# Figure 2: manuscript flow counts and saved-analysis ranges.
flow_counts <- tribble(
  ~cohort, ~stage, ~n, ~n_low, ~n_high, ~events_low, ~events_high, ~outcomes,
  "CHARLS", "Initial harmonized cohort", 25873, NA, NA, NA, NA, NA,
  "CHARLS", "Baseline FFI available", 23579, NA, NA, NA, NA, NA,
  "CHARLS", "Repeated FFI", 19205, NA, NA, NA, NA, NA,
  "CHARLS", "Repeated CI", 19338, NA, NA, NA, NA, NA,
  "CHARLS", "FFI-CI paired", 15041, NA, NA, NA, NA, NA,
  "CHARLS", "rFFI-CI paired", 15336, NA, NA, NA, NA, NA,
  "CHARLS", "Disease-specific joint models", NA, 12471, 17583, 193, 3289, 13,
  "ELSA", "Initial harmonized cohort", 19802, NA, NA, NA, NA, NA,
  "ELSA", "Baseline FFI available", 13937, NA, NA, NA, NA, NA,
  "ELSA", "Repeated FFI", 10592, NA, NA, NA, NA, NA,
  "ELSA", "Repeated CI", 7458, NA, NA, NA, NA, NA,
  "ELSA", "FFI-CI paired", 6067, NA, NA, NA, NA, NA,
  "ELSA", "rFFI-CI paired", 6721, NA, NA, NA, NA, NA,
  "ELSA", "Disease-specific joint models", NA, 5194, 7781, 65, 1881, 18,
  "HRS", "Initial harmonized cohort", 36529, NA, NA, NA, NA, NA,
  "HRS", "Baseline FFI available", 26083, NA, NA, NA, NA, NA,
  "HRS", "Repeated FFI", 17077, NA, NA, NA, NA, NA,
  "HRS", "Repeated CI", 31284, NA, NA, NA, NA, NA,
  "HRS", "FFI-CI paired", 17077, NA, NA, NA, NA, NA,
  "HRS", "rFFI-CI paired", 17166, NA, NA, NA, NA, NA,
  "HRS", "Disease-specific joint models", NA, 7460, 14586, 135, 2060, 9,
  "SHARE", "Initial harmonized cohort", 136843, NA, NA, NA, NA, NA,
  "SHARE", "Baseline FFI available", 136267, NA, NA, NA, NA, NA,
  "SHARE", "Repeated FFI", 83016, NA, NA, NA, NA, NA,
  "SHARE", "Repeated CI", 54403, NA, NA, NA, NA, NA,
  "SHARE", "FFI-CI paired", 54390, NA, NA, NA, NA, NA,
  "SHARE", "rFFI-CI paired", 54397, NA, NA, NA, NA, NA,
  "SHARE", "Disease-specific joint models", NA, 51668, 80481, 918, 17279, 13
)
write_public(flow_counts, "figure_2_flow_counts.csv")

# Figure 3: aggregate baseline frailty distributions and mean FFI.
cohorts <- c("CHARLS", "ELSA", "HRS", "SHARE")
figure3_outcomes <- list(
  CHARLS = c("arthre", "diabe", "dyslipe", "digeste", "hearte", "hibpe", "livere",
             "lunge", "cancre", "memrye", "psyche", "kidneye", "stroke"),
  ELSA = c("angine", "hrtrhme", "arthre", "catracte", "diabe", "hearte", "conhrtfe",
           "hrtmre", "hchole", "hibpe", "lunge", "cancre", "hrtatte", "osteoe",
           "parkine", "psyche", "stroke"),
  HRS = c("alzhee", "arthre", "demene", "diabe", "hearte", "lunge", "cancre",
          "psyche", "stroke"),
  SHARE = c("arthre", "catracte", "diabe", "ulcere", "hearte", "hchole", "hibpe",
            "lunge", "cancre", "parkine", "psyche", "kidneye", "stroke")
)
baseline_parts <- map(cohorts, function(cohort) {
  outcomes <- figure3_outcomes[[cohort]]
  e_count <- load_env(private_file("Data", "FI_data", paste0(cohort, "_Figure01_data_02.Rda")))
  count <- map_dfr(ls(e_count, pattern = "^df_plot_"), function(nm) {
    x <- get(nm, envir = e_count)
    x$disease <- sub("^df_plot_", "", nm)
    x
  }) %>%
    transmute(cohort, disease, group = recode(tolower(group), incident = "Incident", control = "Control"),
              frailty = recode(tolower(weak_state), healthy = "Fit", no_weak = "Fit",
                                pre_weak = "Pre-frail", weak = "Frail", frail = "Frail"), count) %>%
    filter(disease %in% .env$outcomes)

  e_mean <- load_env(private_file("Data", "FI_data", paste0(cohort, "_Figure01_data.Rda")))
  means <- map_dfr(ls(e_mean, pattern = "^summary_stats_"), function(nm) {
    x <- get(nm, envir = e_mean)
    x$disease <- sub("^summary_stats_", "", nm)
    x
  }) %>%
    transmute(cohort, disease, group, n, mean_FFI, sd_FFI) %>%
    filter(disease %in% .env$outcomes)
  list(counts = count, means = means)
})
write_public(bind_rows(map(baseline_parts, "counts")), "figure_3_category_counts.csv")
write_public(bind_rows(map(baseline_parts, "means")), "figure_3_mean_ffi.csv")

# Kaplan–Meier source data. This section uses private licensed microdata in memory,
# then exports only non-disclosive curve coordinates and log-rank P values.
configs <- list(
  CHARLS = list(raw = "charls.RData", object = "charls", var = "Variable_CHARLS.Rda",
    selection = "final_selection_CHARLS", drop = c(4, 6), id = "ID", age = "age", year = "iwy", sex = "ragender",
    vars01 = c("wspeed1", "teeth"), vars02 = c("rgrip1", "fulltan", "mdact_c", "hear", "eyesight_distance", "puff", "mwaist"),
    extra = c("walk100a","walk1kma","joga","lifta","stoopa","dimea","chaira","climsa","dressa","batha","eata","beda","toilta","urina","housewka","mealsa","shopa","phonea","medsa","moneya"),
    diseases = c("hearte","hibpe","dyslipe","diabe","cancre","lunge","livere","stroke","kidneye","digeste","psyche","memrye","arthre")),
  ELSA = list(raw = "elsa.RData", object = "elsa", var = "Variable_ELSA.Rda",
    selection = "final_selection_ELSA", drop = c(4, 6), id = "idauniqc", age = "agey", year = "iwindy", sex = "ragender",
    vars01 = c("wspeed", "vgactx_e"), vars02 = c("rgrip","chrnum","teeth_num","hearing","nsight","fvc3","mhip"),
    extra = c("walk100a","sita","chaira","climsa","clim1a","stoopa","lifta","dimea","armsa","pusha","walkra","dressa","batha","eata","beda","toilta","mapa","phonea","medsa","shopa","mealsa","housewka","dangera","communa","moneya"),
    diseases = c("hearte","hibpe","diabe","cancre","lunge","hchole","stroke","catracte","psyche","parkine","hipe","arthre","angine","hrtatte","conhrtfe","hrtmre","hrtrhme","osteoe")),
  HRS = list(raw = "hrs_bio_merged.RData", object = "hrs_bio_merged", var = "Variable_HRS.Rda",
    selection = "final_selection_HRS", drop = c(4, 6), id = "hhidpn", age = "ragey_e", year = "iwendy", sex = "ragender",
    vars01 = c("wspeed", "dsight"), vars02 = c("grpl","fulltan","ltactx","hear_l2","puff","pmbmi"),
    extra = c("walksa","joga","walk1a","walkra","sita","chaira","climsa","clim1a","stoopa","lifta","dimea","armsa","pusha","dressa","batha","eata","beda","toilta","moneya","phonea","medsa","mealsa","shopa"),
    diseases = c("hearte","diabe","cancre","lunge","stroke","psyche","arthre","alzhee","demene")),
  SHARE = list(raw = "share.RData", object = "share", var = "Variable_SHARE.Rda",
    selection = "final_selection_SHARE", drop = c(2, 4), id = "mergeid", age = "agey", year = "iwy", sex = "ragender",
    vars01 = c("vgactx"), vars02 = c("rgrip","hearing","dsight","puff1","bmi"),
    extra = c("walk100a","sita","chaira","climsa","clim1a","lifta","stoopa","armsa","pusha","dimea","dressa","batha","eata","beda","toilta","phonea","medsa","moneya","shopa","mealsa","mapa","housewka","leavhsa","laundrya"),
    diseases = c("hearte","hibpe","diabe","cancre","lunge","stroke","kidneye","parkine","psyche","catracte","ulcere","arthre","hchole"))
)

km_one_cohort <- function(cohort, cfg) {
  e_raw <- load_env(private_file("Raw_Data", "washed_data", cfg$raw))
  raw <- get(cfg$object, envir = e_raw)
  e_var <- load_env(private_file("Data", "FI_data", cfg$var))
  selected <- get(cfg$selection, envir = e_var)$Variable[-cfg$drop]
  ffi_vars <- unique(c(selected, cfg$extra))
  ffi_needed <- unique(c(cfg$id, "wave", cfg$sex, cfg$age, cfg$year, ffi_vars))
  needed <- unique(c(ffi_needed, cfg$diseases))
  missing_cols <- setdiff(needed, names(raw))
  if (length(missing_cols)) stop(cohort, " is missing columns: ", paste(missing_cols, collapse = ", "))
  raw[needed] <- lapply(raw[needed], function(x) {
    if (inherits(x, "haven_labelled")) haven::zap_labels(x) else x
  })
  raw[cfg$diseases] <- lapply(raw[cfg$diseases], as.numeric)

  d <- raw %>% select(all_of(ffi_needed))
  d[cfg$vars01] <- lapply(d[cfg$vars01], function(x) ifelse(is.na(x), NA_real_, as.numeric(x >= mean(x, na.rm = TRUE))))
  d[cfg$vars02] <- lapply(d[cfg$vars02], function(x) ifelse(is.na(x), NA_real_, as.numeric(x < mean(x, na.rm = TRUE))))
  d$na_count <- rowSums(is.na(d[ffi_vars]))
  d <- d %>%
    filter(na_count <= analysis_rules$baseline_ffi_missing_max,
           !is.na(wave), !is.na(.data[[cfg$year]]), !is.na(.data[[cfg$age]]),
           !is.na(.data[[cfg$sex]]))
  d$FFI <- rowMeans(d[ffi_vars], na.rm = TRUE)
  d$frailty <- classify_frailty(d$FFI)
  d <- d %>% left_join(raw %>% select(all_of(c(cfg$id, "wave", cfg$diseases))),
                       by = c(cfg$id, "wave"))

  base <- d %>% arrange(.data[[cfg$id]], wave) %>% group_by(.data[[cfg$id]]) %>% slice(1) %>% ungroup() %>%
    transmute(!!cfg$id := .data[[cfg$id]], baseline_wave = wave, baseline_year = .data[[cfg$year]],
              FFI_Base = FFI, frailty_base = frailty)
  surv <- d %>% left_join(base, by = cfg$id) %>% filter(wave >= baseline_wave) %>%
    mutate(followup_time = .data[[cfg$year]] - baseline_year)

  map_dfr(cfg$diseases, function(outcome) {
    a <- surv %>% arrange(.data[[cfg$id]], followup_time) %>% group_by(.data[[cfg$id]]) %>%
      filter(first(.data[[outcome]]) == 0) %>%
      summarise(event = max(.data[[outcome]], na.rm = TRUE),
                first_event = if (any(.data[[outcome]] == 1, na.rm = TRUE)) {
                  min(followup_time[.data[[outcome]] == 1], na.rm = TRUE)
                } else Inf,
                last_time = max(followup_time, na.rm = TRUE),
                frailty = first(frailty_base), .groups = "drop") %>%
      mutate(time = if_else(event == 1, first_event, last_time)) %>%
      filter(is.finite(time), !is.na(frailty))
    if (!nrow(a) || length(unique(a$frailty)) < 2) return(tibble())
    fit <- survfit(Surv(time, event) ~ frailty, data = a)
    s <- summary(fit, censored = TRUE)
    p <- 1 - pchisq(survdiff(Surv(time, event) ~ frailty, data = a)$chisq,
                    length(unique(a$frailty)) - 1)
    tibble(cohort, disease = outcome, time = s$time, n_risk = s$n.risk, n_event = s$n.event,
           n_censor = s$n.censor, survival = s$surv, lower = s$lower, upper = s$upper,
           frailty = sub("^frailty=", "", s$strata), logrank_p = p)
  })
}

km_curves <- imap_dfr(configs, ~ km_one_cohort(.y, .x))
write_public(km_curves, "kaplan_meier_curves.csv")

# Figure 4: joint-model estimates (participant identifiers and fitted objects omitted).
joint <- map_dfr(tolower(cohorts), function(tag) {
  e <- load_env(private_file("Data", "FI_data", paste0("Joint6cov_", tag, ".Rda")))
  e$joint_results %>% mutate(cohort = toupper(tag), .before = 1)
})
ci_match <- stringr::str_match(joint$`HR (95%CI)`, "\\(([-+0-9.eE]+)-([-+0-9.eE]+)\\)")
joint <- joint %>%
  mutate(lower = as.numeric(ci_match[, 2]), upper = as.numeric(ci_match[, 3]))
if (anyNA(joint$lower) || anyNA(joint$upper)) {
  stop("Could not parse one or more confidence intervals in joint-model results.", call. = FALSE)
}
write_public(joint, "figure_4_joint_model_results.csv")

# Figure 5 and Supplementary Figures: aggregate RCS coordinates.
rcs <- map_dfr(tolower(cohorts), function(tag) {
  e <- load_env(private_file("Data", "FI_data", paste0("RCS7q_", tag, ".Rda")))
  e$rcs_curves
})
rcs_points <- map_dfr(tolower(cohorts), function(tag) {
  e <- load_env(private_file("Data", "FI_data", paste0("RCS7q_", tag, ".Rda")))
  e$hr_points
})
rcs_tests <- map_dfr(tolower(cohorts), function(tag) {
  e <- load_env(private_file("Data", "FI_data", paste0("RCS7q_", tag, ".Rda")))
  e$rcs_results
})
write_public(rcs, "rcs_curves.csv")
write_public(rcs_points, "rcs_hr_points.csv")
write_public(rcs_tests, "rcs_tests.csv")

# Correlation panels: release 2-D bin counts, never participant-level coordinates.
bin_pairs <- function(x, cohort, index, metrics = c("value", "slope"), missing_limit = 5L, bins = 70) {
  pairs <- list(value = c("value_FFI", "value_CI"), slope = c("slope_FFI", "slope_CI"))
  map_dfr(metrics, function(metric) {
    cols <- pairs[[metric]]
    d <- x %>% select(all_of(cols)) %>% filter(if_all(everything(), is.finite))
    xb <- seq(min(d[[1]]), max(d[[1]]), length.out = bins + 1)
    yb <- seq(min(d[[2]]), max(d[[2]]), length.out = bins + 1)
    tibble(xbin = cut(d[[1]], xb, include.lowest = TRUE, labels = FALSE),
           ybin = cut(d[[2]], yb, include.lowest = TRUE, labels = FALSE)) %>%
      count(xbin, ybin, name = "count") %>%
      mutate(x = (xb[xbin] + xb[xbin + 1]) / 2, y = (yb[ybin] + yb[ybin + 1]) / 2,
             cohort, index, metric, missing_item_limit = missing_limit, .before = 1) %>%
      select(-xbin, -ybin)
  })
}

cor_bins <- map_dfr(tolower(cohorts), function(tag) {
  cohort <- toupper(tag)
  if (tag == "elsa") {
    e <- load_env(private_file("Data", "FI_data", "newFFI2_CI_cor_elsa.Rda"))
    bind_rows(
      bin_pairs(e$M_orig5, cohort, "FFI", "value", analysis_rules$ffi_ci_missing_max[[cohort]]),
      bin_pairs(e$M_orig6, cohort, "FFI", "slope", analysis_rules$ffi_ci_slope_missing_max[[cohort]])
    )
  } else {
    e <- load_env(private_file("Data", "FI_data", paste0("CI_FFI_cor_", tag, ".Rda")))
    bin_pairs(e$M, cohort, "FFI", missing_limit = analysis_rules$ffi_ci_missing_max[[cohort]])
  }
})
cor_stats <- map_dfr(tolower(cohorts), function(tag) {
  cohort <- toupper(tag)
  limit_main <- unname(analysis_rules$ffi_ci_missing_max[[cohort]])
  limit_slope <- unname(analysis_rules$ffi_ci_slope_missing_max[[cohort]])
  if (tag == "elsa") {
    e <- load_env(private_file("Data", "FI_data", "newFFI2_CI_cor_elsa.Rda"))
    x <- e$cor_orig
  } else {
    e <- load_env(private_file("Data", "FI_data", paste0("CI_FFI_cor_", tag, ".Rda")))
    x <- e$cor_results
  }
  x %>% transmute(cohort, index = "FFI", metric, n, pearson_r, pearson_p,
                  spearman_rho, spearman_p,
                  missing_item_limit = if_else(metric == "Slope",
                    limit_slope, limit_main))
})

rffi_bins <- map_dfr(tolower(cohorts), function(tag) {
  e <- load_env(private_file("Data", "FI_data", paste0("newFFI2_CI_cor_", tag, ".Rda")))
  x <- if (tag == "elsa") e$M_new5 else e$M
  cohort <- toupper(tag)
  bin_pairs(x, cohort, "rFFI", missing_limit = analysis_rules$rffi_ci_missing_max[[cohort]])
})
rffi_stats <- map_dfr(tolower(cohorts), function(tag) {
  e <- load_env(private_file("Data", "FI_data", paste0("newFFI2_CI_cor_", tag, ".Rda")))
  x <- if (tag == "elsa") e$cor_new else e$cor_results
  cohort <- toupper(tag)
  limit_rffi <- unname(analysis_rules$rffi_ci_missing_max[[cohort]])
  x %>% transmute(cohort, index = "rFFI", metric, n, pearson_r, pearson_p,
                  spearman_rho, spearman_p,
                  missing_item_limit = limit_rffi)
})
write_public(bind_rows(cor_bins, rffi_bins), "correlation_binned_density.csv")
write_public(bind_rows(cor_stats, rffi_stats), "correlation_statistics.csv")

# Table 1: extract the exact submitted table cells, retaining merged-cell coordinates.
table_doc <- private_file("投稿", "06--npj aging", "Table_1.docx")
table_cells <- officer::docx_summary(officer::read_docx(table_doc)) %>%
  filter(content_type == "table cell") %>%
  select(table_index, row_id, cell_id, row_span, col_span, is_header, text)
write_public(table_cells, "table_1_cells.csv")

# Supplementary table workbook: one tidy file with source sheet and cell coordinates.
supp_path <- private_file("投稿", "06--npj aging", "Supplementary Table 1.xlsx")
supp_long <- map_dfr(openxlsx::getSheetNames(supp_path), function(sheet) {
  x <- openxlsx::read.xlsx(supp_path, sheet = sheet, colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
  as_tibble(x, .name_repair = "minimal") %>%
    mutate(row = row_number()) %>% pivot_longer(-row, names_to = "column", values_to = "value") %>%
    mutate(sheet = sheet, column = as.integer(sub("^X", "", column)), .before = 1) %>%
    filter(!is.na(value))
})
write_public(supp_long, "supplementary_table_items.csv")

message("Public source-data preparation complete. No participant-level rows were written.")
