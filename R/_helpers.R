# Shared helpers for the npj Aging reproducibility package.

script_path <- function() {
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(arg)) {
    path <- gsub("~\\+~", " ", sub("^--file=", "", arg[[1]]))
    normalizePath(path)
  } else normalizePath("R/_helpers.R")
}

repo_root <- function() normalizePath(file.path(dirname(script_path()), ".."), mustWork = TRUE)

repo_file <- function(...) file.path(repo_root(), ...)

public_file <- function(name) repo_file("data", "public", name)

read_public <- function(name, ...) {
  path <- public_file(name)
  if (!file.exists(path)) stop("Missing public source-data file: ", path, call. = FALSE)
  readr::read_csv(path, show_col_types = FALSE, ...)
}

disease_labels <- c(
  alzhee = "Alzheimer's", angine = "Angina pectoris", hrtrhme = "Arrhythmia",
  arthre = "Arthritis", catracte = "Cataracts", demene = "Dementia",
  diabe = "Diabetes", dyslipe = "Dyslipidemia", digeste = "Gastric disease",
  ulcere = "Gastric disease", hearte = "Heart disease", conhrtfe = "Heart failure",
  hrtmre = "Heart murmur", hchole = "Hyperlipidemia", hibpe = "Hypertension",
  livere = "Liver disease", lunge = "Lung disease", cancre = "Malignancy",
  memrye = "Memory disease", hrtatte = "Myocardial infarction",
  osteoe = "Osteoporosis", parkine = "Parkinson's", psyche = "Psychiatric disease",
  kidneye = "Renal disease", stroke = "Stroke", hipe = "Hypertension",
  diseases = "Any disease"
)

cohort_colors <- c(CHARLS = "#2563EB", ELSA = "#7C3AED", HRS = "#0891B2", SHARE = "#15803D")
frailty_colors <- c(Fit = "#00A087", `Pre-frail` = "#3C5488", Frail = "#DC0000")
model_colors <- c(model0_unadj = "#55A868", model1_partial = "#4C72B0", model2_full = "#DD8452")
tier_labels <- c(model0_unadj = "Unadjusted", model1_partial = "Age + sex",
                 model2_full = "Fully adjusted")

# Central analysis rules. Missingness is counted only across the relevant FFI
# component set; required identifiers/timing/demographics are checked separately.
analysis_rules <- list(
  baseline_ffi_missing_max = 5L,
  required_baseline_fields = c("wave", "year", "age", "sex"),
  frailty_cutpoints = c(fit_upper = 0.10, prefrail_upper = 0.25),
  ffi_ci_missing_max = c(CHARLS = 5L, ELSA = 5L, HRS = 5L, SHARE = 5L),
  ffi_ci_slope_missing_max = c(CHARLS = 5L, ELSA = 6L, HRS = 5L, SHARE = 5L),
  rffi_ci_missing_max = c(CHARLS = 5L, ELSA = 5L, HRS = 5L, SHARE = 5L)
)

classify_frailty <- function(ffi) {
  factor(dplyr::case_when(
    ffi < analysis_rules$frailty_cutpoints[["fit_upper"]] ~ "Fit",
    ffi < analysis_rules$frailty_cutpoints[["prefrail_upper"]] ~ "Pre-frail",
    TRUE ~ "Frail"
  ), levels = c("Fit", "Pre-frail", "Frail"))
}

disease_label <- function(x) {
  out <- unname(disease_labels[x])
  out[is.na(out)] <- tools::toTitleCase(gsub("_", " ", x[is.na(out)]))
  out
}

paper_theme <- function(base_size = 9) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(linewidth = 0.2, colour = "#E5E7EB"),
      strip.background = ggplot2::element_rect(fill = "#F3F4F6", colour = "#D1D5DB"),
      strip.text = ggplot2::element_text(face = "bold"),
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.05)),
      legend.key.height = grid::unit(0.35, "cm")
    )
}

save_figure <- function(plot, stem, width, height, dpi = 300) {
  dir.create(repo_file("output", "figures"), recursive = TRUE, showWarnings = FALSE)
  pdf_path <- repo_file("output", "figures", paste0(stem, ".pdf"))
  tif_path <- repo_file("output", "figures", paste0(stem, ".tif"))
  ggplot2::ggsave(pdf_path, plot = plot, width = width, height = height, units = "in", device = grDevices::cairo_pdf)
  ggplot2::ggsave(tif_path, plot = plot, width = width, height = height, units = "in",
                  dpi = dpi, compression = "lzw", bg = "white")
  message("Saved: ", pdf_path)
  invisible(c(pdf_path, tif_path))
}

panel_tag <- function(plot, tag) {
  plot + ggplot2::labs(tag = tag) +
    ggplot2::theme(plot.tag = ggplot2::element_text(face = "bold", size = 12),
                   plot.tag.position = c(0.01, 0.99))
}

fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "P < 0.001", sprintf("P = %.3f", p)))

supp_km_plot <- function(cohort) {
  d <- read_public("kaplan_meier_curves.csv") |>
    dplyr::filter(.data$cohort == cohort) |>
    dplyr::mutate(disease_label = disease_label(.data$disease),
                  frailty = factor(.data$frailty, c("Fit", "Pre-frail", "Frail")))
  ggplot2::ggplot(d, ggplot2::aes(.data$time, .data$survival, colour = .data$frailty)) +
    ggplot2::geom_step(linewidth = 0.45) +
    ggplot2::facet_wrap(~disease_label, scales = "free_x", ncol = 4) +
    ggplot2::scale_colour_manual(values = frailty_colors, drop = FALSE) +
    ggplot2::scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
    ggplot2::labs(title = cohort, x = "Follow-up (years)", y = "Disease-free survival", colour = NULL) +
    paper_theme(8) + ggplot2::theme(legend.position = "top")
}

supp_rcs_plot <- function(cohort) {
  d <- read_public("rcs_curves.csv") |>
    dplyr::filter(.data$db == cohort) |>
    dplyr::mutate(disease_label = disease_label(.data$outcome),
                  tier_label = factor(tier_labels[.data$tier], levels = tier_labels))
  ggplot2::ggplot(d, ggplot2::aes(.data$mval, .data$HR, colour = .data$tier_label,
                                  fill = .data$tier_label, group = .data$tier_label)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$lo, ymax = .data$hi), alpha = 0.10, colour = NA) +
    ggplot2::geom_line(linewidth = 0.45) + ggplot2::geom_hline(yintercept = 1, linetype = 2, colour = "#64748B") +
    ggplot2::facet_wrap(~disease_label, scales = "free_y", ncol = 4) +
    ggplot2::scale_colour_manual(values = stats::setNames(model_colors, tier_labels[names(model_colors)]), drop = FALSE) +
    ggplot2::scale_fill_manual(values = stats::setNames(model_colors, tier_labels[names(model_colors)]), drop = FALSE) +
    ggplot2::scale_y_log10() +
    ggplot2::labs(title = cohort, x = "Current FFI", y = "Hazard ratio (95% CI)", colour = NULL, fill = NULL) +
    paper_theme(8) + ggplot2::theme(legend.position = "top")
}
