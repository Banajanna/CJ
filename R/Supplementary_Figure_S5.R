# Reproduce Supplementary Figure S5: SHARE Kaplan–Meier and RCS panels.
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(readr); library(patchwork)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])); source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))
p <- panel_tag(supp_km_plot("SHARE"), "A") / panel_tag(supp_rcs_plot("SHARE"), "B")
save_figure(p, "Supplementary_Figure_S5", 15, 16)
