# Reproduce Supplementary Figure S3: ELSA RCS panels.
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(readr)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])); source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))
save_figure(supp_rcs_plot("ELSA"), "Supplementary_Figure_S3", 15, 11)
