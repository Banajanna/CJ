# Reproduce Supplementary Figure S6: reduced-FFI and cognitive-index correlations.
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(readr)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])); source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))

bins <- read_public("correlation_binned_density.csv") %>% filter(index == "rFFI") %>%
  mutate(metric = factor(metric, c("value", "slope"), labels = c("Current value", "Slope")))
stats <- read_public("correlation_statistics.csv") %>% filter(index == "rFFI", metric %in% c("Current value", "Slope")) %>%
  mutate(metric = factor(metric, c("Current value", "Slope")),
         label = sprintf("r = %.2f\nn = %s", pearson_r, scales::comma(n)))
p <- ggplot(bins, aes(x, y, colour = count)) + geom_point(size = 0.42, alpha = 0.78) +
  geom_text(data = stats, aes(x = -Inf, y = Inf, label = label), inherit.aes = FALSE,
            hjust = -0.1, vjust = 1.1, size = 2.4) +
  facet_grid(metric ~ cohort, scales = "free") + scale_colour_viridis_c(trans = "sqrt") +
  labs(x = "Reduced functional frailty index", y = "Cognitive index", colour = "Bin count") +
  paper_theme(8) + theme(legend.position = "top")
save_figure(p, "Supplementary_Figure_S6", 13, 7)
