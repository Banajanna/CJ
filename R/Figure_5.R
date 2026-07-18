# Reproduce Figure 5: non-linear risk estimates and functional–cognitive correlations.
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(readr); library(patchwork)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))

hr <- read_public("rcs_hr_points.csv") %>%
  filter(tier == "model2_full", FFI >= 0.05, FFI <= 0.50, !extrapolated) %>%
  mutate(outcome_label = disease_label(outcome), ffi_label = sprintf("%.2f", FFI))
tests <- read_public("rcs_tests.csv") %>%
  filter(tier == "model2_full") %>%
  semi_join(hr %>% distinct(db, outcome), by = c("db", "outcome"))
test_summary <- tests %>%
  summarise(significant = sum(nonlin_p < 0.05, na.rm = TRUE), total = n())
p_hr <- ggplot(hr, aes(ffi_label, outcome_label, fill = log(HR))) + geom_tile(colour = "white", linewidth = 0.1) +
  facet_wrap(~db, nrow = 1, scales = "free_y") +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0,
                       labels = function(x) sprintf("%.2f", exp(x))) +
  labs(x = "FFI value", y = NULL, fill = "Hazard ratio",
       caption = sprintf("Non-linearity P < 0.05 in %d/%d fully adjusted cohort–outcome models.",
                         test_summary$significant, test_summary$total)) + paper_theme(7) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1), legend.position = "top")

bins <- read_public("correlation_binned_density.csv") %>% filter(index == "FFI") %>%
  mutate(metric = factor(metric, c("value", "slope"), labels = c("Current value", "Slope")))
stats <- read_public("correlation_statistics.csv") %>% filter(index == "FFI", metric %in% c("Current value", "Slope")) %>%
  mutate(metric = factor(metric, c("Current value", "Slope")),
         label = sprintf("r = %.2f\nn = %s", pearson_r, scales::comma(n)))
p_cor <- ggplot(bins, aes(x, y, colour = count)) + geom_point(size = 0.35, alpha = 0.75) +
  geom_text(data = stats, aes(x = -Inf, y = Inf, label = label), inherit.aes = FALSE,
            hjust = -0.1, vjust = 1.1, size = 2.3) +
  facet_grid(metric ~ cohort, scales = "free") + scale_colour_viridis_c(trans = "sqrt") +
  labs(x = "Functional frailty index", y = "Cognitive index", colour = "Bin count") + paper_theme(7) +
  theme(legend.position = "top")

p <- panel_tag(p_hr, "A") / panel_tag(p_cor, "B") + plot_layout(heights = c(1.35, 1))
save_figure(p, "Figure_5", 16, 12)
