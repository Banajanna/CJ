# Reproduce Figure 4: joint longitudinal–survival model estimates.
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(readr); library(patchwork)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))

d <- read_public("figure_4_joint_model_results.csv") %>%
  mutate(outcome_label = disease_label(outcome), tier_label = factor(tier_labels[tier], levels = tier_labels),
         metric_label = recode(metric, baseline = "Baseline FFI", value = "Current FFI", slope = "FFI slope"))

p_overview <- ggplot(d, aes(outcome_label, metric_label, colour = HR, size = -log10(p))) +
  geom_point(alpha = 0.85) + facet_grid(cohort ~ tier_label) +
  scale_colour_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 1,
                         trans = "log", limits = range(d$HR, finite = TRUE)) +
  scale_size_continuous(range = c(0.7, 3.2), limits = c(0, NA)) +
  labs(x = NULL, y = NULL, colour = "Hazard ratio", size = expression(-log[10](italic(P)))) + paper_theme(7) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1), legend.position = "top")

current <- d %>% filter(metric == "value", tier == "model2_full")
p_forest <- ggplot(current, aes(HR, reorder(outcome_label, HR), colour = cohort)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "#64748B") +
  geom_errorbar(aes(xmin = lower, xmax = upper), width = 0, linewidth = 0.45, orientation = "y") + geom_point(size = 1.5) +
  facet_wrap(~cohort, nrow = 1, scales = "free_y") + scale_colour_manual(values = cohort_colors, guide = "none") +
  scale_x_log10() + labs(x = "Hazard ratio per 0.1-unit higher current FFI (95% CI)", y = NULL) + paper_theme(8)

p <- panel_tag(p_overview, "A") / panel_tag(p_forest, "B") + plot_layout(heights = c(1.5, 1))
save_figure(p, "Figure_4", 16, 13)
