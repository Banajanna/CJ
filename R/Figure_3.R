# Reproduce Figure 3: baseline frailty distributions and Kaplan–Meier curves.
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(readr); library(patchwork)})
this_script <- gsub("~\\+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(dirname(normalizePath(this_script)), "_helpers.R"))

dist <- read_public("figure_3_category_counts.csv") %>%
  group_by(cohort, disease, group) %>% mutate(proportion = count / sum(count)) %>% ungroup() %>%
  mutate(disease = disease_label(disease), frailty = factor(frailty, c("Fit", "Pre-frail", "Frail")))
p_dist <- ggplot(dist, aes(disease, proportion, fill = frailty)) +
  geom_col(width = 0.82) + facet_grid(cohort ~ group, scales = "free_x", space = "free_x") +
  scale_fill_manual(values = frailty_colors, drop = FALSE) + scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "Frailty category (%)", fill = NULL) + paper_theme(7) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1), legend.position = "top")

mean_ffi <- read_public("figure_3_mean_ffi.csv") %>%
  mutate(
    disease = disease_label(disease),
    group = factor(group, c("Control", "Incident")),
    se_FFI = sd_FFI / sqrt(n),
    lower = pmax(0, mean_FFI - 1.96 * se_FFI),
    upper = pmin(1, mean_FFI + 1.96 * se_FFI)
  )
p_mean <- ggplot(mean_ffi, aes(disease, mean_FFI, colour = group, shape = group)) +
  geom_errorbar(aes(ymin = lower, ymax = upper),
                position = position_dodge(width = 0.55), width = 0.18, linewidth = 0.35) +
  geom_point(position = position_dodge(width = 0.55), size = 1.35) +
  facet_wrap(~cohort, ncol = 2) +
  scale_colour_manual(values = c(Control = "#4C78A8", Incident = "#D95F5F"), drop = FALSE) +
  labs(x = NULL, y = "Mean baseline FFI (95% CI)", colour = NULL, shape = NULL) + paper_theme(7) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1), legend.position = "top")

km <- read_public("kaplan_meier_curves.csv") %>%
  filter(disease %in% c("hearte", "lunge")) %>%
  mutate(disease = disease_label(disease), frailty = factor(frailty, c("Fit", "Pre-frail", "Frail")))
p_km <- ggplot(km, aes(time, survival, colour = frailty)) + geom_step(linewidth = 0.55) +
  facet_grid(cohort ~ disease, scales = "free_x") + scale_colour_manual(values = frailty_colors, drop = FALSE) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(x = "Follow-up (years)", y = "Disease-free survival", colour = NULL) + paper_theme(8) +
  theme(legend.position = "top")

p <- panel_tag(p_dist, "A") / panel_tag(p_mean, "B") / panel_tag(p_km, "C") +
  plot_layout(heights = c(1.6, 1.15, 1))
save_figure(p, "Figure_3", 15, 19)
