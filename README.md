# Reproducibility package for the npj Aging submission

This repository contains the R code and non-participant-level source data used to reproduce main and supplementary figure and table in the manuscript. It covers CHARLS, ELSA, HRS, and SHARE; construction of the functional frailty index (FFI); baseline and longitudinal analyses; joint longitudinal–survival models; restricted cubic splines; and functional–cognitive validation.

## Important data-use boundary

The four cohorts provide data under registration and/or data-use agreements. Participant-level raw data and derived participant rows are therefore **not included and must not be committed to GitHub**. Authorized researchers can obtain the underlying cohort data from the original providers and run `R/00_prepare_data.R` inside the private project.

## Repository structure

```text
Data_codex_new/
├── R/
│   ├── 00_prepare_data.R              # only data-preparation/export script
│   ├── Figure_3.R ... Figure_5.R     # one script per main figure
│   ├── Table_1.R
│   ├── Supplementary_Figure_S1.R ... S6.R
│   ├── Supplementary_Tables.R
│   ├── 98_validate_release.R
│   └── 99_run_all.R
```

## Quick reproduction

Use R 4.4.3 or later and install the packages `dplyr`, `tidyr`, `purrr`, `readr`, `tibble`, `ggplot2`, `patchwork`, `scales`, `survival`, `haven`, `officer`, `openxlsx`, `stringr`, and `viridisLite`.

From the repository root:

```sh
Rscript R/99_run_all.R
Rscript R/98_validate_release.R
```

Each figure or table can also be reproduced independently, for example:

```sh
Rscript R/Figure_4.R
Rscript R/Supplementary_Figure_S6.R
```

`R/00_prepare_data.R` is maintainer-only because it reads licensed cohort records from the surrounding private project. If the private project is stored elsewhere, set `SOURCE_PROJECT_ROOT` to its path before running it. It never exports participant identifiers or participant-level rows.

The baseline analytic sample is defined by no more than five missing FFI component items and valid wave, calendar year, age, and sex. No baseline age restriction is applied. Frailty categories are defined as Fit (<0.10), Pre-frail (0.10 to <0.25), and Frail (≥0.25). Analysis settings are centralized in `R/_helpers.R` and are used by the preparation and validation scripts.

## Figure/data map

The complete one-to-one map is in `docs/PROVENANCE.md`. In brief, Figure 1 uses workflow node/edge data; Figure 2 uses flow counts; Figure 3 uses aggregate frailty counts, mean FFI summaries, and Kaplan–Meier coordinates; Figure 4 uses joint-model estimates; Figure 5 uses RCS and binned correlation results. Supplementary Figures S1–S5 use cohort-specific Kaplan–Meier and/or RCS data, and S6 uses reduced-FFI binned correlations.

## Licence

The R code is released under the MIT License. Rights in the original CHARLS, ELSA, HRS, and SHARE data remain with their respective providers; no original cohort microdata are redistributed here.
