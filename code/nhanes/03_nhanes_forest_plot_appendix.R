############################################################
# Appendix: NHANES 2011-2014 CKD-cognition forest plot
# Run after the original NHANES CKD-cognition script,
# preferably after binary_results has been generated.
############################################################

# ---- 0. Standalone setup ----
if (!exists("analysis_data") || !exists("fit_svy_logistic") || !exists("fit_svy_linear")) {
  source(file.path("code", "nhanes", "01_nhanes_ckd_cognition_full_revision.R"))
}
out_dir <- file.path("reproduced_outputs", "nhanes_appendix")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ---- 1. Load additional packages ----
extra_packages <- c("ggplot2", "patchwork")
for (p in extra_packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}
library(ggplot2)
library(patchwork)
library(dplyr)
library(purrr)
library(readr)

# ---- 2. Recommended model covariates ----
# Model 1: demographic adjustment
covars_m1 <- c("age", "sex")

# Model 2: additionally adjusted for sociodemographic factors
covars_m2 <- c(
  "age", "sex", "race_ethnicity", "education", "pir"
)

# Model 3: additionally adjusted for clinical/metabolic/lifestyle factors
# Do not include eGFR or UACR here because they define the CKD exposure.
covars_m3 <- c(
  "age", "sex", "race_ethnicity", "education", "pir",
  "bmi", "diabetes", "hypertension", "smoking", "stroke"
)

# ---- 3. Optional: use survey-weighted quartiles for low cognition ----
# This replaces the unweighted quantile() definition in the original script.
get_svy_q25 <- function(varname, design_obj) {
  q <- survey::svyquantile(
    as.formula(paste0("~", varname)),
    design = design_obj,
    quantiles = 0.25,
    na.rm = TRUE,
    ci = FALSE
  )
  as.numeric(q)
}

# Re-create design_all if needed
if (!exists("design_all")) {
  design_all <- survey::svydesign(
    id = ~SDMVPSU,
    strata = ~SDMVSTRA,
    weights = ~WTMEC4YR,
    nest = TRUE,
    data = analysis_data
  )
}

q25_dsst <- get_svy_q25("dsst", design_all)
q25_animal <- get_svy_q25("animal_fluency", design_all)
q25_cerad_immediate <- get_svy_q25("cerad_immediate", design_all)
q25_cerad_delayed <- get_svy_q25("cerad_delayed", design_all)

analysis_data <- analysis_data %>%
  mutate(
    low_dsst = ifelse(!is.na(dsst), as.numeric(dsst <= q25_dsst), NA_real_),
    low_animal = ifelse(!is.na(animal_fluency), as.numeric(animal_fluency <= q25_animal), NA_real_),
    low_cerad_immediate = ifelse(!is.na(cerad_immediate), as.numeric(cerad_immediate <= q25_cerad_immediate), NA_real_),
    low_cerad_delayed = ifelse(!is.na(cerad_delayed), as.numeric(cerad_delayed <= q25_cerad_delayed), NA_real_)
  )

# ---- 4. Refit binary low-cognition models using weighted quartile outcomes ----
# This block assumes fit_svy_logistic() has already been defined in your original script.
binary_outcomes <- c(
  "low_dsst",
  "low_animal",
  "low_cerad_immediate",
  "low_cerad_delayed"
)

binary_results <- map_dfr(
  binary_outcomes,
  ~ fit_svy_logistic_data(
    data_in = analysis_data,
    outcome = .x,
    exposure = "ckd",
    covars = covars_m3,
    model_name = "Fully adjusted logistic model"
  )
) %>%
  mutate(
    OR = round(OR, 3),
    lower_95ci = round(lower_95ci, 3),
    upper_95ci = round(upper_95ci, 3),
    p_value = signif(p_value, 3)
  )

write_csv(
  binary_results,
  file.path(out_dir, "binary_low_cognition_results_weighted_q25.csv")
)

# ---- 5. Standardized continuous outcomes for a comparable beta forest plot ----
# The original raw-score betas use different units across tests. For a forest plot,
# standardized z-score outcomes are more interpretable.
std_outcomes <- c(
  "z_dsst",
  "z_animal",
  "z_cerad_immediate",
  "z_cerad_delayed",
  "global_cognition_z"
)

std_linear_results <- map_dfr(
  std_outcomes,
  ~ fit_svy_linear(
    outcome = .x,
    exposure = "ckd",
    covars = covars_m3,
    model_name = "Model 3: fully adjusted, standardized outcomes"
  )
) %>%
  mutate(
    beta = round(beta, 3),
    se = round(se, 3),
    lower_95ci = round(lower_95ci, 3),
    upper_95ci = round(upper_95ci, 3),
    p_value = signif(p_value, 3)
  )

write_csv(
  std_linear_results,
  file.path(out_dir, "standardized_linear_model3_results.csv")
)

# ---- 6. Forest plot ----
label_std <- c(
  z_dsst = "DSST",
  z_animal = "Animal fluency",
  z_cerad_immediate = "CERAD immediate recall",
  z_cerad_delayed = "CERAD delayed recall",
  global_cognition_z = "Global cognition z-score"
)

label_low <- c(
  low_dsst = "Low DSST",
  low_animal = "Low animal fluency",
  low_cerad_immediate = "Low CERAD immediate recall",
  low_cerad_delayed = "Low CERAD delayed recall"
)

std_plot_data <- std_linear_results %>%
  mutate(
    outcome_label = label_std[outcome],
    outcome_label = factor(
      outcome_label,
      levels = rev(c(
        "DSST",
        "Animal fluency",
        "CERAD immediate recall",
        "CERAD delayed recall",
        "Global cognition z-score"
      ))
    )
  )

bin_plot_data <- binary_results %>%
  mutate(
    outcome_label = label_low[outcome],
    outcome_label = factor(
      outcome_label,
      levels = rev(c(
        "Low DSST",
        "Low animal fluency",
        "Low CERAD immediate recall",
        "Low CERAD delayed recall"
      ))
    )
  )

beta_min <- min(std_plot_data$lower_95ci, na.rm = TRUE)
beta_max <- max(std_plot_data$upper_95ci, na.rm = TRUE)
beta_pad <- max(0.05, 0.15 * (beta_max - beta_min))

or_min <- min(bin_plot_data$lower_95ci, na.rm = TRUE)
or_max <- max(bin_plot_data$upper_95ci, na.rm = TRUE)

p_beta <- ggplot(std_plot_data, aes(y = outcome_label)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
  geom_segment(
    aes(x = lower_95ci, xend = upper_95ci, yend = outcome_label),
    linewidth = 0.7
  ) +
  geom_point(aes(x = beta), size = 2.3) +
  scale_x_continuous(limits = c(beta_min - beta_pad, beta_max + beta_pad)) +
  labs(
    title = "A. Continuous cognitive performance",
    x = "Standardized beta for CKD phenotype",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 10)
  )

p_or <- ggplot(bin_plot_data, aes(y = outcome_label)) +
  geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.4) +
  geom_segment(
    aes(x = lower_95ci, xend = upper_95ci, yend = outcome_label),
    linewidth = 0.7
  ) +
  geom_point(aes(x = OR), size = 2.3) +
  scale_x_log10(
    limits = c(or_min * 0.85, or_max * 1.15),
    breaks = c(0.75, 1, 1.5, 2, 3)
  ) +
  labs(
    title = "B. Low cognitive performance",
    x = "Odds ratio for CKD phenotype",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 10)
  )

forest_plot <- p_beta + p_or +
  patchwork::plot_layout(ncol = 2, widths = c(1.05, 1))

# Save publication-ready files
ggsave(
  file.path(out_dir, "Figure_S8_NHANES_CKD_cognition_forest.tiff"),
  forest_plot,
  width = 10,
  height = 4.8,
  units = "in",
  dpi = 600,
  compression = "lzw"
)

ggsave(
  file.path(out_dir, "Figure_S8_NHANES_CKD_cognition_forest.png"),
  forest_plot,
  width = 10,
  height = 4.8,
  units = "in",
  dpi = 600
)

print(forest_plot)

# ---- 7. Stroke-exclusion sensitivity correction ----
# In the stroke-exclusion sensitivity analysis, remove stroke from the model
# because the analytic subset has no stroke cases and stroke becomes constant.
covars_m3_no_stroke <- setdiff(covars_m3, "stroke")

sensitivity_no_stroke <- map_dfr(
  outcomes,
  ~ fit_svy_linear_data(
    data_in = analysis_no_stroke,
    outcome = .x,
    exposure = "ckd",
    covars = covars_m3_no_stroke,
    model_name = "Sensitivity: excluding stroke history"
  )
)
