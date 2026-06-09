############################################################
# Supplementary Figure S8
# NHANES 2011-2014: CKD phenotype and cognitive performance
# Standalone version based on saved output files
#
# How to use:
# 1) Put this script in the same folder as:
#    - NHANES_CKD_Cognition_2011_2014.rds or .csv
#    - survey_weighted_regression_ckd_cognition.csv
#    - binary_low_cognition_results.csv
# 2) Open R/RStudio.
# Public repository note: original local working comment translated or removed.
############################################################

# =========================
# 0. Folder setting
# =========================

result_dir_candidates <- c(
  file.path("data", "processed", "nhanes"),
  file.path("..", "..", "data", "processed", "nhanes"),
  getwd()
)
result_dir <- result_dir_candidates[dir.exists(result_dir_candidates)][1]
if (is.na(result_dir)) {
  stop("Processed NHANES result directory was not found.")
}

required_files <- c(
  "survey_weighted_regression_ckd_cognition.csv",
  "binary_low_cognition_results.csv"
)

missing_files <- required_files[!file.exists(file.path(result_dir, required_files))]
if (length(missing_files) > 0) {
  stop(
    paste0(
      "Required files were not found in ", result_dir, ": ",
      paste(missing_files, collapse = ", ")
    )
  )
}

message("Using result_dir: ", result_dir)

# =========================
# 1. Packages
# =========================

packages <- c("readr", "dplyr", "ggplot2", "patchwork", "survey", "tidyr", "purrr")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org", dependencies = TRUE)
  }
}

library(readr)
library(dplyr)
library(ggplot2)
library(patchwork)
library(survey)
library(tidyr)
library(purrr)

options(survey.lonely.psu = "adjust")

# =========================
# 2. Helper functions
# =========================

find_file <- function(dir, filename) {
  exact <- file.path(dir, filename)
  if (file.exists(exact)) return(exact)

  # Allow copies like binary_low_cognition_results(1).csv
  root <- tools::file_path_sans_ext(filename)
  ext  <- tools::file_ext(filename)
  candidates <- list.files(
    dir,
    pattern = paste0("^", root, ".*\\.", ext, "$"),
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(candidates) == 0) {
    stop("Cannot find required file: ", filename, "\nFolder checked: ", dir)
  }

  message("Using file: ", basename(candidates[1]))
  candidates[1]
}

zscore <- function(x) {
  out <- (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE)
  out
}

p_label <- function(p) {
  case_when(
    is.na(p) ~ "",
    p < 0.001 ~ "P < 0.001",
    TRUE ~ paste0("P = ", formatC(p, format = "f", digits = 3))
  )
}

# Extract coefficient robustly.
# If ckd is numeric, coefficient name is "ckd".
# If ckd is factor, coefficient name may be "ckd1".
extract_svy_term <- function(fit, term_preferred = "ckd") {
  cf <- coef(fit)
  vc <- vcov(fit)
  nm <- names(cf)

  term <- term_preferred
  if (!(term %in% nm)) {
    term_candidates <- nm[grepl(paste0("^", term_preferred), nm)]
    if (length(term_candidates) == 0) {
      return(data.frame(
        beta = NA_real_, se = NA_real_,
        lower_95ci = NA_real_, upper_95ci = NA_real_,
        p_value = NA_real_
      ))
    }
    term <- term_candidates[1]
  }

  beta <- cf[term]
  se <- sqrt(diag(vc))[term]
  df <- fit$df.residual
  crit <- qt(0.975, df = df)
  p <- 2 * pt(abs(beta / se), df = df, lower.tail = FALSE)

  data.frame(
    beta = as.numeric(beta),
    se = as.numeric(se),
    lower_95ci = as.numeric(beta - crit * se),
    upper_95ci = as.numeric(beta + crit * se),
    p_value = as.numeric(p)
  )
}

# =========================
# 3. Read existing result CSVs
# =========================

reg_file <- find_file(result_dir, "survey_weighted_regression_ckd_cognition.csv")
bin_file <- find_file(result_dir, "binary_low_cognition_results.csv")

reg_raw <- read_csv(reg_file, show_col_types = FALSE)
bin_raw <- read_csv(bin_file, show_col_types = FALSE)

# Basic check
needed_reg_cols <- c("outcome", "model", "exposure", "beta", "lower_95ci", "upper_95ci", "p_value")
needed_bin_cols <- c("outcome", "OR", "lower_95ci", "upper_95ci", "p_value")

if (!all(needed_reg_cols %in% names(reg_raw))) {
  stop("survey_weighted_regression_ckd_cognition.csv does not contain expected columns.")
}
if (!all(needed_bin_cols %in% names(bin_raw))) {
  stop("binary_low_cognition_results.csv does not contain expected columns.")
}

# =========================
# 4. Try to refit standardized Model 3 from saved analysis data
# =========================
# This is preferred because raw beta values are on different scales:
# DSST, Animal Fluency, CERAD immediate, CERAD delayed, and global cognition
# cannot be compared directly in one forest plot.
#
# If NHANES_CKD_Cognition_2011_2014.rds or .csv is missing,
# the script falls back to raw beta results from the saved CSV.

analysis_rds <- file.path(result_dir, "NHANES_CKD_Cognition_2011_2014.rds")
analysis_csv <- file.path(result_dir, "NHANES_CKD_Cognition_2011_2014_revised.csv")

have_analysis_data <- file.exists(analysis_rds) || file.exists(analysis_csv)

std_linear_results <- NULL
panel_a_xlab <- NULL

if (have_analysis_data) {

  message("Analysis dataset found. Re-fitting Model 3 using standardized cognitive outcomes.")

  if (file.exists(analysis_rds)) {
    analysis_data <- readRDS(analysis_rds)
  } else {
    analysis_data <- read_csv(analysis_csv, show_col_types = FALSE)
  }

  # Make sure variables have appropriate types.
  # Your original Model 3 covariates:
  # age, sex, race/ethnicity, education, PIR, BMI, diabetes, hypertension, smoking, stroke.
  covars_m3 <- c(
    "age",
    "sex",
    "race_ethnicity",
    "education",
    "pir",
    "bmi",
    "diabetes",
    "hypertension",
    "smoking",
    "stroke"
  )

  required_vars <- c(
    "ckd", "WTMEC4YR", "SDMVPSU", "SDMVSTRA",
    "dsst", "animal_fluency", "cerad_immediate", "cerad_delayed",
    "global_cognition_z",
    covars_m3
  )

  missing_vars <- setdiff(required_vars, names(analysis_data))
  if (length(missing_vars) > 0) {
    warning(
      "Analysis dataset is missing variables: ",
      paste(missing_vars, collapse = ", "),
      "\nFalling back to raw beta results from regression CSV."
    )
    have_analysis_data <- FALSE
  } else {

    analysis_data <- analysis_data %>%
      mutate(
        ckd = suppressWarnings(as.numeric(as.character(ckd))),
        sex = factor(sex),
        race_ethnicity = factor(race_ethnicity),
        education = factor(
          education,
          levels = c(
            "<9th grade",
            "9-11th grade",
            "High school/GED",
            "Some college/AA",
            "College graduate or above"
          )
        ),
        smoking = factor(
          smoking,
          levels = c("Never", "Former", "Current")
        ),
        diabetes = suppressWarnings(as.numeric(as.character(diabetes))),
        hypertension = suppressWarnings(as.numeric(as.character(hypertension))),
        stroke = suppressWarnings(as.numeric(as.character(stroke))),

        # Re-standardize all continuous cognitive outcomes so they can share one axis.
        std_dsst = zscore(dsst),
        std_animal_fluency = zscore(animal_fluency),
        std_cerad_immediate = zscore(cerad_immediate),
        std_cerad_delayed = zscore(cerad_delayed),

        # global_cognition_z is already a constructed z-type score in your original code,
        # but re-standardizing it here makes it comparable with the four domain scores.
        std_global_cognition = zscore(global_cognition_z)
      )

    std_outcomes <- c(
      "std_dsst",
      "std_animal_fluency",
      "std_cerad_immediate",
      "std_cerad_delayed",
      "std_global_cognition"
    )

    fit_std_linear <- function(outcome) {
      vars_model <- c(outcome, "ckd", covars_m3, "WTMEC4YR", "SDMVPSU", "SDMVSTRA")

      d <- analysis_data %>%
        filter(if_all(all_of(vars_model), ~ !is.na(.)))

      des <- svydesign(
        id = ~SDMVPSU,
        strata = ~SDMVSTRA,
        weights = ~WTMEC4YR,
        nest = TRUE,
        data = d
      )

      formula_str <- paste(
        outcome,
        "~ ckd +",
        paste(covars_m3, collapse = " + ")
      )

      fit <- svyglm(as.formula(formula_str), design = des)

      out <- extract_svy_term(fit, "ckd")
      out$outcome <- outcome
      out$model <- "Model 3: fully adjusted, standardized outcome"
      out$exposure <- "CKD vs no CKD"
      out$n_unweighted <- nrow(d)
      out
    }

    std_linear_results <- map_dfr(std_outcomes, fit_std_linear) %>%
      select(outcome, model, exposure, beta, se, lower_95ci, upper_95ci, p_value, n_unweighted) %>%
      mutate(
        beta = round(beta, 3),
        se = round(se, 3),
        lower_95ci = round(lower_95ci, 3),
        upper_95ci = round(upper_95ci, 3),
        p_value = signif(p_value, 3)
      )

    write_csv(
      std_linear_results,
      file.path(result_dir, "standardized_linear_model3_results.csv")
    )

    panel_a_xlab <- "Standardized beta for CKD phenotype"
  }
}

# Fallback: use raw beta from existing Model 3 CSV.
if (!have_analysis_data) {
  message("No usable analysis dataset found. Using raw Model 3 beta values from the existing regression CSV.")

  std_linear_results <- reg_raw %>%
    filter(model == "Model 3: fully adjusted") %>%
    mutate(
      exposure = "CKD vs no CKD"
    )

  panel_a_xlab <- "Raw beta for CKD phenotype"
}

# =========================
# 5. Prepare plot data
# =========================

label_linear <- c(
  "std_dsst" = "DSST",
  "std_animal_fluency" = "Animal fluency",
  "std_cerad_immediate" = "CERAD immediate recall",
  "std_cerad_delayed" = "CERAD delayed recall",
  "std_global_cognition" = "Global cognition",

  # fallback raw outcome names
  "dsst" = "DSST",
  "animal_fluency" = "Animal fluency",
  "cerad_immediate" = "CERAD immediate recall",
  "cerad_delayed" = "CERAD delayed recall",
  "global_cognition_z" = "Global cognition"
)

linear_order <- c(
  "DSST",
  "Animal fluency",
  "CERAD immediate recall",
  "CERAD delayed recall",
  "Global cognition"
)

plot_linear <- std_linear_results %>%
  mutate(
    outcome_label = unname(label_linear[outcome]),
    outcome_label = factor(outcome_label, levels = rev(linear_order)),
    estimate_label = paste0(
      sprintf("%.3f", beta),
      " (",
      sprintf("%.3f", lower_95ci),
      ", ",
      sprintf("%.3f", upper_95ci),
      ")"
    ),
    p_text = p_label(p_value)
  ) %>%
  filter(!is.na(outcome_label))

label_binary <- c(
  "low_dsst" = "Low DSST",
  "low_animal" = "Low animal fluency",
  "low_cerad_immediate" = "Low CERAD immediate recall",
  "low_cerad_delayed" = "Low CERAD delayed recall"
)

binary_order <- c(
  "Low DSST",
  "Low animal fluency",
  "Low CERAD immediate recall",
  "Low CERAD delayed recall"
)

plot_binary <- bin_raw %>%
  mutate(
    outcome_label = unname(label_binary[outcome]),
    outcome_label = factor(outcome_label, levels = rev(binary_order)),
    estimate_label = paste0(
      sprintf("%.2f", OR),
      " (",
      sprintf("%.2f", lower_95ci),
      ", ",
      sprintf("%.2f", upper_95ci),
      ")"
    ),
    p_text = p_label(p_value)
  ) %>%
  filter(!is.na(outcome_label))

# =========================
# 6. Draw Figure S8
# =========================

beta_min <- min(plot_linear$lower_95ci, na.rm = TRUE)
beta_max <- max(plot_linear$upper_95ci, na.rm = TRUE)
beta_range <- beta_max - beta_min
beta_pad <- max(0.05, 0.18 * beta_range)

or_min <- min(plot_binary$lower_95ci, na.rm = TRUE)
or_max <- max(plot_binary$upper_95ci, na.rm = TRUE)

p_beta <- ggplot(plot_linear, aes(y = outcome_label)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lower_95ci, xmax = upper_95ci), height = 0.18, linewidth = 0.7) +
  geom_point(aes(x = beta), size = 2.4) +
  scale_x_continuous(limits = c(beta_min - beta_pad, beta_max + beta_pad)) +
  labs(
    title = "A. Continuous cognitive performance",
    x = panel_a_xlab,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 11),
    axis.text.y = element_text(size = 10)
  )

p_or <- ggplot(plot_binary, aes(y = outcome_label)) +
  geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lower_95ci, xmax = upper_95ci), height = 0.18, linewidth = 0.7) +
  geom_point(aes(x = OR), size = 2.4) +
  scale_x_log10(
    limits = c(max(0.5, or_min * 0.85), or_max * 1.15),
    breaks = c(0.75, 1, 1.5, 2, 3),
    minor_breaks = NULL
  ) +
  labs(
    title = "B. Low cognitive performance",
    x = "Odds ratio for CKD phenotype",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 11),
    axis.text.y = element_text(size = 10)
  )

forest_plot <- p_beta + p_or +
  plot_layout(ncol = 2, widths = c(1.05, 1))

# =========================
# 7. Save outputs
# =========================

png_file  <- file.path(result_dir, "Figure_S8_NHANES_CKD_cognition_forest.png")
tiff_file <- file.path(result_dir, "Figure_S8_NHANES_CKD_cognition_forest.tiff")
pdf_file  <- file.path(result_dir, "Figure_S8_NHANES_CKD_cognition_forest.pdf")

ggsave(png_file, forest_plot, width = 10, height = 4.8, units = "in", dpi = 600)
ggsave(tiff_file, forest_plot, width = 10, height = 4.8, units = "in", dpi = 600, compression = "lzw")
ggsave(pdf_file, forest_plot, width = 10, height = 4.8, units = "in")

print(forest_plot)

message("\nDone. Generated files:")
message("1) ", png_file)
message("2) ", tiff_file)
message("3) ", pdf_file)
if (file.exists(file.path(result_dir, "standardized_linear_model3_results.csv"))) {
  message("4) ", file.path(result_dir, "standardized_linear_model3_results.csv"))
}

############################################################
# Suggested figure legend:
#
# Figure S8. External NHANES triangulation of CKD phenotype
# and cognitive performance. Panel A shows survey-weighted
# Model 3 associations between CKD phenotype and continuous
# cognitive performance. When the analysis dataset was available,
# outcomes were standardized before modeling. Panel B shows
# survey-weighted odds ratios for low cognitive performance.
# Model 3 adjusted for age, sex, race/ethnicity, educational
# attainment, family poverty-to-income ratio, body mass index,
# diabetes, hypertension, smoking status, and self-reported
# history of stroke. CKD phenotype was defined using single-visit
# eGFR <60 mL/min/1.73 m^2 and/or UACR >=30 mg/g.
############################################################
