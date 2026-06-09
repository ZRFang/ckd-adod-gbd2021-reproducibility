############################################################
# NHANES 2011-2014 CKD-cognition analysis: revised full code
# Purpose: reproduce the NHANES triangulation analyses for the manuscript
# Key revisions vs earlier scripts:
#   1) DSST score 77 is retained as a valid score; cognitive variables are
#      cleaned using variable-specific valid ranges.
#   2) CKD-negative status requires BOTH eGFR >=60 and UACR <30; participants
#      with one negative kidney marker and the other missing are indeterminate.
#   3) eGFR uses the 2021 CKD-EPI race-free creatinine equation.
#   4) Four-year MEC weights are WTMEC2YR / 2 for combined 2011-2014 cycles.
#   5) Domain z-scores and global cognition are constructed with survey weights;
#      global cognition requires at least 3 valid cognitive domains.
#   6) Low cognitive performance uses survey-weighted lowest-quartile cutoffs.
#   7) Model 3 P values are accompanied by BH-FDR q values.
#   8) Sensitivity analyses include eGFR per 10-unit higher, low eGFR,
#      albuminuria, CKD requiring both kidney markers, and exclusion of stroke.
#   9) Supplementary Figure S8 and publication-ready CSV tables are generated.
############################################################

# ==========================================================
# 0. Folder settings
# ==========================================================

# Resolve NHANES raw files from the repository structure.
raw_dir_candidates <- c(
  file.path("data", "raw_public", "nhanes_xpt"),
  file.path("..", "..", "data", "raw_public", "nhanes_xpt")
)
raw_dir <- raw_dir_candidates[dir.exists(raw_dir_candidates)][1]
if (is.na(raw_dir)) {
  stop("NHANES raw XPT directory was not found. Run this script from the repository root or code/nhanes.")
}

# Output folder
out_dir_candidates <- c(
  file.path("data", "processed", "nhanes_rerun"),
  file.path("..", "..", "data", "processed", "nhanes_rerun")
)
out_dir <- out_dir_candidates[dir.exists(dirname(out_dir_candidates))][1]
if (is.na(out_dir)) {
  out_dir <- file.path("data", "processed", "nhanes_rerun")
}
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ==========================================================
# 1. Install and load packages
# ==========================================================

packages <- c(
  "haven", "dplyr", "tidyr", "purrr", "survey", "readr",
  "broom", "stringr", "ggplot2", "patchwork"
)

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org", dependencies = TRUE)
  }
}

for (p in packages) {
  library(p, character.only = TRUE)
}

options(survey.lonely.psu = "adjust")

# ==========================================================
# 2. Helper functions
# ==========================================================

find_xpt <- function(prefix) {
  files <- list.files(
    raw_dir,
    pattern = paste0("^", prefix, ".*\\.xpt$"),
    full.names = TRUE,
    ignore.case = TRUE
  )
  if (length(files) == 0) {
    stop(
      "Cannot find file starting with: ", prefix,
      "\nPlease check whether the file exists in: ", raw_dir
    )
  }
  if (length(files) > 1) {
    message("Multiple files found for ", prefix, ". Using: ", basename(files[1]))
  }
  files[1]
}

read_xpt_prefix <- function(prefix) {
  f <- find_xpt(prefix)
  message("Reading: ", basename(f))
  dat <- haven::read_xpt(f)
  dat <- haven::zap_labels(dat)
  as.data.frame(dat)
}

keep_vars <- function(dat, vars) {
  for (v in vars) {
    if (!(v %in% names(dat))) dat[[v]] <- NA
  }
  dat[, vars, drop = FALSE]
}

row_mean_existing <- function(dat, vars) {
  for (v in vars) {
    if (!(v %in% names(dat))) dat[[v]] <- NA
  }
  m <- as.matrix(dat[, vars, drop = FALSE])
  out <- rowMeans(m, na.rm = TRUE)
  out[is.nan(out)] <- NA_real_
  out
}

# Variable-specific cognitive score cleaning.
# Do NOT use generic recoding such as 77/99 -> missing for DSST, because 77 is a valid DSST score.
valid_score <- function(x, min_val = 0, max_val = Inf) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(!is.na(x) & x >= min_val & x <= max_val, x, NA_real_)
}

wtd_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (sum(ok) == 0) return(NA_real_)
  sum(w[ok] * x[ok]) / sum(w[ok])
}

wtd_sd <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (sum(ok) <= 1) return(NA_real_)
  m <- wtd_mean(x[ok], w[ok])
  sqrt(sum(w[ok] * (x[ok] - m)^2) / sum(w[ok]))
}

weighted_zscore <- function(x, w) {
  m <- wtd_mean(x, w)
  s <- wtd_sd(x, w)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - m) / s
}

# Extract a numeric value robustly from svyquantile outputs across survey package versions.
get_svy_quantile <- function(varname, data, prob = 0.25) {
  d <- data %>%
    dplyr::filter(
      !is.na(.data[[varname]]),
      !is.na(WTMEC4YR), WTMEC4YR > 0,
      !is.na(SDMVPSU), !is.na(SDMVSTRA)
    )

  des <- survey::svydesign(
    id = ~SDMVPSU,
    strata = ~SDMVSTRA,
    weights = ~WTMEC4YR,
    nest = TRUE,
    data = d
  )

  q <- survey::svyquantile(
    as.formula(paste0("~", varname)),
    design = des,
    quantiles = prob,
    na.rm = TRUE,
    ci = FALSE
  )

  val <- tryCatch(
    suppressWarnings(as.numeric(q)),
    error = function(e) numeric(0)
  )
  if (length(val) == 0 || all(is.na(val))) {
    val <- tryCatch(
      suppressWarnings(as.numeric(q[[1]])),
      error = function(e) numeric(0)
    )
  }
  if (length(val) == 0 || all(is.na(val))) {
    stop("Could not extract survey-weighted quantile for variable: ", varname)
  }
  val[1]
}

p_label <- function(p) {
  dplyr::case_when(
    is.na(p) ~ "",
    p < 0.001 ~ "<0.001",
    TRUE ~ formatC(p, format = "f", digits = 3)
  )
}

num_label <- function(x, digits = 2) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

ci_label <- function(lo, hi, digits = 2) {
  paste0(num_label(lo, digits), " to ", num_label(hi, digits))
}

# ==========================================================
# 3. Read and merge one NHANES cycle
# ==========================================================

read_cycle <- function(suffix, cycle_name) {
  demo <- read_xpt_prefix(paste0("DEMO_", suffix)) %>%
    keep_vars(c(
      "SEQN", "SDDSRVYR", "RIDSTATR", "RIDAGEYR", "RIAGENDR",
      "RIDRETH1", "RIDRETH3", "DMDEDUC2", "INDFMPIR",
      "WTMEC2YR", "SDMVPSU", "SDMVSTRA"
    ))

  cfq <- read_xpt_prefix(paste0("CFQ_", suffix)) %>%
    keep_vars(c(
      "SEQN", "CFASTAT", "CFDCCS", "CFDAPP", "CFDDPP",
      "CFDCST1", "CFDCST2", "CFDCST3", "CFDCSR", "CFDAST", "CFDDS"
    ))

  bio <- read_xpt_prefix(paste0("BIOPRO_", suffix)) %>%
    keep_vars(c("SEQN", "LBXSCR", "LBDSCRSI"))

  alb <- read_xpt_prefix(paste0("ALB_CR_", suffix)) %>%
    keep_vars(c("SEQN", "URXUMA", "URXUMS", "URXUCR", "URXCRS", "URDACT"))

  bmx <- read_xpt_prefix(paste0("BMX_", suffix)) %>%
    keep_vars(c("SEQN", "BMXBMI"))

  bpx <- read_xpt_prefix(paste0("BPX_", suffix)) %>%
    keep_vars(c(
      "SEQN", "BPXSY1", "BPXSY2", "BPXSY3", "BPXSY4",
      "BPXDI1", "BPXDI2", "BPXDI3", "BPXDI4"
    ))

  bpq <- read_xpt_prefix(paste0("BPQ_", suffix)) %>%
    keep_vars(c("SEQN", "BPQ020", "BPQ040A", "BPQ050A"))

  diq <- read_xpt_prefix(paste0("DIQ_", suffix)) %>%
    keep_vars(c("SEQN", "DIQ010"))

  smq <- read_xpt_prefix(paste0("SMQ_", suffix)) %>%
    keep_vars(c("SEQN", "SMQ020", "SMQ040"))

  mcq <- read_xpt_prefix(paste0("MCQ_", suffix)) %>%
    keep_vars(c("SEQN", "MCQ160F"))

  demo %>%
    left_join(cfq, by = "SEQN") %>%
    left_join(bio, by = "SEQN") %>%
    left_join(alb, by = "SEQN") %>%
    left_join(bmx, by = "SEQN") %>%
    left_join(bpx, by = "SEQN") %>%
    left_join(bpq, by = "SEQN") %>%
    left_join(diq, by = "SEQN") %>%
    left_join(smq, by = "SEQN") %>%
    left_join(mcq, by = "SEQN") %>%
    mutate(cycle = cycle_name)
}

nhanes_G <- read_cycle("G", "2011-2012")
nhanes_H <- read_cycle("H", "2013-2014")
nhanes_raw <- bind_rows(nhanes_G, nhanes_H)

write_csv(nhanes_raw, file.path(out_dir, "NHANES_2011_2014_raw_merged.csv"))

# ==========================================================
# 4. Derive demographic, kidney, clinical, and cognitive variables
# ==========================================================

nhanes <- nhanes_raw %>%
  mutate(
    # Four-year MEC weight for two combined 2-year cycles.
    WTMEC4YR = WTMEC2YR / 2,

    age = RIDAGEYR,  # Public-use age is top-coded at 80 years in older adults.

    sex = case_when(
      RIAGENDR == 1 ~ "Male",
      RIAGENDR == 2 ~ "Female",
      TRUE ~ NA_character_
    ),
    female = case_when(
      RIAGENDR == 2 ~ 1,
      RIAGENDR == 1 ~ 0,
      TRUE ~ NA_real_
    ),

    race_ethnicity = case_when(
      RIDRETH3 == 1 ~ "Mexican American",
      RIDRETH3 == 2 ~ "Other Hispanic",
      RIDRETH3 == 3 ~ "Non-Hispanic White",
      RIDRETH3 == 4 ~ "Non-Hispanic Black",
      RIDRETH3 == 6 ~ "Non-Hispanic Asian",
      RIDRETH3 == 7 ~ "Other/Multi-Racial",
      TRUE ~ NA_character_
    ),

    education = case_when(
      DMDEDUC2 == 1 ~ "<9th grade",
      DMDEDUC2 == 2 ~ "9-11th grade",
      DMDEDUC2 == 3 ~ "High school/GED",
      DMDEDUC2 == 4 ~ "Some college/AA",
      DMDEDUC2 == 5 ~ "College graduate or above",
      TRUE ~ NA_character_
    ),

    pir = INDFMPIR,
    bmi = BMXBMI,

    # Serum creatinine in mg/dL.
    serum_creatinine = LBXSCR,

    # UACR in mg/g. Prefer NHANES-derived URDACT; fallback formula uses
    # urine albumin (ug/mL) / urine creatinine (mg/dL) * 100 = mg/g.
    uacr = case_when(
      !is.na(URDACT) ~ URDACT,
      is.na(URDACT) & !is.na(URXUMA) & !is.na(URXUCR) & URXUCR > 0 ~ URXUMA / URXUCR * 100,
      TRUE ~ NA_real_
    )
  )

# ---- Kidney phenotype: 2021 CKD-EPI race-free creatinine equation ----
nhanes <- nhanes %>%
  mutate(
    kappa = case_when(
      female == 1 ~ 0.7,
      female == 0 ~ 0.9,
      TRUE ~ NA_real_
    ),
    alpha = case_when(
      female == 1 ~ -0.241,
      female == 0 ~ -0.302,
      TRUE ~ NA_real_
    ),
    egfr = case_when(
      !is.na(serum_creatinine) & !is.na(kappa) & !is.na(alpha) & !is.na(age) ~
        142 *
        (pmin(serum_creatinine / kappa, 1) ^ alpha) *
        (pmax(serum_creatinine / kappa, 1) ^ (-1.200)) *
        (0.9938 ^ age) *
        ifelse(female == 1, 1.012, 1),
      TRUE ~ NA_real_
    ),

    low_egfr = case_when(
      !is.na(egfr) & egfr < 60 ~ 1,
      !is.na(egfr) & egfr >= 60 ~ 0,
      TRUE ~ NA_real_
    ),
    albuminuria = case_when(
      !is.na(uacr) & uacr >= 30 ~ 1,
      !is.na(uacr) & uacr < 30 ~ 0,
      TRUE ~ NA_real_
    ),

    # Primary single-visit CKD phenotype.
    # Positive if either marker is positive; negative only if both markers are negative.
    ckd = case_when(
      low_egfr == 1 | albuminuria == 1 ~ 1,
      low_egfr == 0 & albuminuria == 0 ~ 0,
      TRUE ~ NA_real_
    ),

    # Sensitivity definition requiring both kidney markers to be measured.
    ckd_both_measured = case_when(
      !is.na(low_egfr) & !is.na(albuminuria) & (low_egfr == 1 | albuminuria == 1) ~ 1,
      !is.na(low_egfr) & !is.na(albuminuria) & low_egfr == 0 & albuminuria == 0 ~ 0,
      TRUE ~ NA_real_
    ),

    # For comparison only: previous less conservative definition.
    ckd_any_marker_previous = case_when(
      low_egfr == 1 | albuminuria == 1 ~ 1,
      (!is.na(low_egfr) | !is.na(albuminuria)) ~ 0,
      TRUE ~ NA_real_
    ),

    egfr10 = egfr / 10
  )

# ---- Blood pressure, diabetes, smoking, stroke ----
nhanes$mean_sbp_2to4 <- row_mean_existing(nhanes, c("BPXSY2", "BPXSY3", "BPXSY4"))
nhanes$mean_dbp_2to4 <- row_mean_existing(nhanes, c("BPXDI2", "BPXDI3", "BPXDI4"))
nhanes$mean_sbp_all  <- row_mean_existing(nhanes, c("BPXSY1", "BPXSY2", "BPXSY3", "BPXSY4"))
nhanes$mean_dbp_all  <- row_mean_existing(nhanes, c("BPXDI1", "BPXDI2", "BPXDI3", "BPXDI4"))

nhanes <- nhanes %>%
  mutate(
    mean_sbp = ifelse(!is.na(mean_sbp_2to4), mean_sbp_2to4, mean_sbp_all),
    mean_dbp = ifelse(!is.na(mean_dbp_2to4), mean_dbp_2to4, mean_dbp_all),

    bp_told = case_when(
      BPQ020 == 1 ~ 1,
      BPQ020 == 2 ~ 0,
      TRUE ~ NA_real_
    ),
    bp_med = case_when(
      BPQ040A == 1 | BPQ050A == 1 ~ 1,
      BPQ020 == 2 ~ 0,
      BPQ040A == 2 | BPQ050A == 2 ~ 0,
      TRUE ~ NA_real_
    ),
    hypertension = case_when(
      bp_told == 1 | bp_med == 1 | mean_sbp >= 130 | mean_dbp >= 80 ~ 1,
      !is.na(bp_told) | !is.na(bp_med) | !is.na(mean_sbp) | !is.na(mean_dbp) ~ 0,
      TRUE ~ NA_real_
    ),

    diabetes = case_when(
      DIQ010 == 1 ~ 1,
      DIQ010 %in% c(2, 3) ~ 0,
      TRUE ~ NA_real_
    ),

    smoking = case_when(
      SMQ020 == 2 ~ "Never",
      SMQ020 == 1 & SMQ040 %in% c(1, 2) ~ "Current",
      SMQ020 == 1 & SMQ040 == 3 ~ "Former",
      TRUE ~ NA_character_
    ),

    stroke = case_when(
      MCQ160F == 1 ~ 1,
      MCQ160F == 2 ~ 0,
      TRUE ~ NA_real_
    )
  )

# ---- Cognitive outcomes ----
nhanes <- nhanes %>%
  mutate(
    cerad_trial1 = valid_score(CFDCST1, 0, 10),
    cerad_trial2 = valid_score(CFDCST2, 0, 10),
    cerad_trial3 = valid_score(CFDCST3, 0, 10),
    cerad_immediate = case_when(
      !is.na(cerad_trial1) & !is.na(cerad_trial2) & !is.na(cerad_trial3) ~
        cerad_trial1 + cerad_trial2 + cerad_trial3,
      TRUE ~ NA_real_
    ),
    cerad_delayed = valid_score(CFDCSR, 0, 10),
    animal_fluency = valid_score(CFDAST, 0, 60),
    dsst = valid_score(CFDDS, 0, 105)
  )

# ==========================================================
# 5. Restrict to adults aged >=60 years and construct z-scores
# ==========================================================

analysis_data <- nhanes %>%
  filter(
    age >= 60,
    RIDSTATR == 2,
    !is.na(WTMEC4YR), WTMEC4YR > 0,
    !is.na(SDMVPSU), !is.na(SDMVSTRA)
  ) %>%
  mutate(
    sex = factor(sex, levels = c("Female", "Male")),
    race_ethnicity = factor(race_ethnicity),
    education = factor(
      education,
      levels = c("<9th grade", "9-11th grade", "High school/GED", "Some college/AA", "College graduate or above")
    ),
    smoking = factor(smoking, levels = c("Never", "Former", "Current")),
    ckd = as.numeric(ckd),
    ckd_both_measured = as.numeric(ckd_both_measured),
    low_egfr = as.numeric(low_egfr),
    albuminuria = as.numeric(albuminuria),
    diabetes = as.numeric(diabetes),
    hypertension = as.numeric(hypertension),
    stroke = as.numeric(stroke)
  )

# Weighted domain z-scores. These use the analytic sample weights.
analysis_data <- analysis_data %>%
  mutate(
    z_dsst = weighted_zscore(dsst, WTMEC4YR),
    z_animal = weighted_zscore(animal_fluency, WTMEC4YR),
    z_cerad_immediate = weighted_zscore(cerad_immediate, WTMEC4YR),
    z_cerad_delayed = weighted_zscore(cerad_delayed, WTMEC4YR),
    n_cog_domains = rowSums(!is.na(cbind(z_dsst, z_animal, z_cerad_immediate, z_cerad_delayed))),
    global_cognition_raw = ifelse(
      n_cog_domains >= 3,
      rowMeans(cbind(z_dsst, z_animal, z_cerad_immediate, z_cerad_delayed), na.rm = TRUE),
      NA_real_
    )
  ) %>%
  mutate(
    global_cognition_z = weighted_zscore(global_cognition_raw, WTMEC4YR)
  )

# Weighted lowest-quartile cutoffs for binary low cognitive performance.
q25_dsst <- get_svy_quantile("dsst", analysis_data, 0.25)
q25_animal <- get_svy_quantile("animal_fluency", analysis_data, 0.25)
q25_cerad_immediate <- get_svy_quantile("cerad_immediate", analysis_data, 0.25)
q25_cerad_delayed <- get_svy_quantile("cerad_delayed", analysis_data, 0.25)

cognitive_cutoffs <- tibble::tibble(
  outcome = c("DSST", "Animal Fluency", "CERAD immediate recall", "CERAD delayed recall"),
  variable = c("dsst", "animal_fluency", "cerad_immediate", "cerad_delayed"),
  weighted_q25_cutoff = c(q25_dsst, q25_animal, q25_cerad_immediate, q25_cerad_delayed)
)
write_csv(cognitive_cutoffs, file.path(out_dir, "NHANES_weighted_low_cognition_cutoffs.csv"))

analysis_data <- analysis_data %>%
  mutate(
    low_dsst = ifelse(!is.na(dsst), as.numeric(dsst <= q25_dsst), NA_real_),
    low_animal = ifelse(!is.na(animal_fluency), as.numeric(animal_fluency <= q25_animal), NA_real_),
    low_cerad_immediate = ifelse(!is.na(cerad_immediate), as.numeric(cerad_immediate <= q25_cerad_immediate), NA_real_),
    low_cerad_delayed = ifelse(!is.na(cerad_delayed), as.numeric(cerad_delayed <= q25_cerad_delayed), NA_real_)
  )

# Diagnostics: useful for manuscript supplement or reviewer response.
diagnostics <- tibble::tibble(
  item = c(
    "Adults aged >=60 with MEC weights/design variables",
    "Original CFDDS == 77 among analysis sample",
    "DSST non-missing after revised cleaning",
    "CKD phenotype non-missing, primary definition",
    "CKD phenotype positive, primary definition",
    "CKD phenotype negative, primary definition",
    "Indeterminate CKD phenotype, primary definition",
    "CKD phenotype non-missing, both kidney markers measured definition",
    "Participants with >=3 valid cognitive domains",
    "Participants with global cognition z-score"
  ),
  value = c(
    nrow(analysis_data),
    sum(analysis_data$CFDDS == 77, na.rm = TRUE),
    sum(!is.na(analysis_data$dsst)),
    sum(!is.na(analysis_data$ckd)),
    sum(analysis_data$ckd == 1, na.rm = TRUE),
    sum(analysis_data$ckd == 0, na.rm = TRUE),
    sum(is.na(analysis_data$ckd)),
    sum(!is.na(analysis_data$ckd_both_measured)),
    sum(analysis_data$n_cog_domains >= 3, na.rm = TRUE),
    sum(!is.na(analysis_data$global_cognition_z))
  )
)
write_csv(diagnostics, file.path(out_dir, "NHANES_revision_diagnostics.csv"))

write_csv(analysis_data, file.path(out_dir, "NHANES_CKD_Cognition_2011_2014_revised.csv"))
saveRDS(analysis_data, file.path(out_dir, "NHANES_CKD_Cognition_2011_2014_revised.rds"))

message("\nCleaned analysis sample prepared.")
print(diagnostics)
print(cognitive_cutoffs)

# ==========================================================
# 6. Survey design and descriptive weighted means
# ==========================================================

design_all <- svydesign(
  id = ~SDMVPSU,
  strata = ~SDMVSTRA,
  weights = ~WTMEC4YR,
  nest = TRUE,
  data = analysis_data
)

ckd_prev <- svymean(~ckd, design_all, na.rm = TRUE)
print(ckd_prev)

outcomes <- c("dsst", "animal_fluency", "cerad_immediate", "cerad_delayed", "global_cognition_z")
outcome_labels <- c(
  dsst = "Digit Symbol Substitution Test",
  animal_fluency = "Animal Fluency",
  cerad_immediate = "CERAD immediate recall",
  cerad_delayed = "CERAD delayed recall",
  global_cognition_z = "Global cognition z-score",
  z_dsst = "DSST z-score",
  z_animal = "Animal Fluency z-score",
  z_cerad_immediate = "CERAD immediate recall z-score",
  z_cerad_delayed = "CERAD delayed recall z-score"
)

get_weighted_means_by_ckd <- function(outcome) {
  d <- analysis_data %>% filter(!is.na(.data[[outcome]]), !is.na(ckd))
  des <- svydesign(id = ~SDMVPSU, strata = ~SDMVSTRA, weights = ~WTMEC4YR, nest = TRUE, data = d)
  f <- as.formula(paste0("~", outcome))
  out <- svyby(f, ~ckd, des, svymean, na.rm = TRUE, vartype = c("se", "ci"))
  out <- as.data.frame(out)
  value_col <- outcome
  out %>%
    transmute(
      outcome = outcome,
      outcome_label = outcome_labels[outcome],
      ckd = as.numeric(ckd),
      mean = .data[[value_col]],
      se = se,
      lower_95ci = ci_l,
      upper_95ci = ci_u,
      n_unweighted = as.integer(table(d$ckd)[as.character(ckd)])
    )
}

weighted_means <- map_dfr(outcomes, get_weighted_means_by_ckd)
write_csv(weighted_means, file.path(out_dir, "weighted_cognitive_means_by_ckd.csv"))

weighted_means_publication <- weighted_means %>%
  mutate(
    CKD_status = ifelse(ckd == 1, "CKD phenotype", "No CKD phenotype"),
    `Weighted mean` = num_label(mean, 2),
    SE = num_label(se, 2),
    `95% CI` = ci_label(lower_95ci, upper_95ci, 2)
  ) %>%
  select(
    `Cognitive outcome` = outcome_label,
    `CKD status` = CKD_status,
    `Weighted mean`, SE, `95% CI`, `Unweighted n` = n_unweighted
  )
write_csv(weighted_means_publication, file.path(out_dir, "TableS11_weighted_cognitive_means_publication.csv"))

# ==========================================================
# 7. Model helper functions
# ==========================================================

covars_m1 <- c("age", "sex")
covars_m2 <- c("age", "sex", "race_ethnicity", "education", "pir")
covars_m3 <- c("age", "sex", "race_ethnicity", "education", "pir", "bmi", "diabetes", "hypertension", "smoking", "stroke")
covars_m3_no_stroke <- setdiff(covars_m3, "stroke")

extract_term_result <- function(fit, exposure, outcome, model_name, n_unweighted) {
  cf <- coef(fit)
  vc <- vcov(fit)
  nm <- names(cf)

  term <- exposure
  if (!(term %in% nm)) {
    candidates <- nm[grepl(paste0("^", exposure), nm)]
    if (length(candidates) == 0) {
      return(data.frame(
        outcome = outcome, model = model_name, exposure = exposure,
        beta = NA_real_, se = NA_real_, lower_95ci = NA_real_, upper_95ci = NA_real_,
        p_value = NA_real_, n_unweighted = n_unweighted
      ))
    }
    term <- candidates[1]
  }

  beta <- cf[term]
  se <- sqrt(diag(vc))[term]
  df <- fit$df.residual
  crit <- qt(0.975, df = df)
  p <- 2 * pt(abs(beta / se), df = df, lower.tail = FALSE)

  data.frame(
    outcome = outcome,
    model = model_name,
    exposure = exposure,
    beta = as.numeric(beta),
    se = as.numeric(se),
    lower_95ci = as.numeric(beta - crit * se),
    upper_95ci = as.numeric(beta + crit * se),
    p_value = as.numeric(p),
    n_unweighted = n_unweighted
  )
}

fit_svy_linear_data <- function(data_in, outcome, exposure, covars, model_name) {
  vars_model <- c(outcome, exposure, covars, "WTMEC4YR", "SDMVPSU", "SDMVSTRA")
  d <- data_in %>% filter(if_all(all_of(vars_model), ~ !is.na(.)))

  if (nrow(d) < 100) warning("Small sample size for ", outcome, " - ", model_name)

  des <- svydesign(id = ~SDMVPSU, strata = ~SDMVSTRA, weights = ~WTMEC4YR, nest = TRUE, data = d)
  formula_str <- paste(outcome, "~", exposure, "+", paste(covars, collapse = " + "))
  fit <- svyglm(as.formula(formula_str), design = des)

  extract_term_result(fit, exposure, outcome, model_name, nrow(d))
}

fit_svy_linear <- function(outcome, exposure, covars, model_name) {
  fit_svy_linear_data(analysis_data, outcome, exposure, covars, model_name)
}

fit_svy_logistic_data <- function(data_in, outcome, exposure, covars, model_name) {
  vars_model <- c(outcome, exposure, covars, "WTMEC4YR", "SDMVPSU", "SDMVSTRA")
  d <- data_in %>% filter(if_all(all_of(vars_model), ~ !is.na(.)))

  des <- svydesign(id = ~SDMVPSU, strata = ~SDMVSTRA, weights = ~WTMEC4YR, nest = TRUE, data = d)
  formula_str <- paste(outcome, "~", exposure, "+", paste(covars, collapse = " + "))
  fit <- svyglm(as.formula(formula_str), design = des, family = quasibinomial())

  lin <- extract_term_result(fit, exposure, outcome, model_name, nrow(d))
  lin %>%
    transmute(
      outcome = outcome,
      model = model_name,
      exposure = exposure,
      OR = exp(beta),
      lower_95ci = exp(lower_95ci),
      upper_95ci = exp(upper_95ci),
      p_value = p_value,
      n_unweighted = n_unweighted
    )
}

add_fdr_by_model <- function(df) {
  df %>%
    group_by(model) %>%
    mutate(q_value = p.adjust(p_value, method = "BH")) %>%
    ungroup()
}

# ==========================================================
# 8. Main survey-weighted linear regression
# ==========================================================

regression_results <- bind_rows(
  map_dfr(outcomes, ~ fit_svy_linear(.x, "ckd", covars_m1, "Model 1: age + sex")),
  map_dfr(outcomes, ~ fit_svy_linear(.x, "ckd", covars_m2, "Model 2: + race/education/income")),
  map_dfr(outcomes, ~ fit_svy_linear(.x, "ckd", covars_m3, "Model 3: fully adjusted"))
) %>%
  add_fdr_by_model()

write_csv(regression_results, file.path(out_dir, "survey_weighted_regression_ckd_cognition.csv"))

regression_results_publication <- regression_results %>%
  mutate(
    outcome_label = outcome_labels[outcome],
    beta_fmt = num_label(beta, 2),
    se_fmt = num_label(se, 2),
    ci_fmt = ci_label(lower_95ci, upper_95ci, 2),
    p_fmt = p_label(p_value),
    q_fmt = p_label(q_value)
  ) %>%
  select(
    `Cognitive outcome` = outcome_label,
    Model = model,
    Exposure = exposure,
    beta = beta_fmt,
    SE = se_fmt,
    `95% CI` = ci_fmt,
    `Nominal P value` = p_fmt,
    `FDR q value` = q_fmt,
    `Unweighted n` = n_unweighted
  )
write_csv(regression_results_publication, file.path(out_dir, "Table4_all_models_publication.csv"))

Table4_model3 <- regression_results_publication %>%
  filter(Model == "Model 3: fully adjusted")
write_csv(Table4_model3, file.path(out_dir, "Table4_Model3_main_linear_publication.csv"))

# ==========================================================
# 9. Sensitivity analyses
# ==========================================================

sensitivity_egfr10 <- map_dfr(
  outcomes,
  ~ fit_svy_linear(
    outcome = .x,
    exposure = "egfr10",
    covars = covars_m3,
    model_name = "Sensitivity: eGFR per 10 mL/min/1.73 m2 higher, fully adjusted"
  )
)

sensitivity_low_egfr <- map_dfr(
  outcomes,
  ~ fit_svy_linear(
    outcome = .x,
    exposure = "low_egfr",
    covars = covars_m3,
    model_name = "Sensitivity: eGFR <60 mL/min/1.73 m2, fully adjusted"
  )
)

sensitivity_albuminuria <- map_dfr(
  outcomes,
  ~ fit_svy_linear(
    outcome = .x,
    exposure = "albuminuria",
    covars = covars_m3,
    model_name = "Sensitivity: UACR >=30 mg/g, fully adjusted"
  )
)

sensitivity_ckd_both <- map_dfr(
  outcomes,
  ~ fit_svy_linear(
    outcome = .x,
    exposure = "ckd_both_measured",
    covars = covars_m3,
    model_name = "Sensitivity: CKD phenotype requiring both kidney markers measured"
  )
)

analysis_no_stroke <- analysis_data %>% filter(stroke == 0)

sensitivity_no_stroke <- map_dfr(
  outcomes,
  ~ fit_svy_linear_data(
    data_in = analysis_no_stroke,
    outcome = .x,
    exposure = "ckd",
    covars = covars_m3_no_stroke,
    model_name = "Sensitivity: excluding participants with self-reported stroke history"
  )
)

sensitivity_results <- bind_rows(
  sensitivity_egfr10,
  sensitivity_low_egfr,
  sensitivity_albuminuria,
  sensitivity_ckd_both,
  sensitivity_no_stroke
) %>%
  add_fdr_by_model()

write_csv(sensitivity_results, file.path(out_dir, "sensitivity_results_ckd_cognition.csv"))

sensitivity_results_publication <- sensitivity_results %>%
  mutate(
    outcome_label = outcome_labels[outcome],
    exposure_label = case_when(
      exposure == "egfr10" ~ "eGFR per 10 mL/min/1.73 m2 higher",
      exposure == "low_egfr" ~ "eGFR <60 mL/min/1.73 m2",
      exposure == "albuminuria" ~ "UACR >=30 mg/g",
      exposure == "ckd_both_measured" ~ "CKD vs no CKD, both kidney markers measured",
      exposure == "ckd" ~ "CKD vs no CKD",
      TRUE ~ exposure
    ),
    beta_fmt = num_label(beta, 2),
    se_fmt = num_label(se, 2),
    ci_fmt = ci_label(lower_95ci, upper_95ci, 2),
    p_fmt = p_label(p_value),
    q_fmt = p_label(q_value)
  ) %>%
  select(
    `Cognitive outcome` = outcome_label,
    `Sensitivity analysis` = model,
    Exposure = exposure_label,
    beta = beta_fmt,
    SE = se_fmt,
    `95% CI` = ci_fmt,
    `Nominal P value` = p_fmt,
    `FDR q value` = q_fmt,
    `Unweighted n` = n_unweighted
  )
write_csv(sensitivity_results_publication, file.path(out_dir, "TableS12_sensitivity_publication.csv"))

# ==========================================================
# 10. Secondary binary low-cognition analyses
# ==========================================================

binary_outcomes <- c("low_dsst", "low_animal", "low_cerad_immediate", "low_cerad_delayed")
binary_labels <- c(
  low_dsst = "Low DSST",
  low_animal = "Low Animal Fluency",
  low_cerad_immediate = "Low CERAD immediate recall",
  low_cerad_delayed = "Low CERAD delayed recall"
)

binary_results <- map_dfr(
  binary_outcomes,
  ~ fit_svy_logistic_data(
    data_in = analysis_data,
    outcome = .x,
    exposure = "ckd",
    covars = covars_m3,
    model_name = "Model 3: fully adjusted logistic model"
  )
) %>%
  add_fdr_by_model()

write_csv(binary_results, file.path(out_dir, "binary_low_cognition_results.csv"))

binary_results_publication <- binary_results %>%
  mutate(
    outcome_label = binary_labels[outcome],
    OR_fmt = num_label(OR, 2),
    ci_fmt = ci_label(lower_95ci, upper_95ci, 2),
    p_fmt = p_label(p_value),
    q_fmt = p_label(q_value)
  ) %>%
  select(
    `Binary outcome` = outcome_label,
    Model = model,
    Exposure = exposure,
    OR = OR_fmt,
    `95% CI` = ci_fmt,
    `Nominal P value` = p_fmt,
    `FDR q value` = q_fmt,
    `Unweighted n` = n_unweighted
  )
write_csv(binary_results_publication, file.path(out_dir, "TableS13_binary_low_cognition_publication.csv"))

# ==========================================================
# 11. Standardized Model 3 results and Supplementary Figure S8
# ==========================================================

std_outcomes <- c("z_dsst", "z_animal", "z_cerad_immediate", "z_cerad_delayed", "global_cognition_z")
std_labels <- c(
  z_dsst = "DSST",
  z_animal = "Animal Fluency",
  z_cerad_immediate = "CERAD immediate recall",
  z_cerad_delayed = "CERAD delayed recall",
  global_cognition_z = "Global cognition z-score"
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
  add_fdr_by_model()

write_csv(std_linear_results, file.path(out_dir, "standardized_linear_model3_results.csv"))

std_plot_data <- std_linear_results %>%
  mutate(
    outcome_label = std_labels[outcome],
    outcome_label = factor(
      outcome_label,
      levels = rev(c("DSST", "Animal Fluency", "CERAD immediate recall", "CERAD delayed recall", "Global cognition z-score"))
    )
  )

bin_plot_data <- binary_results %>%
  mutate(
    outcome_label = binary_labels[outcome],
    outcome_label = factor(
      outcome_label,
      levels = rev(c("Low DSST", "Low Animal Fluency", "Low CERAD immediate recall", "Low CERAD delayed recall"))
    )
  )

beta_min <- min(std_plot_data$lower_95ci, na.rm = TRUE)
beta_max <- max(std_plot_data$upper_95ci, na.rm = TRUE)
beta_pad <- max(0.05, 0.15 * (beta_max - beta_min))

or_min <- min(bin_plot_data$lower_95ci, na.rm = TRUE)
or_max <- max(bin_plot_data$upper_95ci, na.rm = TRUE)

p_beta <- ggplot(std_plot_data, aes(y = outcome_label)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lower_95ci, xmax = upper_95ci), height = 0.18, linewidth = 0.7) +
  geom_point(aes(x = beta), size = 2.4) +
  scale_x_continuous(limits = c(beta_min - beta_pad, beta_max + beta_pad)) +
  labs(
    title = "A. Continuous cognitive performance",
    x = "Standardized beta for CKD phenotype",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 11),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(size = 11)
  )

p_or <- ggplot(bin_plot_data, aes(y = outcome_label)) +
  geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lower_95ci, xmax = upper_95ci), height = 0.18, linewidth = 0.7) +
  geom_point(aes(x = OR), size = 2.4) +
  scale_x_log10(
    limits = c(max(0.5, or_min * 0.85), or_max * 1.15),
    breaks = c(0.75, 1, 1.5, 2, 3),
    labels = c("0.75", "1.0", "1.5", "2.0", "3.0"),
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
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(size = 11)
  )

forest_plot <- p_beta + p_or + patchwork::plot_layout(ncol = 2, widths = c(1.05, 1))

png_file <- file.path(out_dir, "Figure_S8_NHANES_CKD_cognition_forest.png")
tiff_file <- file.path(out_dir, "Figure_S8_NHANES_CKD_cognition_forest.tiff")
pdf_file <- file.path(out_dir, "Figure_S8_NHANES_CKD_cognition_forest.pdf")

ggsave(png_file, forest_plot, width = 10, height = 4.8, units = "in", dpi = 600)
ggsave(tiff_file, forest_plot, width = 10, height = 4.8, units = "in", dpi = 600, compression = "lzw")
ggsave(pdf_file, forest_plot, width = 10, height = 4.8, units = "in")

# Suggested Figure S8 legend is written to a text file for convenience.
figure_legend <- paste(
  "Figure S8. External NHANES triangulation of CKD phenotype and cognitive performance.",
  "Panel A shows survey-weighted Model 3 associations between single-visit CKD phenotype and continuous cognitive performance using standardized cognitive outcomes.",
  "Panel B shows survey-weighted odds ratios for low cognitive performance, defined using survey-weighted domain-specific lowest-quartile cutoffs.",
  "Model 3 adjusted for age, sex, race/ethnicity, educational attainment, family poverty-to-income ratio, body mass index, diabetes, hypertension, smoking status, and self-reported history of stroke.",
  "CKD phenotype was defined using single-visit eGFR <60 mL/min/1.73 m2 and/or UACR >=30 mg/g; no CKD required both eGFR >=60 and UACR <30.",
  "NHANES 4-year MEC examination weights, strata, and primary sampling units were incorporated.",
  sep = " "
)
writeLines(figure_legend, file.path(out_dir, "Figure_S8_legend.txt"))

# ==========================================================
# 12. Session information and final messages
# ==========================================================

sink(file.path(out_dir, "R_session_info.txt"))
print(sessionInfo())
sink()

cat("\n====================================================\n")
cat("Revised NHANES CKD-cognition analysis completed.\n")
cat("Output folder:\n", out_dir, "\n", sep = "")
cat("\nKey generated files:\n")
cat("1. NHANES_CKD_Cognition_2011_2014_revised.csv / .rds\n")
cat("2. NHANES_revision_diagnostics.csv\n")
cat("3. NHANES_weighted_low_cognition_cutoffs.csv\n")
cat("4. weighted_cognitive_means_by_ckd.csv\n")
cat("5. survey_weighted_regression_ckd_cognition.csv\n")
cat("6. Table4_Model3_main_linear_publication.csv\n")
cat("7. sensitivity_results_ckd_cognition.csv\n")
cat("8. TableS12_sensitivity_publication.csv\n")
cat("9. binary_low_cognition_results.csv\n")
cat("10. TableS13_binary_low_cognition_publication.csv\n")
cat("11. standardized_linear_model3_results.csv\n")
cat("12. Figure_S8_NHANES_CKD_cognition_forest.tiff/.png/.pdf\n")
cat("====================================================\n")
