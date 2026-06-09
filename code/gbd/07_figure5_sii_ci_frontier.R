# ============================================================
# CKD & ADOD GBD 2021: SDI cleaning + SII/CI + frontier analysis
# Author: generated for CKD-ADOD manuscript workflow
# Date: 2026-05-23
# ============================================================
# What this script does:
# 1) Cleans the IHME raw SDI file into 1990-2021 annual SDI data for
#    204 GBD countries/territories.
# 2) Merges country-level standard GBD ASDR, all-age population, and SDI.
# 3) Calculates SII and concentration index for 1990 and 2021.
# 4) Draws SII regression and concentration-curve figures.
# 5) Performs SDI-based frontier analysis and calculates 2021 frontier gaps.
# ============================================================

# -----------------------------
# 0. Packages and paths
# -----------------------------
packages <- c("tidyverse", "ggrepel", "patchwork", "purrr")
installed <- rownames(installed.packages())
for (p in packages) {
  if (!p %in% installed) install.packages(p)
}

library(tidyverse)
library(ggrepel)
library(patchwork)
library(purrr)

# Put your raw files here
raw_sdi_file <- file.path("data", "raw_public", "gbd", "IHME_GBD_SDI_2021_SDI_1950_2021_Y2024M05D16.csv")
asdr_file    <- file.path("data", "raw_public", "gbd", "gbd_ckd_adod_asdr_country.csv")
pop_file     <- file.path("data", "raw_public", "gbd", "gbd_population_all_age_country.csv")

# Output folder
out_dir <- file.path("reproduced_outputs", "inequality_frontier")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# -----------------------------
# 1. Clean IHME raw SDI file
# -----------------------------
# The raw SDI file contains Global, super-regions, GBD regions, countries/territories,
# and selected subnational locations. For country-level SII/CI and frontier analyses,
# keep only the 204 GBD countries/territories.
#
# Logic:
# - In this IHME SDI file, most national country/territory IDs are <= 218.
# - Remove global/super-region/region aggregate IDs.
# - Add non-contiguous GBD country/territory IDs and Sudan/South Sudan.

aggregate_ids <- c(
  1, 4, 5, 9, 21, 31, 32, 42, 56, 64, 65, 70, 73, 96, 100,
  103, 104, 120, 124, 134, 137, 138, 158, 159, 166, 167, 174,
  192, 199
)

extra_country_ids <- c(
  298, 305, 320, 349, 351, 367, 369, 374, 376, 380, 385, 393,
  396, 413, 416, 422, 435, 522
)

is_gbd_204_country <- function(location_id) {
  (location_id <= 218 & !(location_id %in% aggregate_ids)) |
    (location_id %in% extra_country_ids)
}

sdi_raw <- read_csv(raw_sdi_file, show_col_types = FALSE) %>%
  rename_with(tolower)

sdi_country <- sdi_raw %>%
  filter(
    covariate_name_short == "sdi",
    age_group_name %in% c("All Ages", "All ages"),
    sex %in% c("Both", "both"),
    year_id >= 1990,
    year_id <= 2021,
    is_gbd_204_country(location_id)
  ) %>%
  transmute(
    location_id = as.integer(location_id),
    location_name,
    year = as.integer(year_id),
    sdi = as.numeric(mean_value),
    sdi_lower = as.numeric(lower_value),
    sdi_upper = as.numeric(upper_value)
  ) %>%
  arrange(location_id, year)

# Mandatory checks
n_locations <- n_distinct(sdi_country$location_id)
n_years <- n_distinct(sdi_country$year)
n_rows <- nrow(sdi_country)

message("SDI rows: ", n_rows)
message("SDI countries/territories: ", n_locations)
message("SDI years: ", min(sdi_country$year), "-", max(sdi_country$year), " (", n_years, " years)")

if (n_locations != 204) stop("The cleaned SDI file does not contain 204 countries/territories.")
if (n_years != 32) stop("The cleaned SDI file does not contain all years from 1990 to 2021.")
if (n_rows != 204 * 32) stop("The cleaned SDI file has missing or duplicate country-year rows.")

missing_country_years <- sdi_country %>%
  count(location_id, location_name) %>%
  filter(n != 32)
if (nrow(missing_country_years) > 0) {
  print(missing_country_years)
  stop("Some countries/territories do not have 32 annual SDI observations.")
}

write_csv(sdi_country, file.path(out_dir, "sdi_country_1990_2021_204.csv"))

country_list_204 <- sdi_country %>%
  distinct(location_id, location_name) %>%
  arrange(location_id)
write_csv(country_list_204, file.path(out_dir, "gbd_204_country_location_ids.csv"))

# -----------------------------
# 2. Helper functions for GBD files
# -----------------------------
standardize_year <- function(df) {
  if ("year" %in% names(df)) {
    df
  } else if ("year_id" %in% names(df)) {
    df %>% rename(year = year_id)
  } else {
    stop("Cannot find year or year_id column.")
  }
}

standardize_cause <- function(x) {
  x_low <- str_to_lower(x)
  case_when(
    str_detect(x_low, "chronic kidney") ~ "CKD",
    str_detect(x_low, "alzheimer") | str_detect(x_low, "dementia") ~ "ADOD",
    TRUE ~ x
  )
}

classify_sdi_group <- function(sdi) {
  case_when(
    sdi < 0.4658 ~ "Low SDI",
    sdi < 0.6188 ~ "Low-middle SDI",
    sdi < 0.7120 ~ "Middle SDI",
    sdi < 0.8103 ~ "High-middle SDI",
    TRUE ~ "High SDI"
  )
}

# -----------------------------
# 3. Read ASDR and population data
# -----------------------------
# Required ASDR file from GBD Results Tool:
# Location: 204 countries/territories
# Years: 1990-2021
# Sex: Both
# Age: Age-standardized
# Measure: DALYs
# Metric: Rate
# Cause: CKD and ADOD
#
# Required population file from GBD Results Tool:
# Location: 204 countries/territories
# Years: 1990-2021
# Sex: Both
# Age: All ages
# Measure: Population
# Metric: Number

asdr_raw <- read_csv(asdr_file, show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  standardize_year()

pop_raw <- read_csv(pop_file, show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  standardize_year()

asdr <- asdr_raw %>%
  filter(
    str_to_lower(metric_name) == "rate",
    str_to_lower(age_name) == "age-standardized",
    str_to_lower(sex_name) == "both",
    str_detect(measure_name, "DALY")
  ) %>%
  mutate(
    cause = standardize_cause(cause_name),
    asdr = as.numeric(val),
    lower = as.numeric(lower),
    upper = as.numeric(upper),
    year = as.integer(year),
    location_id = as.integer(location_id)
  ) %>%
  filter(cause %in% c("CKD", "ADOD")) %>%
  inner_join(country_list_204, by = c("location_id", "location_name")) %>%
  select(location_id, location_name, year, cause, asdr, lower, upper)

pop <- pop_raw %>%
  filter(
    str_to_lower(metric_name) == "number",
    str_to_lower(age_name) %in% c("all ages", "all age"),
    str_to_lower(sex_name) == "both"
  ) %>%
  mutate(
    pop = as.numeric(val),
    year = as.integer(year),
    location_id = as.integer(location_id)
  ) %>%
  inner_join(country_list_204, by = c("location_id", "location_name")) %>%
  select(location_id, location_name, year, pop)

# Merge ASDR + population + annual SDI
dat <- asdr %>%
  left_join(pop, by = c("location_id", "location_name", "year")) %>%
  left_join(sdi_country %>% select(location_id, location_name, year, sdi),
            by = c("location_id", "location_name", "year")) %>%
  filter(!is.na(asdr), !is.na(pop), !is.na(sdi)) %>%
  mutate(
    sdi_group = classify_sdi_group(sdi),
    sdi_group = factor(
      sdi_group,
      levels = c("Low SDI", "Low-middle SDI", "Middle SDI", "High-middle SDI", "High SDI")
    )
  )

# Check completeness: 204 countries x 32 years x 2 diseases = 13056 rows
message("Merged ASDR-pop-SDI rows: ", nrow(dat))
if (nrow(dat) != 204 * 32 * 2) {
  warning("Merged data are not 204*32*2 rows. Check ASDR/population files and location filters.")
}

write_csv(dat, file.path(out_dir, "clean_ASDR_population_SDI_country_1990_2021.csv"))

# -----------------------------
# 4. SII and concentration index
# -----------------------------
# SII: population-weighted linear regression of ASDR on relative SDI rank.
# CI: population-weighted concentration index based on concentration curves.
# Negative values indicate disproportionate concentration in lower-SDI countries.

add_ridit <- function(df) {
  df %>%
    arrange(sdi, location_name) %>%
    mutate(
      pop_share = pop / sum(pop, na.rm = TRUE),
      cum_pop = cumsum(pop_share),
      ridit = cum_pop - 0.5 * pop_share
    )
}

calc_ineq_point <- function(df) {
  df <- add_ridit(df)

  fit <- lm(asdr ~ ridit, data = df, weights = pop)
  sii <- coef(fit)["ridit"]

  mean_w <- weighted.mean(df$asdr, w = df$pop, na.rm = TRUE)
  r_bar <- weighted.mean(df$ridit, w = df$pop, na.rm = TRUE)

  ci <- 2 * sum(df$pop * (df$asdr - mean_w) * (df$ridit - r_bar), na.rm = TRUE) /
    (sum(df$pop, na.rm = TRUE) * mean_w)

  tibble(
    n_countries = nrow(df),
    mean_asdr_weighted = mean_w,
    sii = as.numeric(sii),
    concentration_index = as.numeric(ci)
  )
}

calc_ineq_boot <- function(df, B = 1000, seed = 123) {
  set.seed(seed)
  point <- calc_ineq_point(df)

  boot_res <- map_dfr(seq_len(B), function(i) {
    idx <- sample(seq_len(nrow(df)), size = nrow(df), replace = TRUE)
    calc_ineq_point(df[idx, ])
  })

  tibble(
    n_countries = point$n_countries,
    mean_asdr_weighted = point$mean_asdr_weighted,
    sii = point$sii,
    sii_lower = quantile(boot_res$sii, 0.025, na.rm = TRUE),
    sii_upper = quantile(boot_res$sii, 0.975, na.rm = TRUE),
    concentration_index = point$concentration_index,
    ci_lower = quantile(boot_res$concentration_index, 0.025, na.rm = TRUE),
    ci_upper = quantile(boot_res$concentration_index, 0.975, na.rm = TRUE)
  )
}

B_BOOT <- 1000

ineq_results <- dat %>%
  filter(year %in% c(1990, 2021)) %>%
  group_by(cause, year) %>%
  group_modify(~ calc_ineq_boot(.x, B = B_BOOT)) %>%
  ungroup() %>%
  arrange(cause, year)

write_csv(ineq_results, file.path(out_dir, "Table_SII_CI_results.csv"))
print(ineq_results)

# -----------------------------
# 5. Figures: SII regression and concentration curves
# -----------------------------
make_concentration_curve <- function(df) {
  df <- add_ridit(df)
  df %>%
    arrange(sdi, location_name) %>%
    mutate(
      burden = asdr * pop,
      cum_population = cumsum(pop) / sum(pop, na.rm = TRUE),
      cum_burden = cumsum(burden) / sum(burden, na.rm = TRUE)
    ) %>%
    select(location_name, sdi, pop, asdr, cum_population, cum_burden) %>%
    bind_rows(
      tibble(
        location_name = "Start",
        sdi = NA_real_,
        pop = NA_real_,
        asdr = NA_real_,
        cum_population = 0,
        cum_burden = 0
      ),
      .
    )
}

curves <- dat %>%
  filter(year %in% c(1990, 2021)) %>%
  group_by(cause, year) %>%
  group_modify(~ make_concentration_curve(.x)) %>%
  ungroup()

plot_ineq_for_cause <- function(cause_name) {
  d_sii <- dat %>%
    filter(cause == cause_name, year %in% c(1990, 2021)) %>%
    group_by(year) %>%
    group_modify(~ add_ridit(.x)) %>%
    ungroup()

  d_curve <- curves %>% filter(cause == cause_name)

  p_sii <- ggplot(d_sii, aes(x = ridit, y = asdr, color = factor(year))) +
    geom_point(aes(size = pop / 1e6), alpha = 0.55) +
    geom_smooth(aes(weight = pop), method = "lm", se = FALSE, linewidth = 1) +
    scale_size_continuous(name = "Population\n(millions)", range = c(1, 8)) +
    labs(
      title = paste0(cause_name, ": SII regression"),
      x = "Relative SDI rank, population-weighted",
      y = "Standard GBD ASDR per 100,000",
      color = "Year"
    ) +
    theme_bw() +
    theme(plot.title = element_text(face = "bold"))

  p_ci <- ggplot(d_curve, aes(x = cum_population, y = cum_burden, color = factor(year))) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    geom_line(linewidth = 1) +
    labs(
      title = paste0(cause_name, ": concentration curve"),
      x = "Cumulative population ranked by SDI",
      y = "Cumulative ASDR-weighted burden",
      color = "Year"
    ) +
    theme_bw() +
    theme(plot.title = element_text(face = "bold"))

  p_sii + p_ci
}

fig_ineq <- plot_ineq_for_cause("CKD") / plot_ineq_for_cause("ADOD")

ggsave(file.path(out_dir, "Figure_SII_CI_CKD_ADOD.pdf"), fig_ineq, width = 12, height = 10)
ggsave(file.path(out_dir, "Figure_SII_CI_CKD_ADOD.png"), fig_ineq, width = 12, height = 10, dpi = 300)

# -----------------------------
# 6. Frontier analysis
# -----------------------------
# We fit the lower envelope using all country-year observations from 1990-2021.
# Then we calculate 2021 effective difference for each country:
# effective_difference = max(0, observed_ASDR_2021 - frontier_ASDR_at_same_SDI)

fill_na_nearest <- function(x) {
  # Simple NA fill without extra packages.
  if (all(is.na(x))) return(x)
  idx <- seq_along(x)
  good <- which(!is.na(x))
  approx(x = good, y = x[good], xout = idx, method = "linear", rule = 2)$y
}

fit_frontier <- function(df, span = 0.35, q = 0.05, n_bins = 25) {
  df <- df %>% filter(!is.na(sdi), !is.na(asdr), asdr > 0)

  pts <- df %>%
    mutate(bin = cut(
      sdi,
      breaks = seq(min(sdi), max(sdi), length.out = n_bins + 1),
      include.lowest = TRUE
    )) %>%
    group_by(bin) %>%
    summarise(
      sdi_mid = median(sdi, na.rm = TRUE),
      frontier_y = quantile(asdr, q, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    ) %>%
    filter(n >= 3, !is.na(frontier_y))

  fit <- loess(
    frontier_y ~ sdi_mid,
    data = pts,
    span = span,
    degree = 1,
    family = "symmetric",
    surface = "direct"
  )

  grid <- tibble(
    sdi = seq(min(df$sdi, na.rm = TRUE), max(df$sdi, na.rm = TRUE), length.out = 300)
  ) %>%
    mutate(
      frontier = predict(fit, newdata = tibble(sdi_mid = sdi)),
      frontier = fill_na_nearest(frontier),
      frontier = pmax(frontier, 0)
    )

  list(fit = fit, points = pts, grid = grid)
}

predict_frontier <- function(frontier_grid, sdi_values) {
  approx(
    x = frontier_grid$sdi,
    y = frontier_grid$frontier,
    xout = sdi_values,
    rule = 2
  )$y
}

bootstrap_frontier_grid <- function(df, grid_sdi, B = 500, span = 0.35, q = 0.05, n_bins = 25, seed = 123) {
  set.seed(seed)
  pred_list <- vector("list", B)

  for (b in seq_len(B)) {
    boot_df <- df[sample(seq_len(nrow(df)), size = nrow(df), replace = TRUE), ]
    pred_b <- try({
      f_b <- fit_frontier(boot_df, span = span, q = q, n_bins = n_bins)
      approx(
        x = f_b$grid$sdi,
        y = f_b$grid$frontier,
        xout = grid_sdi,
        rule = 2
      )$y
    }, silent = TRUE)

    if (!inherits(pred_b, "try-error")) {
      pred_list[[b]] <- pred_b
    }
  }

  pred_list <- pred_list[!map_lgl(pred_list, is.null)]
  mat <- do.call(cbind, pred_list)

  tibble(
    frontier_lower = apply(mat, 1, quantile, probs = 0.025, na.rm = TRUE),
    frontier_upper = apply(mat, 1, quantile, probs = 0.975, na.rm = TRUE)
  )
}

run_frontier_for_cause <- function(cause_name, B = 500) {
  message("Running frontier analysis for ", cause_name)

  df_all_years <- dat %>%
    filter(cause == cause_name, year >= 1990, year <= 2021)

  df_2021 <- dat %>%
    filter(cause == cause_name, year == 2021)

  f <- fit_frontier(df_all_years, span = 0.35, q = 0.05, n_bins = 25)

  boot_ci <- bootstrap_frontier_grid(
    df = df_all_years,
    grid_sdi = f$grid$sdi,
    B = B,
    span = 0.35,
    q = 0.05,
    n_bins = 25
  )

  grid <- bind_cols(f$grid, boot_ci)

  eval_2021 <- df_2021 %>%
    mutate(
      frontier_asdr = predict_frontier(grid %>% select(sdi, frontier), sdi),
      effective_difference = pmax(0, asdr - frontier_asdr),
      effective_ratio = asdr / frontier_asdr
    ) %>%
    arrange(desc(effective_difference))

  write_csv(eval_2021, file.path(out_dir, paste0("Table_frontier_2021_", cause_name, ".csv")))

  top10 <- eval_2021 %>% slice_max(effective_difference, n = 10)

  p <- ggplot() +
    geom_point(
      data = eval_2021,
      aes(x = sdi, y = asdr, size = pop / 1e6, color = sdi_group),
      alpha = 0.65
    ) +
    geom_ribbon(
      data = grid,
      aes(x = sdi, ymin = frontier_lower, ymax = frontier_upper),
      alpha = 0.25
    ) +
    geom_line(
      data = grid,
      aes(x = sdi, y = frontier),
      linewidth = 1.2
    ) +
    geom_text_repel(
      data = top10,
      aes(x = sdi, y = asdr, label = location_name),
      size = 3,
      max.overlaps = 20
    ) +
    scale_size_continuous(name = "Population\n(millions)", range = c(1, 8)) +
    labs(
      title = paste0(cause_name, " frontier analysis, 2021"),
      x = "SDI",
      y = "Standard GBD ASDR per 100,000",
      color = "SDI group"
    ) +
    theme_bw() +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(out_dir, paste0("Figure_frontier_", cause_name, ".pdf")), p, width = 8, height = 6)
  ggsave(file.path(out_dir, paste0("Figure_frontier_", cause_name, ".png")), p, width = 8, height = 6, dpi = 300)

  list(grid = grid, eval = eval_2021, plot = p)
}

B_FRONTIER <- 500
frontier_ckd <- run_frontier_for_cause("CKD", B = B_FRONTIER)
frontier_adod <- run_frontier_for_cause("ADOD", B = B_FRONTIER)

fig_frontier <- frontier_ckd$plot + frontier_adod$plot

ggsave(file.path(out_dir, "Figure_frontier_CKD_ADOD_combined.pdf"), fig_frontier, width = 16, height = 6)
ggsave(file.path(out_dir, "Figure_frontier_CKD_ADOD_combined.png"), fig_frontier, width = 16, height = 6, dpi = 300)

# -----------------------------
# 7. Optional: top 10 frontier gaps for text/table
# -----------------------------
top_frontier_gaps <- bind_rows(
  frontier_ckd$eval %>% mutate(cause = "CKD") %>% slice_max(effective_difference, n = 10),
  frontier_adod$eval %>% mutate(cause = "ADOD") %>% slice_max(effective_difference, n = 10)
) %>%
  select(cause, location_id, location_name, year, sdi, sdi_group, asdr,
         frontier_asdr, effective_difference, effective_ratio, pop)

write_csv(top_frontier_gaps, file.path(out_dir, "Table_top10_frontier_gaps_2021.csv"))

message("All done. Outputs saved to: ", out_dir)
