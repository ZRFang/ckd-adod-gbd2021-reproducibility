# ============================================================
# 00_make_core_tables_40plus_allmeasures.R
# Full core burden tables for CKD and ADOD
# Measures: Incidence, Prevalence, Deaths, DALYs
# Metrics: Number and Rate
# Population: adults aged >=40 years
# Standardization: GBD standard population weights rescaled within >=40 years
# ============================================================

# -----------------------------
# 0. Packages
# -----------------------------

packages <- c(
  "tidyverse",
  "openxlsx",
  "countrycode"
)

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages)

library(tidyverse)
library(openxlsx)
library(countrycode)

# -----------------------------
# 1. Paths
# -----------------------------

raw_dir <- file.path("data", "raw_public", "gbd")
out_dir <- file.path("reproduced_outputs", "output_core")
table_dir <- file.path(out_dir, "tables")
check_dir <- file.path(out_dir, "checks")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(check_dir, recursive = TRUE, showWarnings = FALSE)

gbd_files <- list.files(
  raw_dir,
  pattern = "^GBD2021_CKD_ADOD_40plus_table_map_part.*\\.csv$",
  full.names = TRUE
)

if (length(gbd_files) == 0) {
  cat("Current working directory:\n")
  print(getwd())
  cat("Files in repository raw GBD directory:\n")
  print(list.files(raw_dir))
  stop("No raw GBD files found in data/raw_public/gbd/.")
}

gbd_raw <- purrr::map_dfr(
  gbd_files,
  ~ readr::read_csv(.x, show_col_types = FALSE) %>%
    mutate(source_file = basename(.x))
)

cat("Files read:\n")
print(gbd_files)

cat("Column names:\n")
print(names(gbd_raw))

required_cols <- c(
  "location_name", "sex_name", "age_name", "cause_name",
  "measure_name", "metric_name", "year",
  "val", "upper", "lower"
)

missing_cols <- setdiff(required_cols, names(gbd_raw))

if (length(missing_cols) > 0) {
  stop(
    paste0(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", "),
      "\nThis usually means the wrong CSV was placed in data/raw_public/gbd/."
    )
  )
}

# -----------------------------
# 2. Unified 40+ standard population weights
# -----------------------------
# Important:
# This exact weight table must be used consistently for every table/figure/model
# if the manuscript reports 40+ recalculated ASR/ASDR.

std_pop_40plus <- tibble(
  age_name = c(
    "40-44 years", "45-49 years", "50-54 years", "55-59 years",
    "60-64 years", "65-69 years", "70-74 years", "75-79 years",
    "80-84 years", "85-89 years", "90-94 years", "95+ years"
  ),
  std_pop = c(
    0.0604, 0.0567, 0.0505, 0.0433,
    0.0355, 0.0274, 0.0194, 0.0123,
    0.0069, 0.0031, 0.0010, 0.0003
  )
) %>%
  mutate(std_weight_40plus = std_pop / sum(std_pop))

write_csv(
  std_pop_40plus,
  file.path(check_dir, "standard_population_weights_40plus_used.csv")
)

cat("40+ standard weights used:\n")
print(std_pop_40plus)
cat("Weight sum:\n")
print(sum(std_pop_40plus$std_weight_40plus))

# -----------------------------
# 3. Definitions
# -----------------------------

cause_keep <- c(
  "Chronic kidney disease",
  "Alzheimer's disease and other dementias"
)

age_keep <- std_pop_40plus$age_name

main_locations <- c(
  "Global",
  "High SDI", "High-middle SDI", "Middle SDI", "Low-middle SDI", "Low SDI",
  "Andean Latin America", "Australasia", "Caribbean", "Central Asia",
  "Central Europe", "Central Latin America", "Central Sub-Saharan Africa",
  "East Asia", "Eastern Europe", "Eastern Sub-Saharan Africa",
  "High-income Asia Pacific", "High-income North America",
  "North Africa and Middle East", "Oceania", "South Asia",
  "Southeast Asia", "Southern Latin America", "Southern Sub-Saharan Africa",
  "Tropical Latin America", "Western Europe", "Western Sub-Saharan Africa"
)

measure_order_all4 <- c("Incidence", "Prevalence", "Deaths", "DALYs")
measure_order_core3 <- c("Prevalence", "Deaths", "DALYs")

# -----------------------------
# 4. Clean and check data
# -----------------------------

gbd_clean <- gbd_raw %>%
  mutate(
    year = as.integer(year),
    measure_short = case_when(
      str_detect(measure_name, regex("^Incidence", ignore_case = TRUE)) ~ "Incidence",
      str_detect(measure_name, regex("^Prevalence", ignore_case = TRUE)) ~ "Prevalence",
      str_detect(measure_name, regex("^Deaths", ignore_case = TRUE)) ~ "Deaths",
      str_detect(measure_name, regex("^DALYs", ignore_case = TRUE)) ~ "DALYs",
      TRUE ~ measure_name
    ),
    disease_short = case_when(
      cause_name == "Chronic kidney disease" ~ "CKD",
      cause_name == "Alzheimer's disease and other dementias" ~ "ADOD",
      TRUE ~ cause_name
    ),
    rate_abbrev = case_when(
      measure_short == "Incidence" ~ "ASIR",
      measure_short == "Prevalence" ~ "ASPR",
      measure_short == "Deaths" ~ "ASMR",
      measure_short == "DALYs" ~ "ASDR",
      TRUE ~ "ASR"
    )
  ) %>%
  filter(
    cause_name %in% cause_keep,
    measure_short %in% measure_order_all4,
    metric_name %in% c("Number", "Rate"),
    sex_name %in% c("Both", "Both sexes"),
    age_name %in% age_keep,
    year %in% c(1990, 2021)
  )

cat("Filtered data structure:\n")
gbd_clean %>%
  count(measure_short, metric_name, sex_name, year) %>%
  arrange(measure_short, metric_name, year) %>%
  print(n = 100)

write_csv(
  gbd_clean %>%
    count(measure_short, metric_name, sex_name, year) %>%
    arrange(measure_short, metric_name, year),
  file.path(check_dir, "check_filtered_data_structure.csv")
)

# Duplicate check
dup_check <- gbd_clean %>%
  count(
    location_name, cause_name, measure_short,
    metric_name, sex_name, age_name, year
  ) %>%
  filter(n > 1)

write_csv(
  dup_check,
  file.path(check_dir, "check_duplicates.csv")
)

if (nrow(dup_check) > 0) {
  print(dup_check, n = 100)
  stop("Duplicate rows detected. Check whether the same raw CSV was read more than once.")
}

# Age completeness check
age_check <- gbd_clean %>%
  group_by(location_name, cause_name, measure_short, metric_name, year) %>%
  summarise(n_age = n_distinct(age_name), .groups = "drop") %>%
  filter(n_age != 12)

write_csv(
  age_check,
  file.path(check_dir, "check_missing_age_groups.csv")
)

if (nrow(age_check) > 0) {
  print(age_check, n = 200)
  stop("Some combinations do not have all 12 age groups.")
}

# Raw expected row check
expected_raw_rows <- 231 * 2 * 4 * 2 * 2 * 12
cat("Expected raw rows if all 231 locations are present: ", expected_raw_rows, "\n")
cat("Actual filtered rows: ", nrow(gbd_clean), "\n")

# -----------------------------
# 5. Calculate 40+ absolute numbers
# -----------------------------
# Number: sum age-specific numbers across 40+ age groups.

number_40plus <- gbd_clean %>%
  filter(metric_name == "Number") %>%
  group_by(location_name, cause_name, disease_short, measure_short, rate_abbrev, year) %>%
  summarise(
    number_40plus = sum(val, na.rm = TRUE),
    lower_number_40plus = sum(lower, na.rm = TRUE),
    upper_number_40plus = sum(upper, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------
# 6. Calculate 40+ age-standardized rates
# -----------------------------
# Rate: direct standardization using rescaled 40+ GBD standard population weights.

rate_40plus <- gbd_clean %>%
  filter(metric_name == "Rate") %>%
  left_join(std_pop_40plus, by = "age_name") %>%
  group_by(location_name, cause_name, disease_short, measure_short, rate_abbrev, year) %>%
  summarise(
    rate_40plus = sum(val * std_weight_40plus, na.rm = TRUE),
    lower_rate_40plus = sum(lower * std_weight_40plus, na.rm = TRUE),
    upper_rate_40plus = sum(upper * std_weight_40plus, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------
# 7. Merge numbers and rates: master long dataset
# -----------------------------

burden_40plus_all <- number_40plus %>%
  left_join(
    rate_40plus,
    by = c(
      "location_name", "cause_name", "disease_short",
      "measure_short", "rate_abbrev", "year"
    )
  ) %>%
  arrange(disease_short, location_name, measure_short, year)

write_csv(
  burden_40plus_all,
  file.path(table_dir, "MASTER_burden_40plus_long_all4measures.csv")
)

expected_long_rows <- 231 * 2 * 4 * 2
cat("Expected long rows after aggregation: ", expected_long_rows, "\n")
cat("Actual long rows: ", nrow(burden_40plus_all), "\n")

# Global 2021 check
global_2021_check <- burden_40plus_all %>%
  filter(
    location_name == "Global",
    year == 2021
  ) %>%
  select(
    location_name, cause_name, measure_short, year,
    number_40plus, rate_abbrev, rate_40plus,
    lower_rate_40plus, upper_rate_40plus
  ) %>%
  arrange(cause_name, measure_short)

write_csv(
  global_2021_check,
  file.path(check_dir, "check_global_2021_all4measures_40plus.csv")
)

cat("Global 2021 all 4 measures, recalculated for adults aged >=40 years:\n")
print(global_2021_check, n = 50)

# -----------------------------
# 8. Formatting functions
# -----------------------------

fmt_number_ui <- function(x, lower, upper) {
  paste0(
    format(round(x), big.mark = "", scientific = FALSE, trim = TRUE),
    " (",
    format(round(lower), big.mark = "", scientific = FALSE, trim = TRUE),
    "-",
    format(round(upper), big.mark = "", scientific = FALSE, trim = TRUE),
    ")"
  )
}

fmt_rate_ui <- function(x, lower, upper, digits = 2) {
  paste0(
    format(round(x, digits), nsmall = digits, scientific = FALSE, trim = TRUE),
    " (",
    format(round(lower, digits), nsmall = digits, scientific = FALSE, trim = TRUE),
    "-",
    format(round(upper, digits), nsmall = digits, scientific = FALSE, trim = TRUE),
    ")"
  )
}

# -----------------------------
# 9. Build wide tables
# -----------------------------

make_wide_table <- function(data, disease_name, locations_order, include_measures) {
  
  x <- data %>%
    filter(
      cause_name == disease_name,
      location_name %in% locations_order,
      measure_short %in% include_measures
    ) %>%
    mutate(
      location_name = factor(location_name, levels = locations_order),
      measure_short = factor(measure_short, levels = include_measures),
      number_ui = fmt_number_ui(
        number_40plus,
        lower_number_40plus,
        upper_number_40plus
      ),
      rate_ui = fmt_rate_ui(
        rate_40plus,
        lower_rate_40plus,
        upper_rate_40plus,
        digits = 2
      )
    )
  
  no_wide <- x %>%
    select(location_name, measure_short, year, number_ui) %>%
    pivot_wider(
      names_from = c(measure_short, year),
      values_from = number_ui,
      names_glue = "{measure_short}_No_{year}"
    )
  
  rate_wide <- x %>%
    select(location_name, measure_short, rate_abbrev, year, rate_ui) %>%
    pivot_wider(
      names_from = c(measure_short, rate_abbrev, year),
      values_from = rate_ui,
      names_glue = "{measure_short}_{rate_abbrev}_{year}"
    )
  
  change_wide <- x %>%
    select(location_name, measure_short, rate_abbrev, year, rate_40plus) %>%
    pivot_wider(
      names_from = year,
      values_from = rate_40plus
    ) %>%
    mutate(
      rate_change_percent = (`2021` - `1990`) / `1990` * 100,
      rate_change_percent = round(rate_change_percent, 2)
    ) %>%
    select(location_name, measure_short, rate_abbrev, rate_change_percent) %>%
    pivot_wider(
      names_from = c(measure_short, rate_abbrev),
      values_from = rate_change_percent,
      names_glue = "{measure_short}_{rate_abbrev}_change_percent"
    )
  
  out <- no_wide %>%
    left_join(rate_wide, by = "location_name") %>%
    left_join(change_wide, by = "location_name") %>%
    arrange(location_name) %>%
    rename(Location = location_name)
  
  # Desired column order, flexible to include_measures
  all_possible_cols <- c(
    "Location",
    
    "Incidence_No_1990", "Incidence_No_2021",
    "Incidence_ASIR_1990", "Incidence_ASIR_2021",
    "Incidence_ASIR_change_percent",
    
    "Prevalence_No_1990", "Prevalence_No_2021",
    "Prevalence_ASPR_1990", "Prevalence_ASPR_2021",
    "Prevalence_ASPR_change_percent",
    
    "Deaths_No_1990", "Deaths_No_2021",
    "Deaths_ASMR_1990", "Deaths_ASMR_2021",
    "Deaths_ASMR_change_percent",
    
    "DALYs_No_1990", "DALYs_No_2021",
    "DALYs_ASDR_1990", "DALYs_ASDR_2021",
    "DALYs_ASDR_change_percent"
  )
  
  out <- out %>%
    select(any_of(all_possible_cols))
  
  return(out)
}

# -----------------------------
# 10. Main tables: Global + 5 SDI + 21 regions
# -----------------------------

table1_ckd_main_all4 <- make_wide_table(
  burden_40plus_all,
  "Chronic kidney disease",
  main_locations,
  measure_order_all4
)

table2_adod_main_all4 <- make_wide_table(
  burden_40plus_all,
  "Alzheimer's disease and other dementias",
  main_locations,
  measure_order_all4
)

table1_ckd_main_core3 <- make_wide_table(
  burden_40plus_all,
  "Chronic kidney disease",
  main_locations,
  measure_order_core3
)

table2_adod_main_core3 <- make_wide_table(
  burden_40plus_all,
  "Alzheimer's disease and other dementias",
  main_locations,
  measure_order_core3
)

write_csv(
  table1_ckd_main_all4,
  file.path(table_dir, "Table1_CKD_main27_ALL4measures_40plus.csv")
)

write_csv(
  table2_adod_main_all4,
  file.path(table_dir, "Table2_ADOD_main27_ALL4measures_40plus.csv")
)

write_csv(
  table1_ckd_main_core3,
  file.path(table_dir, "Table1_CKD_main27_CORE3_noIncidence_40plus.csv")
)

write_csv(
  table2_adod_main_core3,
  file.path(table_dir, "Table2_ADOD_main27_CORE3_noIncidence_40plus.csv")
)

# -----------------------------
# 11. Country-level supplementary tables: 204 countries/territories
# -----------------------------

country_locations <- burden_40plus_all %>%
  filter(!location_name %in% main_locations) %>%
  distinct(location_name) %>%
  arrange(location_name) %>%
  pull(location_name)

cat("Number of country/territory locations detected:\n")
print(length(country_locations))

if (length(country_locations) != 204) {
  warning(
    paste0(
      "Expected 204 country/territory locations, but found ",
      length(country_locations),
      ". Check location download settings."
    )
  )
}

country_ckd_all4 <- make_wide_table(
  burden_40plus_all,
  "Chronic kidney disease",
  country_locations,
  measure_order_all4
)

country_adod_all4 <- make_wide_table(
  burden_40plus_all,
  "Alzheimer's disease and other dementias",
  country_locations,
  measure_order_all4
)

country_ckd_core3 <- make_wide_table(
  burden_40plus_all,
  "Chronic kidney disease",
  country_locations,
  measure_order_core3
)

country_adod_core3 <- make_wide_table(
  burden_40plus_all,
  "Alzheimer's disease and other dementias",
  country_locations,
  measure_order_core3
)

write_csv(
  country_ckd_all4,
  file.path(table_dir, "Supplementary_Country_CKD_204countries_ALL4measures_40plus.csv")
)

write_csv(
  country_adod_all4,
  file.path(table_dir, "Supplementary_Country_ADOD_204countries_ALL4measures_40plus.csv")
)

write_csv(
  country_ckd_core3,
  file.path(table_dir, "Supplementary_Country_CKD_204countries_CORE3_noIncidence_40plus.csv")
)

write_csv(
  country_adod_core3,
  file.path(table_dir, "Supplementary_Country_ADOD_204countries_CORE3_noIncidence_40plus.csv")
)

cat("Rows in country CKD all4 table:\n")
print(nrow(country_ckd_all4))

cat("Rows in country ADOD all4 table:\n")
print(nrow(country_adod_all4))

# -----------------------------
# 12. Separate incidence supplementary tables
# -----------------------------
# These are useful if you decide to keep main text focused on prevalence/deaths/DALYs.

incidence_main <- burden_40plus_all %>%
  filter(
    measure_short == "Incidence",
    location_name %in% main_locations
  ) %>%
  select(
    location_name, cause_name, disease_short, year,
    number_40plus, lower_number_40plus, upper_number_40plus,
    rate_abbrev, rate_40plus, lower_rate_40plus, upper_rate_40plus
  ) %>%
  arrange(disease_short, factor(location_name, levels = main_locations), year)

incidence_country <- burden_40plus_all %>%
  filter(
    measure_short == "Incidence",
    location_name %in% country_locations
  ) %>%
  select(
    location_name, cause_name, disease_short, year,
    number_40plus, lower_number_40plus, upper_number_40plus,
    rate_abbrev, rate_40plus, lower_rate_40plus, upper_rate_40plus
  ) %>%
  arrange(disease_short, location_name, year)

write_csv(
  incidence_main,
  file.path(table_dir, "Supplementary_Incidence_main27_long_40plus.csv")
)

write_csv(
  incidence_country,
  file.path(table_dir, "Supplementary_Incidence_204countries_long_40plus.csv")
)

# -----------------------------
# 13. Figure 1 input data
# -----------------------------
# Country-level DALY ASDR in 2021 for both diseases.

gbd_iso_manual <- c(
  "Bolivia (Plurinational State of)" = "BOL",
  "Brunei Darussalam" = "BRN",
  "Cabo Verde" = "CPV",
  "Cote d'Ivoire" = "CIV",
  "Democratic People's Republic of Korea" = "PRK",
  "Democratic Republic of the Congo" = "COD",
  "Iran (Islamic Republic of)" = "IRN",
  "Lao People's Democratic Republic" = "LAO",
  "Micronesia (Federated States of)" = "FSM",
  "Republic of Korea" = "KOR",
  "Republic of Moldova" = "MDA",
  "Russian Federation" = "RUS",
  "Syrian Arab Republic" = "SYR",
  "Taiwan (Province of China)" = "TWN",
  "Turkiye" = "TUR",
  "United Republic of Tanzania" = "TZA",
  "United States of America" = "USA",
  "Venezuela (Bolivarian Republic of)" = "VEN",
  "Viet Nam" = "VNM",
  "Palestine" = "PSE",
  "United States Virgin Islands" = "VIR",
  "Northern Mariana Islands" = "MNP"
)

fig1_country_input <- burden_40plus_all %>%
  filter(
    measure_short == "DALYs",
    year == 2021,
    location_name %in% country_locations
  ) %>%
  mutate(
    iso3 = countrycode(
      location_name,
      origin = "country.name",
      destination = "iso3c",
      custom_match = gbd_iso_manual
    )
  )

fig1_unmatched <- fig1_country_input %>%
  filter(is.na(iso3)) %>%
  distinct(location_name) %>%
  arrange(location_name)

write_csv(
  fig1_unmatched,
  file.path(check_dir, "Figure1_unmatched_country_locations.csv")
)

fig1_country_input_matched <- fig1_country_input %>%
  filter(!is.na(iso3))

write_csv(
  fig1_country_input_matched,
  file.path(table_dir, "Figure1_country_ASDR_40plus_input.csv")
)

cat("Figure 1 country input rows by disease:\n")
fig1_country_input_matched %>%
  count(cause_name) %>%
  print()

# -----------------------------
# 14. Save complete workbook
# -----------------------------

wb <- createWorkbook()

addWorksheet(wb, "Main CKD all4")
writeData(wb, "Main CKD all4", table1_ckd_main_all4)

addWorksheet(wb, "Main ADOD all4")
writeData(wb, "Main ADOD all4", table2_adod_main_all4)

addWorksheet(wb, "Main CKD core3")
writeData(wb, "Main CKD core3", table1_ckd_main_core3)

addWorksheet(wb, "Main ADOD core3")
writeData(wb, "Main ADOD core3", table2_adod_main_core3)

addWorksheet(wb, "Country CKD all4")
writeData(wb, "Country CKD all4", country_ckd_all4)

addWorksheet(wb, "Country ADOD all4")
writeData(wb, "Country ADOD all4", country_adod_all4)

addWorksheet(wb, "Country CKD core3")
writeData(wb, "Country CKD core3", country_ckd_core3)

addWorksheet(wb, "Country ADOD core3")
writeData(wb, "Country ADOD core3", country_adod_core3)

addWorksheet(wb, "Incidence main long")
writeData(wb, "Incidence main long", incidence_main)

addWorksheet(wb, "Incidence country long")
writeData(wb, "Incidence country long", incidence_country)

addWorksheet(wb, "Master long all4")
writeData(wb, "Master long all4", burden_40plus_all)

addWorksheet(wb, "Figure1 input")
writeData(wb, "Figure1 input", fig1_country_input_matched)

addWorksheet(wb, "Global 2021 check")
writeData(wb, "Global 2021 check", global_2021_check)

addWorksheet(wb, "Weights")
writeData(wb, "Weights", std_pop_40plus)

saveWorkbook(
  wb,
  file.path(table_dir, "MASTER_TablePackage_CKD_ADOD_40plus_all4measures.xlsx"),
  overwrite = TRUE
)

cat("\nDone. All outputs saved in:\n")
print(table_dir)
cat("\nKey output workbook:\n")
print(file.path(table_dir, "MASTER_TablePackage_CKD_ADOD_40plus_all4measures.xlsx"))
