# ============================================================
# 01_final_main_DALYs_supp_allmeasures.R
# Main text: DALYs only
# Supplementary materials: incidence, prevalence, deaths, DALYs
# ============================================================

packages <- c("tidyverse", "openxlsx")

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages)

library(tidyverse)
library(openxlsx)

# -----------------------------
# 1. Paths
# -----------------------------

master_file <- file.path(
  "reproduced_outputs",
  "output_core",
  "tables",
  "MASTER_burden_40plus_long_all4measures.csv"
)

out_dir <- file.path("reproduced_outputs", "output_core", "final_tables")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(master_file)) {
  stop("MASTER_burden_40plus_long_all4measures.csv not found. Run 00_make_core_tables_40plus_allmeasures.R first.")
}

burden <- readr::read_csv(master_file, show_col_types = FALSE)

# -----------------------------
# 2. Location groups
# -----------------------------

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

country_locations <- burden %>%
  filter(!location_name %in% main_locations) %>%
  distinct(location_name) %>%
  arrange(location_name) %>%
  pull(location_name)

cat("Country/territory locations detected:\n")
print(length(country_locations))

# -----------------------------
# 3. Formatting functions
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
# 4. Main Table 1: DALYs only, CKD + ADOD combined
# -----------------------------

dalys_main <- burden %>%
  filter(
    measure_short == "DALYs",
    location_name %in% main_locations,
    year %in% c(1990, 2021)
  ) %>%
  mutate(
    location_name = factor(location_name, levels = main_locations),
    disease_short = factor(disease_short, levels = c("CKD", "ADOD")),
    DALYs_No_UI = fmt_number_ui(
      number_40plus,
      lower_number_40plus,
      upper_number_40plus
    ),
    ASDR_UI = fmt_rate_ui(
      rate_40plus,
      lower_rate_40plus,
      upper_rate_40plus,
      digits = 2
    )
  )

dalys_no <- dalys_main %>%
  select(location_name, disease_short, year, DALYs_No_UI) %>%
  pivot_wider(
    names_from = c(disease_short, year),
    values_from = DALYs_No_UI,
    names_glue = "{disease_short}_DALYs_No_{year}"
  )

dalys_rate <- dalys_main %>%
  select(location_name, disease_short, year, ASDR_UI) %>%
  pivot_wider(
    names_from = c(disease_short, year),
    values_from = ASDR_UI,
    names_glue = "{disease_short}_ASDR_{year}"
  )

dalys_change <- dalys_main %>%
  select(location_name, disease_short, year, rate_40plus) %>%
  pivot_wider(
    names_from = year,
    values_from = rate_40plus
  ) %>%
  mutate(
    ASDR_change_percent = round((`2021` - `1990`) / `1990` * 100, 2)
  ) %>%
  select(location_name, disease_short, ASDR_change_percent) %>%
  pivot_wider(
    names_from = disease_short,
    values_from = ASDR_change_percent,
    names_glue = "{disease_short}_ASDR_change_percent"
  )

main_table1_dalys <- dalys_no %>%
  left_join(dalys_rate, by = "location_name") %>%
  left_join(dalys_change, by = "location_name") %>%
  arrange(location_name) %>%
  rename(Location = location_name) %>%
  select(
    Location,
    CKD_DALYs_No_1990,
    CKD_DALYs_No_2021,
    CKD_ASDR_1990,
    CKD_ASDR_2021,
    CKD_ASDR_change_percent,
    ADOD_DALYs_No_1990,
    ADOD_DALYs_No_2021,
    ADOD_ASDR_1990,
    ADOD_ASDR_2021,
    ADOD_ASDR_change_percent
  )

write_csv(
  main_table1_dalys,
  file.path(out_dir, "Main_Table1_DALYs_CKD_ADOD_40plus.csv")
)

# -----------------------------
# 5. Supplementary wide table function: all 4 measures
# -----------------------------

make_allmeasure_table <- function(data, disease_name, locations_order) {
  
  x <- data %>%
    filter(
      cause_name == disease_name,
      location_name %in% locations_order,
      measure_short %in% c("Incidence", "Prevalence", "Deaths", "DALYs")
    ) %>%
    mutate(
      location_name = factor(location_name, levels = locations_order),
      measure_short = factor(
        measure_short,
        levels = c("Incidence", "Prevalence", "Deaths", "DALYs")
      ),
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
      rate_change_percent = round((`2021` - `1990`) / `1990` * 100, 2)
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
  
  col_order <- c(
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
    select(any_of(col_order))
  
  return(out)
}

# -----------------------------
# 6. Supplementary tables
# -----------------------------

supp_ckd_main_all4 <- make_allmeasure_table(
  burden,
  "Chronic kidney disease",
  main_locations
)

supp_adod_main_all4 <- make_allmeasure_table(
  burden,
  "Alzheimer's disease and other dementias",
  main_locations
)

supp_ckd_country_all4 <- make_allmeasure_table(
  burden,
  "Chronic kidney disease",
  country_locations
)

supp_adod_country_all4 <- make_allmeasure_table(
  burden,
  "Alzheimer's disease and other dementias",
  country_locations
)

write_csv(
  supp_ckd_main_all4,
  file.path(out_dir, "Supplementary_CKD_Global_SDI_Regions_AllMeasures_40plus.csv")
)

write_csv(
  supp_adod_main_all4,
  file.path(out_dir, "Supplementary_ADOD_Global_SDI_Regions_AllMeasures_40plus.csv")
)

write_csv(
  supp_ckd_country_all4,
  file.path(out_dir, "Supplementary_CKD_204Countries_AllMeasures_40plus.csv")
)

write_csv(
  supp_adod_country_all4,
  file.path(out_dir, "Supplementary_ADOD_204Countries_AllMeasures_40plus.csv")
)

# -----------------------------
# 7. Save workbook
# -----------------------------

wb <- createWorkbook()

addWorksheet(wb, "Main Table 1 DALYs")
writeData(wb, "Main Table 1 DALYs", main_table1_dalys)

addWorksheet(wb, "Supp CKD main all measures")
writeData(wb, "Supp CKD main all measures", supp_ckd_main_all4)

addWorksheet(wb, "Supp ADOD main all measures")
writeData(wb, "Supp ADOD main all measures", supp_adod_main_all4)

addWorksheet(wb, "Supp CKD 204 countries")
writeData(wb, "Supp CKD 204 countries", supp_ckd_country_all4)

addWorksheet(wb, "Supp ADOD 204 countries")
writeData(wb, "Supp ADOD 204 countries", supp_adod_country_all4)

saveWorkbook(
  wb,
  file.path(out_dir, "Final_Main_DALYs_and_Supplementary_AllMeasures_40plus.xlsx"),
  overwrite = TRUE
)

cat("\nDone. Final tables saved in:\n")
print(out_dir)
