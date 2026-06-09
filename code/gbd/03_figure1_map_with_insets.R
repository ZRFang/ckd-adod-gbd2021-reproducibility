# ============================================================
# 02_figure1_40plus_insets_final.R
# Final Figure 1 code:
# Main maps + compact regional inset maps
# Recalculated 40+ ASDR input from 01_tables_40plus.R
# ============================================================

# -----------------------------
# 0. Packages
# -----------------------------

packages <- c(
  "tidyverse",
  "sf",
  "rnaturalearth",
  "rnaturalearthdata",
  "RColorBrewer",
  "cowplot",
  "grid"
)

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages)

library(tidyverse)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(RColorBrewer)
library(cowplot)
library(grid)

sf::sf_use_s2(FALSE)

# -----------------------------
# 1. Paths
# -----------------------------

table_dir <- file.path("reproduced_outputs", "output_core", "tables")
figure_dir <- file.path("reproduced_outputs", "figure1")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

candidate_files <- c(
  file.path(table_dir, "Figure1_country_ASDR_40plus_input.csv"),
  file.path("data", "processed", "gbd", "figure1_country_ASDR_40plus_input.csv")
)

fig1_input_file <- candidate_files[file.exists(candidate_files)][1]

if (is.na(fig1_input_file)) {
  stop(
    paste0(
      "Figure1_country_ASDR_40plus_input.csv was not found.\n",
      "Run 01_make_core_tables_40plus_allmeasures.R first, or use the included processed Figure 1 input."
    )
  )
}

fig1_country <- readr::read_csv(fig1_input_file, show_col_types = FALSE)

required_cols <- c("location_name", "cause_name", "iso3", "rate_40plus")
missing_cols <- setdiff(required_cols, names(fig1_country))

if (length(missing_cols) > 0) {
  stop(
    paste0(
      "Missing required columns in Figure 1 input: ",
      paste(missing_cols, collapse = ", ")
    )
  )
}

cat("Figure 1 input file:\n")
print(fig1_input_file)

cat("Figure 1 input rows by disease:\n")
fig1_country %>%
  count(cause_name) %>%
  print()

# -----------------------------
# 2. Adjustable layout parameters
# -----------------------------

# A and B panel gap. Increase if the two panels are still too close.
PANEL_GAP <- 0.06

# Relative height between main world map and inset strip.
# Smaller first value / larger second value makes insets closer and larger.
MAIN_MAP_HEIGHT <- 3.20
INSET_HEIGHT <- 1.15

# Output size
OUT_WIDTH <- 22
OUT_HEIGHT <- 8.4

# -----------------------------
# 3. Build world map
# -----------------------------

world <- tryCatch(
  {
    ne_countries(
      scale = "large",
      type = "map_units",
      returnclass = "sf"
    )
  },
  error = function(e) {
    message("Large Natural Earth map not available. Using medium scale map.")
    ne_countries(
      scale = "medium",
      returnclass = "sf"
    )
  }
)

# Ensure possible ISO columns exist
if (!"iso_a3" %in% names(world)) world$iso_a3 <- NA_character_
if (!"adm0_a3" %in% names(world)) world$adm0_a3 <- NA_character_
if (!"gu_a3" %in% names(world)) world$gu_a3 <- NA_character_

world <- world %>%
  filter(admin != "Antarctica") %>%
  mutate(
    iso3_join = case_when(
      !is.na(iso_a3) & iso_a3 != "-99" ~ iso_a3,
      !is.na(adm0_a3) & adm0_a3 != "-99" ~ adm0_a3,
      !is.na(gu_a3) & gu_a3 != "-99" ~ gu_a3,
      TRUE ~ NA_character_
    )
  ) %>%
  select(iso3_join, geometry) %>%
  st_make_valid()

map_ready <- world %>%
  left_join(fig1_country, by = c("iso3_join" = "iso3")) %>%
  filter(!is.na(cause_name))

cat("Mapped countries/territories by disease:\n")
map_ready %>%
  st_drop_geometry() %>%
  distinct(cause_name, location_name, iso3_join) %>%
  count(cause_name, name = "n_mapped_locations") %>%
  print()

# Check countries in data but not drawn by Natural Earth base map
world_iso <- world %>%
  st_drop_geometry() %>%
  distinct(iso3 = iso3_join) %>%
  filter(!is.na(iso3))

not_drawn <- fig1_country %>%
  anti_join(world_iso, by = "iso3") %>%
  distinct(location_name, iso3) %>%
  arrange(location_name)

write_csv(
  not_drawn,
  file.path(figure_dir, "Figure1_country_data_not_drawn_by_map_base.csv")
)

cat("Countries/territories in data but not drawn by map base:\n")
print(not_drawn, n = 100)

# -----------------------------
# 4. Helper functions
# -----------------------------

make_quantile_cuts <- function(x, n = 10) {
  
  brks <- quantile(
    x,
    probs = seq(0, 1, length.out = n + 1),
    na.rm = TRUE,
    names = FALSE
  )
  
  brks <- unique(brks)
  
  if (length(brks) < 3) {
    brks <- pretty(x, n = n)
  }
  
  brks[1] <- min(x, na.rm = TRUE) - 1e-8
  brks[length(brks)] <- max(x, na.rm = TRUE) + 1e-8
  
  return(brks)
}

create_panel_with_insets <- function(data, disease_name, panel_label) {
  
  sub_data <- data %>%
    filter(cause_name == disease_name)
  
  breaks <- make_quantile_cuts(sub_data$rate_40plus, n = 10)
  
  labels <- paste0(
    round(head(breaks, -1), 1),
    "-",
    round(tail(breaks, -1), 1)
  )
  
  sub_data <- sub_data %>%
    mutate(
      ASDR_cat = cut(
        rate_40plus,
        breaks = breaks,
        labels = labels,
        include.lowest = TRUE
      )
    )
  
  n_colors <- length(labels)
  
  fill_scale <- scale_fill_manual(
    values = rev(colorRampPalette(brewer.pal(11, "Spectral"))(n_colors)),
    name = "ASDR in 2021\nper 100,000 persons",
    guide = guide_legend(
      ncol = 2,
      byrow = TRUE,
      title.position = "top",
      keyheight = unit(0.30, "cm"),
      keywidth = unit(0.30, "cm"),
      label.theme = element_text(size = 5.3),
      title.theme = element_text(size = 6.3, face = "bold")
    ),
    na.value = "grey90",
    drop = FALSE
  )
  
  # -----------------------------
  # Main world map
  # Important:
  # Do NOT set xlim/ylim here when using Robinson projection.
  # Otherwise the main map can be clipped and disappear.
  # -----------------------------
  
  p_main <- ggplot(sub_data) +
    geom_sf(aes(fill = ASDR_cat), color = "black", linewidth = 0.035) +
    fill_scale +
    coord_sf(crs = "+proj=robin") +
    labs(title = panel_label) +
    theme_void() +
    theme(
      legend.position = c(0.115, 0.20),
      legend.background = element_rect(fill = "white", color = NA),
      plot.title = element_text(
        size = 12,
        face = "bold",
        hjust = 0.5,
        margin = margin(b = 2)
      ),
      plot.margin = margin(t = 0, r = 0, b = -5, l = 0, unit = "pt")
    )
  
  # -----------------------------
  # Inset map theme
  # -----------------------------
  
  inset_theme <- theme_void() +
    theme(
      legend.position = "none",
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.25
      ),
      plot.title = element_text(
        size = 4.2,
        hjust = 0.5,
        face = "bold",
        margin = margin(b = 1, t = 1)
      ),
      plot.margin = margin(t = -2, r = 0, b = 0, l = 0, unit = "pt")
    )
  
  make_inset <- function(coords, title) {
    ggplot(sub_data) +
      geom_sf(aes(fill = ASDR_cat), color = "black", linewidth = 0.035) +
      fill_scale +
      coord_sf(
        xlim = coords[1:2],
        ylim = coords[3:4],
        expand = FALSE
      ) +
      labs(title = title) +
      inset_theme
  }
  
  # -----------------------------
  # Inset coordinates
  # xmin, xmax, ymin, ymax
  # -----------------------------
  
  i1 <- make_inset(
    c(-95, -55, 5, 28),
    "Caribbean &\nCentral America"
  )
  
  i2 <- make_inset(
    c(38, 62, 12, 32),
    "Persian Gulf"
  )
  
  i3 <- make_inset(
    c(12, 32, 34, 48),
    "Balkan\nPeninsula"
  )
  
  i4 <- make_inset(
    c(90, 145, -12, 25),
    "Southeast Asia"
  )
  
  i_wafr <- make_inset(
    c(-18, 10, 0, 20),
    "West Africa"
  )
  
  i_emed <- make_inset(
    c(32, 45, 28, 38),
    "Eastern\nMediterranean"
  )
  
  i_neur <- make_inset(
    c(-5, 35, 48, 62),
    "Northern Europe"
  )
  
  i_pacific <- make_inset(
    c(130, 180, -25, 20),
    "Pacific\nIslands"
  )
  
  # -----------------------------
  # Combine West Africa + Eastern Mediterranean + Northern Europe block
  # -----------------------------
  
  block_top <- plot_grid(
    i_wafr,
    NULL,
    i_emed,
    nrow = 1,
    rel_widths = c(1.1, 0.08, 0.55),
    align = "h"
  )
  
  block_combined <- plot_grid(
    block_top,
    i_neur,
    ncol = 1,
    rel_heights = c(1, 1),
    align = "v"
  )
  
  # -----------------------------
  # Inset strip
  # -----------------------------
  
  inset_strip <- plot_grid(
    i1,
    i2,
    i3,
    i4,
    block_combined,
    i_pacific,
    nrow = 1,
    rel_widths = c(1.10, 0.68, 0.58, 1.55, 1.25, 1.35),
    align = "h"
  )
  
  # -----------------------------
  # Main panel: main map + inset strip
  # -----------------------------
  
  panel <- plot_grid(
    p_main,
    inset_strip,
    ncol = 1,
    rel_heights = c(MAIN_MAP_HEIGHT, INSET_HEIGHT),
    align = "v"
  )
  
  return(panel)
}

# -----------------------------
# 5. Generate A and B panels
# -----------------------------

panel_a <- create_panel_with_insets(
  map_ready,
  "Chronic kidney disease",
  "A. Chronic kidney disease"
)

panel_b <- create_panel_with_insets(
  map_ready,
  "Alzheimer's disease and other dementias",
  "B. Alzheimer's disease and other dementias"
)

# -----------------------------
# 6. Combine A and B panels
# -----------------------------

fig1_final <- plot_grid(
  panel_a,
  NULL,
  panel_b,
  nrow = 1,
  rel_widths = c(1, PANEL_GAP, 1),
  align = "h"
)

# -----------------------------
# 7. Save
# -----------------------------

ggsave(
  filename = file.path(figure_dir, "Figure1_40plus_ASDR_map_with_insets_final.pdf"),
  plot = fig1_final,
  width = OUT_WIDTH,
  height = OUT_HEIGHT,
  dpi = 300
)

ggsave(
  filename = file.path(figure_dir, "Figure1_40plus_ASDR_map_with_insets_final.tiff"),
  plot = fig1_final,
  width = OUT_WIDTH,
  height = OUT_HEIGHT,
  dpi = 600,
  compression = "lzw"
)

ggsave(
  filename = file.path(figure_dir, "Figure1_40plus_ASDR_map_with_insets_final.png"),
  plot = fig1_final,
  width = OUT_WIDTH,
  height = OUT_HEIGHT,
  dpi = 300
)

print(fig1_final)

cat("Done: final Figure 1 saved in output/figures/\n")
