# ============================================================
# Figure 8 - original-style layout
# Standard GBD ASDR projection, 1990-2040
# Panels changed from (A)(B) to (a)(b)
# ============================================================

library(dplyr)
library(ggplot2)
library(patchwork)

# Public repository note: original local working comment translated or removed.
# asdr_data      = historical standard GBD ASDR, 1990-2021
# forecast_data = projected standard GBD ASDR, 2022-2040
#
# Public repository note: original local working comment translated or removed.
asdr_data <- read.csv(file.path("data", "raw_public", "gbd", "historical_standard_GBD_ASDR_1990_2021.csv"))
forecast_data <- read.csv(file.path("data", "processed", "gbd", "forecast_standard_GBD_ASDR_2022_2040.csv"))

out_dir <- file.path("reproduced_outputs", "prediction_standard_gbd_asdr")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ---------- location order and colors ----------

location_levels <- c(
  "High SDI",
  "High-middle SDI",
  "Middle SDI",
  "Low-middle SDI",
  "Low SDI",
  "Global"
)

# Public repository note: original local working comment translated or removed.
location_colors <- c(
  "High SDI"        = "#3B4CC0",
  "High-middle SDI" = "#6BAED6",
  "Middle SDI"      = "#FB6A4A",
  "Low-middle SDI"  = "#F8766D",
  "Low SDI"         = "#B2182B",
  "Global"          = "#000000"
)

location_fills <- c(
  "High SDI"        = "#3B4CC0",
  "High-middle SDI" = "#6BAED6",
  "Middle SDI"      = "#FB6A4A",
  "Low-middle SDI"  = "#F8766D",
  "Low SDI"         = "#B2182B",
  "Global"          = "#000000"
)

# ---------- prepare plotting data ----------

hist_plot <- asdr_data %>%
  transmute(
    disease,
    location_name,
    year,
    asdr = asdr
  ) %>%
  mutate(
    location_name = factor(location_name, levels = location_levels)
  )

fc_plot <- forecast_data %>%
  transmute(
    disease,
    location_name,
    year,
    asdr = projected_asdr,
    lower_95 = lower_95,
    upper_95 = upper_95
  ) %>%
  mutate(
    location_name = factor(location_name, levels = location_levels)
  )

# ---------- one-panel plotting function ----------

make_panel <- function(disease_name, panel_title) {
  
  hist_df <- hist_plot %>% filter(disease == disease_name)
  fc_df   <- fc_plot %>% filter(disease == disease_name)
  
  ggplot() +
    # 95% prediction interval
    geom_ribbon(
      data = fc_df,
      aes(
        x = year,
        ymin = lower_95,
        ymax = upper_95,
        fill = location_name,
        group = location_name
      ),
      alpha = 0.16,
      color = NA
    ) +
    
    # observed line
    geom_line(
      data = hist_df,
      aes(
        x = year,
        y = asdr,
        color = location_name,
        group = location_name
      ),
      linewidth = 0.9
    ) +
    
    # projected dashed line
    geom_line(
      data = fc_df,
      aes(
        x = year,
        y = asdr,
        color = location_name,
        group = location_name
      ),
      linewidth = 0.9,
      linetype = "dashed"
    ) +
    
    # vertical split line at 2021
    geom_vline(
      xintercept = 2021,
      linetype = "dotted",
      linewidth = 0.6,
      color = "gray40"
    ) +
    
    scale_color_manual(
      values = location_colors,
      breaks = location_levels,
      name = NULL
    ) +
    scale_fill_manual(
      values = location_fills,
      breaks = location_levels,
      name = NULL
    ) +
    scale_x_continuous(
      breaks = c(1990, 2000, 2010, 2020, 2030, 2040),
      limits = c(1990, 2040),
      expand = expansion(mult = c(0.01, 0.02))
    ) +
    labs(
      title = panel_title,
      x = "Year",
      y = "ASDR (per 100,000)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        hjust = 0.5,
        face = "bold",
        size = 12,
        lineheight = 1.05
      ),
      axis.title = element_text(size = 11),
      axis.text = element_text(size = 9, color = "gray25"),
      panel.grid.major = element_line(color = "gray88", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      legend.text = element_text(size = 9),
      legend.key.width = unit(1.4, "cm"),
      plot.margin = margin(8, 8, 8, 8)
    )
}

# ---------- create panels ----------

p_ckd <- make_panel(
  disease_name = "CKD",
  panel_title = "(a) Chronic Kidney Disease:\nASDR Forecast 2022-2040"
)

p_adod <- make_panel(
  disease_name = "ADOD",
  panel_title = "(b) Alzheimer's Disease and Other Dementias:\nASDR Forecast 2022-2040"
)

# ---------- combine panels ----------

fig8_original_style <- p_ckd + p_adod +
  plot_layout(ncol = 2, guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

print(fig8_original_style)

# ---------- save figure ----------

ggsave(
  filename = file.path(out_dir, "Figure8_ARIMA_standard_GBD_ASDR_original_style.png"),
  plot = fig8_original_style,
  width = 11,
  height = 5.6,
  dpi = 600
)

ggsave(
  filename = file.path(out_dir, "Figure8_ARIMA_standard_GBD_ASDR_original_style.pdf"),
  plot = fig8_original_style,
  width = 11,
  height = 5.6
)

ggsave(
  filename = file.path(out_dir, "Figure8_ARIMA_standard_GBD_ASDR_original_style.tiff"),
  plot = fig8_original_style,
  width = 11,
  height = 5.6,
  dpi = 600,
  compression = "lzw"
)

