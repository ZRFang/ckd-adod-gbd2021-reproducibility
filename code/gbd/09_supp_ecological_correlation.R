# Public repository note: original local working comment translated or removed.
library(ggplot2)
library(ggrepel)  # Public repository note: local working comment removed.

# Public repository note: original local working comment translated or removed.
# -----------------------------------------------------------
data <- data.frame(
  Name = c(
    # Public repository note: original local working comment translated or removed.
    'Andean Latin America', 'Australasia', 'Caribbean', 'Central Asia',
    'Central Europe', 'Central Latin America', 'Central Sub-Saharan Africa',
    'East Asia', 'Eastern Europe', 'Eastern Sub-Saharan Africa',
    'High-income Asia Pacific', 'High-income North America',
    'North Africa and Middle East', 'Oceania', 'South Asia',
    'Southeast Asia', 'Southern Latin America', 'Southern Sub-Saharan Africa',
    'Tropical Latin America', 'Western Europe', 'Western Sub-Saharan Africa',
    # Public repository note: original local working comment translated or removed.
    'High SDI', 'High-middle SDI', 'Middle SDI', 'Low-middle SDI', 'Low SDI',
    # Public repository note: original local working comment translated or removed.
    'Global'
  ),
  CKD_ASR = c(
    872.44, 216.61, 735.85, 493.20, 266.92, 1171.14, 1124.70,
    322.36, 204.68, 948.36, 235.57, 508.81, 846.64, 699.04,
    540.57, 846.26, 515.22, 895.96, 516.97, 241.72, 930.73,
    358.51, 324.64, 596.45, 686.98, 791.80,  # Public repository note: local working comment removed.
    529.62  # Public repository note: local working comment removed.
  ),
  ADOD_ASR = c(
    272.02, 405.09, 313.56, 379.25, 386.04, 335.60, 591.41,
    555.11, 396.72, 460.68, 461.33, 499.20, 476.29, 397.82,
    308.27, 418.63, 368.23, 408.97, 503.17, 443.24, 320.74,
    460.75, 481.70, 455.35, 360.40, 383.04,  # Public repository note: local working comment removed.
    450.98  # Public repository note: local working comment removed.
  ),
  Type = c(
    rep("Region", 21),  # Public repository note: local working comment removed.
    rep("SDI", 5),  # Public repository note: local working comment removed.
    "Global"  # Public repository note: local working comment removed.
  )
)

# Public repository note: original local working comment translated or removed.
# -----------------------------------------------------------
p <- ggplot(data, aes(x = log(CKD_ASR), y = log(ADOD_ASR))) +
  
  # Public repository note: original local working comment translated or removed.
  geom_point(aes(color = Type, size = Type, shape = Type), alpha = 0.8) +
  
  # Public repository note: original local working comment translated or removed.
  scale_color_manual(values = c("Global" = "black", "Region" = "grey70", "SDI" = "#E41A1C")) +
  
  # Public repository note: original local working comment translated or removed.
  scale_size_manual(values = c("Global" = 5, "Region" = 3, "SDI" = 4)) +
  
  # Public repository note: original local working comment translated or removed.
  scale_shape_manual(values = c("Global" = 18, "Region" = 16, "SDI" = 17)) +
  
  # Public repository note: original local working comment translated or removed.
  geom_smooth(data = subset(data, Type == "Region"), method = "lm", 
              color = "grey50", linetype = "dashed", se = TRUE, alpha=0.1) +
  
  # Public repository note: original local working comment translated or removed.
  geom_text_repel(aes(label = Name), size = 3, max.overlaps = 20) +
  
  # Public repository note: original local working comment translated or removed.
  theme_bw() +
  labs(
    title = "Ecological association between CKD and ADOD ASDRs, 2021",
    subtitle = "Log-transformed Age-Standardized DALY Rates across 21 GBD Regions and SDI Quintiles",
    x = "Log Age-Standardized DALY Rate of CKD",
    y = "Log Age-Standardized DALY Rate of ADOD",
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "bottom"
  )

# Public repository note: original local working comment translated or removed.
print(p)

# Public repository note: original local working comment translated or removed.
ggsave("Correlation_Plot.pdf", width = 10, height = 7)
# ===========================================================
# Public repository note: original local working comment translated or removed.
# ===========================================================

# Public repository note: original local working comment translated or removed.
region_data <- subset(data, Type == "Region")

# Public repository note: original local working comment translated or removed.
res <- cor.test(log(region_data$CKD_ASR), log(region_data$ADOD_ASR), method = "pearson")

# Public repository note: original local working comment translated or removed.
print(res)

# Public repository note: original local working comment translated or removed.
r_value <- res$estimate
p_value <- res$p.value

cat("Correlation coefficient (r):", r_value, "\n")
cat("P-value:", p_value, "\n")
# Public repository note: original local working comment translated or removed.
label_text <- paste0("r = ", round(r_value, 3), "\n", 
                     "p = ", round(p_value, 3))

# Public repository note: original local working comment translated or removed.
p + annotate("text", x = 5.5, y = 5.5, label = label_text, size = 3, fontface = "italic")
