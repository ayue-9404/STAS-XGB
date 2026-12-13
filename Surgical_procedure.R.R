# =====================================================
# Surgical Procedure × STAS
# Violin + Individual Points
#
# STAS- = light yellow
# STAS+:
#   Lobectomy = pink
#   Segmentectomy = blue
#
# Legend moved to TOP of plot
# =====================================================


# =====================================================
# 1. Packages
# =====================================================

library(readxl)
library(dplyr)
library(ggplot2)
library(ggpubr)


# =====================================================
# 2. Read data
# =====================================================

data <- read_excel("手术方式.xlsx")


# =====================================================
# 3. Rename probability
# =====================================================

data <- data %>%
  rename(
    prob = `The final serum-integrated model`
  )


# =====================================================
# 4. Surgical procedure grouping
# =====================================================

data <- data %>%
  mutate(
    
    Surgery = case_when(
      
      手术方式 == "肺叶切除" ~ "Lobectomy",
      
      手术方式 == "肺段切除" ~ "Segmentectomy",
      
      TRUE ~ NA_character_
      
    )
  )


# =====================================================
# 5. STAS grouping
#
# 0 = STAS-
# 1 = STAS+
# =====================================================

data <- data %>%
  mutate(
    
    STAS_group = case_when(
      
      STAS == 0 ~ "STAS-",
      
      STAS == 1 ~ "STAS+",
      
      TRUE ~ NA_character_
      
    )
  )


# =====================================================
# 6. Factor order
# =====================================================

data$Surgery <- factor(
  
  data$Surgery,
  
  levels = c(
    "Lobectomy",
    "Segmentectomy"
  )
)


data$STAS_group <- factor(
  
  data$STAS_group,
  
  levels = c(
    "STAS-",
    "STAS+"
  )
)


# =====================================================
# 7. Remove missing values
# =====================================================

plot_data <- data %>%
  filter(
    !is.na(Surgery),
    !is.na(STAS_group),
    !is.na(prob)
  )


# =====================================================
# 8. Create plotting group
# =====================================================

plot_data <- plot_data %>%
  mutate(
    
    Plot_group = case_when(
      
      STAS_group == "STAS-" ~ "STAS-",
      
      STAS_group == "STAS+" &
        Surgery == "Lobectomy" ~ "STAS+ Lobectomy",
      
      STAS_group == "STAS+" &
        Surgery == "Segmentectomy" ~ "STAS+ Segmentectomy",
      
      TRUE ~ NA_character_
      
    )
  )


plot_data$Plot_group <- factor(
  
  plot_data$Plot_group,
  
  levels = c(
    "STAS-",
    "STAS+ Lobectomy",
    "STAS+ Segmentectomy"
  )
)


# =====================================================
# 9. Sample size
# =====================================================

cat("\n========================================\n")
cat("Sample size by Surgical procedure and STAS\n")
cat("========================================\n\n")


print(
  table(
    plot_data$Surgery,
    plot_data$STAS_group
  )
)


# =====================================================
# 10. Wilcoxon test
# =====================================================

p_results <- plot_data %>%
  
  group_by(Surgery) %>%
  
  summarise(
    
    p_value = wilcox.test(
      prob ~ STAS_group,
      exact = FALSE
    )$p.value,
    
    .groups = "drop"
    
  )


# =====================================================
# 11. P-value labels
# =====================================================

p_results <- p_results %>%
  
  mutate(
    
    p_label = case_when(
      
      p_value < 0.001 ~ "P < 0.001",
      
      p_value < 0.01 ~ "P < 0.01",
      
      TRUE ~ paste0(
        "P = ",
        sprintf(
          "%.3f",
          p_value
        )
      )
      
    )
    
  )


# =====================================================
# 12. Bracket positions
# =====================================================

p_results <- p_results %>%
  
  mutate(
    
    xmin = case_when(
      
      Surgery == "Lobectomy" ~ 0.85,
      
      Surgery == "Segmentectomy" ~ 1.85
      
    ),
    
    
    xmax = case_when(
      
      Surgery == "Lobectomy" ~ 1.15,
      
      Surgery == "Segmentectomy" ~ 2.15
      
    )
    
  )


# =====================================================
# 13. P-value vertical positions
# =====================================================

p_results <- p_results %>%
  
  mutate(
    
    y.position = case_when(
      
      Surgery == "Lobectomy" ~ 1.10,
      
      Surgery == "Segmentectomy" ~ 1.25
      
    )
    
  )


# =====================================================
# 14. group1 / group2
# =====================================================

p_results$group1 <- "STAS-"

p_results$group2 <- "STAS+"


# =====================================================
# 15. Print statistical results
# =====================================================

cat("\n========================================\n")
cat("Wilcoxon test: STAS- vs STAS+\n")
cat("========================================\n\n")


print(
  
  p_results %>%
    select(
      Surgery,
      p_value,
      p_label
    )
  
)


# =====================================================
# 16. Plot
# =====================================================

p <- ggplot(
  
  plot_data,
  
  aes(
    x = Surgery,
    y = prob,
    fill = Plot_group
  )
  
) +
  
  
  # ===================================================
# Violin
# ===================================================

geom_violin(
  
  position = position_dodge(
    width = 0.72
  ),
  
  width = 0.55,
  
  trim = FALSE,
  
  linewidth = 0.75,
  
  alpha = 0.85
  
) +
  
  
  # ===================================================
# Individual points
# ===================================================

geom_point(
  
  aes(
    group = Plot_group
  ),
  
  position = position_jitterdodge(
    
    jitter.width = 0.06,
    
    dodge.width = 0.72
    
  ),
  
  size = 0.85,
  
  alpha = 0.25,
  
  colour = "black"
  
) +
  
  
  # ===================================================
# P-value brackets
# ===================================================

stat_pvalue_manual(
  
  p_results,
  
  label = "p_label",
  
  xmin = "xmin",
  
  xmax = "xmax",
  
  y.position = "y.position",
  
  tip.length = 0.015,
  
  bracket.size = 0.7,
  
  size = 4.0,
  
  inherit.aes = FALSE
  
) +
  
  
  # ===================================================
# Colors
# ===================================================

scale_fill_manual(
  
  values = c(
    
    "STAS-" = "#F9E79F",
    
    "STAS+ Lobectomy" = "#F3A6B8",
    
    "STAS+ Segmentectomy" = "#6FA8DC"
    
  ),
  
  
  labels = c(
    
    "STAS-",
    
    "STAS+ (Lobectomy)",
    
    "STAS+ (Segmentectomy)"
    
  ),
  
  
  name = "STAS / Surgical procedure"
  
) +
  
  
  # ===================================================
# X axis
# ===================================================

scale_x_discrete(
  
  labels = c(
    
    "Lobectomy",
    
    "Segmentectomy"
    
  )
  
) +
  
  
  # ===================================================
# Y axis
# ===================================================

scale_y_continuous(
  
  limits = c(
    0,
    1.50
  ),
  
  breaks = seq(
    0,
    1.4,
    by = 0.2
  ),
  
  expand = c(
    0,
    0
  )
  
) +
  
  
  # ===================================================
# Labels
# ===================================================

labs(
  
  x = "Surgical procedure",
  
  y = "Predicted probability"
  
) +
  
  
  # ===================================================
# Theme
# ===================================================

theme_classic(
  base_size = 16
) +
  
  
  theme(
    
    # -----------------------------------------------
    # Background
    # -----------------------------------------------
    
    panel.background = element_blank(),
    
    panel.grid = element_blank(),
    
    
    # -----------------------------------------------
    # Border
    # -----------------------------------------------
    
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.9
    ),
    
    
    # -----------------------------------------------
    # Legend
    # -----------------------------------------------
    
    legend.position = "top",
    
    legend.direction = "horizontal",
    
    legend.title = element_text(
      size = 13
    ),
    
    legend.text = element_text(
      size = 12
    ),
    
    legend.margin = margin(
      b = 5
    ),
    
    
    # -----------------------------------------------
    # X axis
    # -----------------------------------------------
    
    axis.text.x = element_text(
      size = 14,
      colour = "black"
    ),
    
    axis.title.x = element_text(
      size = 16
    ),
    
    
    # -----------------------------------------------
    # Y axis
    # -----------------------------------------------
    
    axis.text.y = element_text(
      size = 14,
      colour = "black"
    ),
    
    axis.title.y = element_text(
      size = 16
    ),
    
    
    # -----------------------------------------------
    # Margins
    # -----------------------------------------------
    
    plot.margin = margin(
      15,
      20,
      20,
      15
    )
    
  )


# =====================================================
# 17. Display
# =====================================================

print(p)


# =====================================================
# 18. Save PNG
# =====================================================

ggsave(
  
  "Surgical_procedure_STAS_probability_violin.png",
  
  p,
  
  width = 9,
  
  height = 7,
  
  dpi = 600
  
)


# =====================================================
# 19. Save TIFF
# =====================================================

ggsave(
  
  "Surgical_procedure_STAS_probability_violin.tiff",
  
  p,
  
  width = 9,
  
  height = 7,
  
  dpi = 600,
  
  compression = "lzw"
  
)


# =====================================================
# 20. Save PDF
# =====================================================

ggsave(
  
  "Surgical_procedure_STAS_probability_violin.pdf",
  
  p,
  
  width = 9,
  
  height = 7
  
)
```
