# =====================================================
# Adenocarcinoma subtype × STAS
# Violin + Individual Points
#
# STAS- = light yellow
#
# STAS+:
#   Lepidic        = pink
#   Acinar         = green
#   Complex glandular = blue
#   Micropapillary = purple
#   Solid          = orange
#
# Same style as Surgical Procedure × STAS figure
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

data <- read_excel("亚型.xlsx")


# =====================================================
# 3. Rename probability
# =====================================================

data <- data %>%
  rename(
    prob = `The final serum-integrated model`
  )


# =====================================================
# 4. Adenocarcinoma subtype grouping
#
# Actual column name:
# 腺癌亚型
# =====================================================

data <- data %>%
  mutate(
    
    Subtype = case_when(
      
      腺癌亚型 == "附壁状" ~ "Lepidic",
      
      腺癌亚型 == "腺泡状" ~ "Acinar",
      
      腺癌亚型 == "复杂腺样" ~ "Complex glandular",
      
      腺癌亚型 == "微乳头状" ~ "Micropapillary",
      
      腺癌亚型 == "实体状" ~ "Solid",
      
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

data$Subtype <- factor(
  
  data$Subtype,
  
  levels = c(
    "Lepidic",
    "Acinar",
    "Complex glandular",
    "Micropapillary",
    "Solid"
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
    !is.na(Subtype),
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
        Subtype == "Lepidic" ~ "STAS+ Lepidic",
      
      STAS_group == "STAS+" &
        Subtype == "Acinar" ~ "STAS+ Acinar",
      
      STAS_group == "STAS+" &
        Subtype == "Complex glandular" ~
        "STAS+ Complex glandular",
      
      STAS_group == "STAS+" &
        Subtype == "Micropapillary" ~
        "STAS+ Micropapillary",
      
      STAS_group == "STAS+" &
        Subtype == "Solid" ~ "STAS+ Solid",
      
      TRUE ~ NA_character_
      
    )
    
  )


# =====================================================
# 9. Plot group order
# =====================================================

plot_data$Plot_group <- factor(
  
  plot_data$Plot_group,
  
  levels = c(
    
    "STAS-",
    
    "STAS+ Lepidic",
    
    "STAS+ Acinar",
    
    "STAS+ Complex glandular",
    
    "STAS+ Micropapillary",
    
    "STAS+ Solid"
    
  )
)


# =====================================================
# 10. Sample size
# =====================================================

cat("\n========================================\n")
cat("Sample size by Adenocarcinoma subtype and STAS\n")
cat("========================================\n\n")


print(
  
  table(
    plot_data$Subtype,
    plot_data$STAS_group
  )
  
)


# =====================================================
# 11. Wilcoxon test
# =====================================================

p_results <- plot_data %>%
  
  group_by(Subtype) %>%
  
  summarise(
    
    p_value = wilcox.test(
      prob ~ STAS_group,
      exact = FALSE
    )$p.value,
    
    .groups = "drop"
    
  )


# =====================================================
# 12. P-value labels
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
# 13. Bracket positions
# =====================================================

p_results <- p_results %>%
  
  mutate(
    
    xmin = case_when(
      
      Subtype == "Lepidic" ~ 0.85,
      
      Subtype == "Acinar" ~ 1.85,
      
      Subtype == "Complex glandular" ~ 2.85,
      
      Subtype == "Micropapillary" ~ 3.85,
      
      Subtype == "Solid" ~ 4.85
      
    ),
    
    
    xmax = case_when(
      
      Subtype == "Lepidic" ~ 1.15,
      
      Subtype == "Acinar" ~ 2.15,
      
      Subtype == "Complex glandular" ~ 3.15,
      
      Subtype == "Micropapillary" ~ 4.15,
      
      Subtype == "Solid" ~ 5.15
      
    )
    
  )


# =====================================================
# 14. P-value vertical positions
# =====================================================

p_results <- p_results %>%
  
  mutate(
    
    y.position = case_when(
      
      Subtype == "Lepidic" ~ 1.08,
      
      Subtype == "Acinar" ~ 1.16,
      
      Subtype == "Complex glandular" ~ 1.24,
      
      Subtype == "Micropapillary" ~ 1.32,
      
      Subtype == "Solid" ~ 1.40
      
    )
    
  )


# =====================================================
# 15. group1 / group2
# =====================================================

p_results$group1 <- "STAS-"

p_results$group2 <- "STAS+"


# =====================================================
# 16. Print statistical results
# =====================================================

cat("\n========================================\n")
cat("Wilcoxon test: STAS- vs STAS+\n")
cat("========================================\n\n")


print(
  
  p_results %>%
    select(
      Subtype,
      p_value,
      p_label
    )
  
)


# =====================================================
# 17. Plot
# =====================================================

p <- ggplot(
  
  plot_data,
  
  aes(
    x = Subtype,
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
    
    "STAS+ Lepidic" = "#F3A6B8",
    
    "STAS+ Acinar" = "#7BC67B",
    
    "STAS+ Complex glandular" = "#6FA8DC",
    
    "STAS+ Micropapillary" = "#B39DDB",
    
    "STAS+ Solid" = "#F4A261"
    
  ),
  
  
  labels = c(
    
    "STAS-",
    
    "STAS+ (Lepidic)",
    
    "STAS+ (Acinar)",
    
    "STAS+ (Complex glandular)",
    
    "STAS+ (Micropapillary)",
    
    "STAS+ (Solid)"
    
  ),
  
  
  name = "STAS / Adenocarcinoma subtype"
  
) +
  
  
  # ===================================================
# X axis
# ===================================================

scale_x_discrete(
  
  labels = c(
    
    "Lepidic",
    
    "Acinar",
    
    "Complex\nglandular",
    
    "Micropapillary",
    
    "Solid"
    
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
  
  x = "Adenocarcinoma subtype",
  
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
      
      size = 12,
      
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
# 18. Display
# =====================================================

print(p)


# =====================================================
# 19. Save PNG
# =====================================================

ggsave(
  
  "Adenocarcinoma_subtype_STAS_probability_violin.png",
  
  p,
  
  width = 11,
  
  height = 7,
  
  dpi = 600
  
)


# =====================================================
# 20. Save TIFF
# =====================================================

ggsave(
  
  "Adenocarcinoma_subtype_STAS_probability_violin.tiff",
  
  p,
  
  width = 11,
  
  height = 7,
  
  dpi = 600,
  
  compression = "lzw"
  
)


# =====================================================
# 21. Save PDF
# =====================================================

ggsave(
  
  "Adenocarcinoma_subtype_STAS_probability_violin.pdf",
  
  p,
  
  width = 11,
  
  height = 7
  
)