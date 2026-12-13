# ============================================================
# STAS XGBoost
# SHAP FEATURE IMPORTANCE
# ============================================================

library(ggplot2)
library(dplyr)


# ============================================================
# 1. Feature labels
# ============================================================

feature_labels <- c(
  
  GDF15 = "GDF15",
  
  CAR = "CAR",
  
  CEA = "CEA",
  
  Cyfra21_1 = "CYFRA21-1",
  
  Peak1 = "Peak1",
  
  Peak3 = "Peak3",
  
  Peak9 = "Peak9"
  
)


# ============================================================
# 2. SHAP importance
# ============================================================

shap_importance_plot <- shap_importance %>%
  
  mutate(
    
    Feature_label =
      feature_labels[Feature],
    
    Feature_label =
      factor(
        Feature_label,
        levels =
          feature_labels[
            rev(feature_order)
          ]
      )
    
  )


# ============================================================
# 3. Plot
# ============================================================

p_shap_importance <- ggplot(
  
  shap_importance_plot,
  
  aes(
    
    x = Mean_ABS_SHAP,
    
    y = Feature_label
    
  )
  
) +
  
  geom_col(
    
    fill = "#E66101",
    
    width = 0.65
    
  ) +
  
  geom_text(
    
    aes(
      
      label =
        sprintf(
          "%.3f",
          Mean_ABS_SHAP
        )
      
    ),
    
    hjust = -0.15,
    
    size = 3.8
    
  ) +
  
  scale_x_continuous(
    
    expand =
      expansion(
        mult =
          c(
            0,
            0.12
          )
      )
    
  ) +
  
  labs(
    
    title =
      "SHAP Feature Importance",
    
    x =
      "Mean |SHAP value|",
    
    y =
      NULL
    
  ) +
  
  theme_classic(
    
    base_size = 13
    
  ) +
  
  theme(
    
    panel.border =
      element_rect(
        
        color = "black",
        
        fill = NA,
        
        linewidth = 0.8
        
      ),
    
    axis.line =
      element_blank(),
    
    plot.title =
      element_text(
        
        hjust = 0.5,
        
        face = "bold",
        
        size = 16
        
      ),
    
    axis.title.x =
      element_text(
        
        face = "bold",
        
        size = 13
        
      ),
    
    axis.text =
      element_text(
        
        color = "black",
        
        size = 11
        
      )
    
  )


print(
  p_shap_importance
)


# ============================================================
# 4. Save
# ============================================================

ggsave(
  
  "STAS_XGB_SHAP_Feature_Importance_FINAL.tiff",
  
  p_shap_importance,
  
  width = 7,
  
  height = 6,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
  
)


ggsave(
  
  "STAS_XGB_SHAP_Feature_Importance_FINAL.pdf",
  
  p_shap_importance,
  
  width = 7,
  
  height = 6,
  
  units = "in"
  
)