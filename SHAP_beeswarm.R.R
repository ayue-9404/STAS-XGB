# ============================================================
# STAS XGBoost
# TRUE SHAP BEESWARM
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)


# ============================================================
# 1. Long format
# ============================================================

shap_beeswarm <- data.frame(
  
  Patient =
    seq_len(
      nrow(X)
    ),
  
  X,
  
  shap_values
  
)


# ============================================================
# 2. Convert to long format
# ============================================================

shap_long_bee <- shap_beeswarm %>%
  
  pivot_longer(
    
    cols =
      all_of(xvars),
    
    names_to =
      "Feature",
    
    values_to =
      "FeatureValue"
    
  )


# ============================================================
# 3. SHAP values corresponding to feature
# ============================================================

shap_long_value <- shap_values %>%
  
  mutate(
    
    Patient =
      seq_len(
        nrow(.)
      )
    
  ) %>%
  
  pivot_longer(
    
    cols =
      all_of(xvars),
    
    names_to =
      "Feature",
    
    values_to =
      "SHAP"
    
  )


# ============================================================
# 4. Merge
# ============================================================

shap_bee <- shap_long_bee %>%
  
  left_join(
    
    shap_long_value,
    
    by =
      c(
        "Patient",
        "Feature"
      )
    
  )


# ============================================================
# 5. Feature order
# ============================================================

shap_bee$Feature <- factor(
  
  shap_bee$Feature,
  
  levels =
    rev(feature_order)
  
)


# ============================================================
# 6. Beeswarm-like vertical jitter
# ============================================================

set.seed(1234)

shap_bee <- shap_bee %>%
  
  group_by(Feature) %>%
  
  mutate(
    
    y =
      as.numeric(Feature) +
      
      runif(
        n(),
        -0.23,
        0.23
      )
    
  ) %>%
  
  ungroup()


# ============================================================
# 7. Plot
# ============================================================

p_shap_bee <- ggplot(
  
  shap_bee,
  
  aes(
    
    x = SHAP,
    
    y = y,
    
    color = FeatureValue
    
  )
  
) +
  
  geom_vline(
    
    xintercept = 0,
    
    linetype = "dashed",
    
    color = "black",
    
    linewidth = 0.7
    
  ) +
  
  geom_point(
    
    alpha = 0.65,
    
    size = 1.8
    
  ) +
  
  scale_y_continuous(
    
    breaks =
      seq_along(feature_order),
    
    labels =
      feature_labels[
        rev(feature_order)
      ],
    
    expand =
      expansion(
        mult =
          c(
            0.02,
            0.02
          )
      )
    
  ) +
  
  scale_color_gradient(
    
    low =
      "#2166AC",
    
    high =
      "#B2182B",
    
    name =
      "Feature value"
    
  ) +
  
  labs(
    
    title =
      "SHAP Beeswarm Plot",
    
    x =
      "SHAP value",
    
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
        
        size = 10.5
        
      ),
    
    legend.position =
      "right"
    
  )


print(
  p_shap_bee
)


# ============================================================
# 8. Save
# ============================================================

ggsave(
  
  "STAS_XGB_SHAP_Beeswarm_FINAL.tiff",
  
  p_shap_bee,
  
  width = 8,
  
  height = 7,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
  
)


ggsave(
  
  "STAS_XGB_SHAP_Beeswarm_FINAL.pdf",
  
  p_shap_bee,
  
  width = 8,
  
  height = 7,
  
  units = "in"
  
)