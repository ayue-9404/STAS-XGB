############################################################
# STAS Internal validation
# AUROC point estimate + 95% bootstrap CI
#
# Point:
#   AUROC
#
# Error bar:
#   95% bootstrap CI
############################################################


# ============================================================
# 1. Packages
# ============================================================

library(ggplot2)
library(dplyr)



# ============================================================
# 2. Read AUROC results
# ============================================================

val_auc <- read.csv(
  "STAS_8models_AUROC_validation_FINAL.csv"
)



# ============================================================
# 3. Model order
# XGB first
# ============================================================

model_order <- c(
  "XGB",
  "RF",
  "SVM",
  "GLM",
  "NN",
  "ADA",
  "KNN",
  "DT"
)



val_auc$Model <- factor(
  val_auc$Model,
  levels = model_order
)



# ============================================================
# 4. Colors
# ============================================================

roc_colors <- c(
  
  XGB = "#7E57C2",
  
  RF  = "#00A087",
  
  SVM = "#3C5488",
  
  GLM = "#E64B35",
  
  NN  = "#F39B7F",
  
  ADA = "#91D1C2",
  
  KNN = "#8491B4",
  
  DT  = "#4DBBD5"
  
)



# ============================================================
# 5. Plot
# ============================================================

p_internal_AUROC <- ggplot(
  
  val_auc,
  
  aes(
    
    x = Model,
    
    y = AUROC
    
  )
  
) +
  
  
  
  # 95% bootstrap CI error bar
  
  geom_errorbar(
    
    aes(
      
      ymin = CI_lower,
      
      ymax = CI_upper
      
    ),
    
    width = 0.18,
    
    linewidth = 0.9,
    
    color = "black"
    
  ) +
  
  
  
  # AUROC point estimate
  
  geom_point(
    
    aes(
      
      fill = Model
      
    ),
    
    shape = 21,
    
    size = 4.5,
    
    color = "black"
    
  ) +
  
  
  
  # reference line
  
  geom_hline(
    
    yintercept = 0.5,
    
    linetype = "dashed",
    
    linewidth = 0.5,
    
    color = "grey50"
    
  ) +
  
  
  
  scale_fill_manual(
    
    values = roc_colors
    
  ) +
  
  
  
  scale_y_continuous(
    
    limits = c(
      0.5,
      1
    ),
    
    breaks = seq(
      0.5,
      1,
      0.1
    ),
    
    expand = c(
      0,
      0
    )
    
  ) +
  
  
  
  labs(
    
    title =
      "Internal validation AUROC with 95% bootstrap CI",
    
    x = NULL,
    
    y = "AUROC"
    
  ) +
  
  
  
  theme_classic(
    
    base_size = 14
    
  ) +
  
  
  
  theme(
    
    plot.title =
      element_text(
        
        hjust = 0.5,
        
        face = "bold",
        
        size = 16
        
      ),
    
    
    axis.title =
      element_text(
        
        face = "bold"
        
      ),
    
    
    axis.text =
      element_text(
        
        color = "black"
        
      ),
    
    
    axis.text.x =
      element_text(
        
        angle = 45,
        
        hjust = 1,
        
        face = "bold"
        
      ),
    
    
    panel.border =
      element_rect(
        
        color = "black",
        
        fill = NA,
        
        linewidth = 0.8
        
      ),
    
    
    axis.line =
      element_blank(),
    
    
    legend.position = "none"
    
  )



print(p_internal_AUROC)



# ============================================================
# 6. Save
# ============================================================


ggsave(
  
  "STAS_Internal_validation_AUROC_bootstrap_CI.tiff",
  
  p_internal_AUROC,
  
  width = 8,
  
  height = 6,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
  
)


ggsave(
  
  "STAS_Internal_validation_AUROC_bootstrap_CI.pdf",
  
  p_internal_AUROC,
  
  width = 8,
  
  height = 6,
  
  units = "in"
  
)