# ============================================================
# External validation ROC curve
# Same style as Training/Validation ROC
# ============================================================

library(pROC)
library(ggplot2)
library(dplyr)


# ============================================================
# 1. 模型顺序
# ============================================================

model_order <- c(
  "GLM",
  "DT",
  "RF",
  "SVM",
  "XGB",
  "NN",
  "KNN",
  "ADA"
)


# ============================================================
# 2. 读取外部ROC和AUROC
# ============================================================

roc_external <- readRDS(
  "STAS_8models_ROC_external.rds"
)


external_auc <- read.csv(
  "STAS_8models_AUROC_external.csv",
  stringsAsFactors = FALSE
)


# ============================================================
# 3. 配色
# ============================================================

roc_colors <- c(
  GLM = "#E64B35",
  DT  = "#4DBBD5",
  RF  = "#00A087",
  SVM = "#3C5488",
  XGB = "#7E57C2",
  NN  = "#F39B7F",
  KNN = "#8491B4",
  ADA = "#91D1C2"
)


# ============================================================
# 4. ROC线宽
# ============================================================

roc_width <- c(
  GLM = 0.9,
  DT  = 0.9,
  RF  = 0.9,
  SVM = 0.9,
  XGB = 1.6,
  NN  = 0.9,
  KNN = 0.9,
  ADA = 0.9
)


# ============================================================
# 5. 平滑ROC
# ============================================================

smooth_external_df <- data.frame()


for(m in model_order){
  
  smooth_obj <- smooth(
    roc_external[[m]],
    method = "binormal"
  )
  
  
  temp <- data.frame(
    
    Model = m,
    
    FPR = 1 - smooth_obj$specificities,
    
    TPR = smooth_obj$sensitivities
    
  )
  
  
  smooth_external_df <- rbind(
    smooth_external_df,
    temp
  )
}



# ============================================================
# 6. AUROC标签
# ============================================================

external_auc <- external_auc %>%
  
  mutate(
    
    label = paste0(
      
      Model,
      
      "  AUROC = ",
      
      sprintf("%.3f", AUROC),
      
      " (",
      
      sprintf("%.3f", CI_lower),
      
      "–",
      
      sprintf("%.3f", CI_upper),
      
      ")"
      
    )
    
  )


legend_external <- external_auc$label

names(
  legend_external
) <- external_auc$Model



# ============================================================
# 7. 绘图
# ============================================================

p_external <- ggplot() +
  
  
  geom_line(
    
    data = smooth_external_df,
    
    aes(
      x = FPR,
      y = TPR,
      color = Model,
      linewidth = Model
    ),
    
    lineend = "round"
    
  ) +
  
  
  geom_abline(
    
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "grey55",
    linewidth = 0.5
    
  ) +
  
  
  scale_color_manual(
    
    values = roc_colors,
    breaks = model_order,
    labels = legend_external
    
  ) +
  
  
  scale_linewidth_manual(
    
    values = roc_width,
    guide = "none"
    
  ) +
  
  
  scale_x_continuous(
    
    limits=c(0,1),
    
    breaks=seq(0,1,0.2),
    
    expand=c(0,0)
    
  ) +
  
  
  scale_y_continuous(
    
    limits=c(0,1),
    
    breaks=seq(0,1,0.2),
    
    expand=c(0,0)
    
  ) +
  
  
  labs(
    
    title="External validation cohort",
    
    x="1 - Specificity",
    
    y="Sensitivity",
    
    color=NULL
    
  ) +
  
  
  coord_equal() +
  
  
  theme_classic(
    base_size=13
  ) +
  
  
  theme(
    
    plot.title = element_text(
      hjust=0.5,
      face="bold",
      size=15
    ),
    
    
    axis.title = element_text(
      face="bold",
      size=13
    ),
    
    
    axis.text = element_text(
      color="black",
      size=11
    ),
    
    
    panel.border = element_rect(
      color="black",
      fill=NA,
      linewidth=0.8
    ),
    
    
    axis.line = element_blank(),
    
    
    legend.position=c(
      0.68,
      0.27
    ),
    
    
    legend.background=element_blank(),
    
    legend.key=element_blank(),
    
    legend.text=element_text(
      size=8.5
    ),
    
    legend.spacing.y=unit(
      0.08,
      "cm"
    )
    
  )


# ============================================================
# 8. 显示
# ============================================================

print(p_external)



# ============================================================
# 9. 保存
# ============================================================

ggsave(
  "STAS_8models_ROC_External_Smooth.tiff",
  p_external,
  width=7.5,
  height=7.5,
  units="in",
  dpi=600,
  compression="lzw"
)


ggsave(
  "STAS_8models_ROC_External_Smooth.pdf",
  p_external,
  width=7.5,
  height=7.5,
  units="in"
)


# 保存坐标

write.csv(
  smooth_external_df,
  "STAS_8models_ROC_External_Smooth_coordinates.csv",
  row.names=FALSE
)