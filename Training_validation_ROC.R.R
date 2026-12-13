# ============================================================
# STAS 8 Models
# Smooth ROC Curves
# Training + Validation
#
# 不显示95% CI阴影
# 保留AUROC及95% CI文字标签
# ============================================================


# ============================================================
# 0. 加载包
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
# 2. 彩色配色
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
# 3. ROC曲线宽度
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
# 4. 检查文件
# ============================================================

required_files <- c(
  "STAS_8models_ROC_training_FINAL.rds",
  "STAS_8models_AUROC_training_FINAL.csv",
  "STAS_8models_ROC_validation_FINAL.rds",
  "STAS_8models_AUROC_validation_FINAL.csv"
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (
  length(missing_files) > 0
) {
  
  cat(
    "\n以下文件不存在：\n"
  )
  
  print(
    missing_files
  )
  
  stop(
    "\n请检查 getwd()，并确认文件在当前工作目录。"
  )
}


# ============================================================
# 5. 读取 Training ROC
# ============================================================

roc_train_list <- readRDS(
  "STAS_8models_ROC_training_FINAL.rds"
)

train_auc_table <- read.csv(
  "STAS_8models_AUROC_training_FINAL.csv",
  stringsAsFactors = FALSE
)


# ============================================================
# 6. 读取 Validation ROC
# ============================================================

roc_validation_list <- readRDS(
  "STAS_8models_ROC_validation_FINAL.rds"
)

validation_auc_table <- read.csv(
  "STAS_8models_AUROC_validation_FINAL.csv",
  stringsAsFactors = FALSE
)


# ============================================================
# 7. 检查模型
# ============================================================

cat("\n==============================\n")
cat("Training models\n")
cat("==============================\n")

print(
  names(roc_train_list)
)


cat("\n==============================\n")
cat("Validation models\n")
cat("==============================\n")

print(
  names(roc_validation_list)
)


# ============================================================
# 8. 检查AUROC
# ============================================================

cat("\n==============================\n")
cat("Training AUROC\n")
cat("==============================\n")

print(
  train_auc_table
)


cat("\n==============================\n")
cat("Validation AUROC\n")
cat("==============================\n")

print(
  validation_auc_table
)


# ============================================================
# 9. 检查是否包含全部8个模型
# ============================================================

if (
  !all(
    model_order %in%
    names(roc_train_list)
  )
) {
  
  stop(
    "Training ROC 中缺少部分模型，请检查 RDS 文件。"
  )
}


if (
  !all(
    model_order %in%
    names(roc_validation_list)
  )
) {
  
  stop(
    "Validation ROC 中缺少部分模型，请检查 RDS 文件。"
  )
}


# ============================================================
# 10. ROC平滑函数
# ============================================================

make_smooth_roc <- function(
    roc_list,
    model_order
) {
  
  smooth_df <- data.frame()
  
  
  for (
    m in model_order
  ) {
    
    cat(
      "Processing:",
      m,
      "\n"
    )
    
    
    roc_obj <- roc_list[[m]]
    
    
    # --------------------------------------------------------
    # pROC平滑ROC
    # --------------------------------------------------------
    
    smooth_obj <- smooth(
      roc_obj,
      method = "binormal"
    )
    
    
    # --------------------------------------------------------
    # 提取平滑曲线
    # --------------------------------------------------------
    
    temp <- data.frame(
      
      Model = m,
      
      FPR =
        1 -
        smooth_obj$specificities,
      
      TPR =
        smooth_obj$sensitivities
      
    )
    
    
    smooth_df <- rbind(
      smooth_df,
      temp
    )
    
  }
  
  
  return(
    smooth_df
  )
}


# ============================================================
# 11. Training平滑ROC
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "Generating Training smooth ROC\n"
)

cat(
  "====================================\n"
)


smooth_train_df <- make_smooth_roc(
  
  roc_train_list,
  
  model_order
  
)


# ============================================================
# 12. Validation平滑ROC
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "Generating Validation smooth ROC\n"
)

cat(
  "====================================\n"
)


smooth_validation_df <- make_smooth_roc(
  
  roc_validation_list,
  
  model_order
  
)


# ============================================================
# 13. Training AUROC标签
# ============================================================

train_auc_table$Model <- factor(
  
  train_auc_table$Model,
  
  levels = model_order
  
)


train_auc_table <- train_auc_table %>%
  
  arrange(
    Model
  ) %>%
  
  mutate(
    
    label = paste0(
      
      as.character(Model),
      
      "  AUROC = ",
      
      sprintf(
        "%.3f",
        AUROC
      ),
      
      " (",
      
      sprintf(
        "%.3f",
        CI_lower
      ),
      
      "–",
      
      sprintf(
        "%.3f",
        CI_upper
      ),
      
      ")"
      
    )
    
  )


legend_train <- train_auc_table$label

names(
  legend_train
) <- model_order


# ============================================================
# 14. Validation AUROC标签
# ============================================================

validation_auc_table$Model <- factor(
  
  validation_auc_table$Model,
  
  levels = model_order
  
)


validation_auc_table <- validation_auc_table %>%
  
  arrange(
    Model
  ) %>%
  
  mutate(
    
    label = paste0(
      
      as.character(Model),
      
      "  AUROC = ",
      
      sprintf(
        "%.3f",
        AUROC
      ),
      
      " (",
      
      sprintf(
        "%.3f",
        CI_lower
      ),
      
      "–",
      
      sprintf(
        "%.3f",
        CI_upper
      ),
      
      ")"
      
    )
    
  )


legend_validation <-
  validation_auc_table$label


names(
  legend_validation
) <- model_order


# ============================================================
# 15. ROC绘图函数
#
# 重点：
# 完全删除geom_ribbon()
# 不绘制95% CI阴影
# ============================================================

plot_smooth_roc <- function(
    smooth_df,
    legend_labels,
    title_text
) {
  
  
  p <- ggplot() +
    
    
    # --------------------------------------------------------
  # 平滑ROC曲线
  # --------------------------------------------------------
  
  geom_line(
    
    data = smooth_df,
    
    aes(
      
      x = FPR,
      
      y = TPR,
      
      color = Model,
      
      linewidth = Model
      
    ),
    
    lineend = "round"
    
  ) +
    
    
    # --------------------------------------------------------
  # 对角参考线
  # --------------------------------------------------------
  
  geom_abline(
    
    slope = 1,
    
    intercept = 0,
    
    linetype = "dashed",
    
    color = "grey55",
    
    linewidth = 0.5
    
  ) +
    
    
    # --------------------------------------------------------
  # ROC颜色
  # --------------------------------------------------------
  
  scale_color_manual(
    
    values = roc_colors,
    
    labels = legend_labels
    
  ) +
    
    
    # --------------------------------------------------------
  # XGB加粗
  # --------------------------------------------------------
  
  scale_linewidth_manual(
    
    values = roc_width,
    
    guide = "none"
    
  ) +
    
    
    # --------------------------------------------------------
  # X轴
  # --------------------------------------------------------
  
  scale_x_continuous(
    
    limits = c(
      0,
      1
    ),
    
    breaks = seq(
      0,
      1,
      0.2
    ),
    
    expand = c(
      0,
      0
    )
    
  ) +
    
    
    # --------------------------------------------------------
  # Y轴
  # --------------------------------------------------------
  
  scale_y_continuous(
    
    limits = c(
      0,
      1
    ),
    
    breaks = seq(
      0,
      1,
      0.2
    ),
    
    expand = c(
      0,
      0
    )
    
  ) +
    
    
    # --------------------------------------------------------
  # 标签
  # --------------------------------------------------------
  
  labs(
    
    title = title_text,
    
    x = "1 - Specificity",
    
    y = "Sensitivity",
    
    color = NULL
    
  ) +
    
    
    # --------------------------------------------------------
  # 保持正方形
  # --------------------------------------------------------
  
  coord_equal() +
    
    
    # --------------------------------------------------------
  # SCI风格
  # --------------------------------------------------------
  
  theme_classic(
    
    base_size = 13
    
  ) +
    
    
    theme(
      
      plot.title = element_text(
        
        hjust = 0.5,
        
        face = "bold",
        
        size = 15
        
      ),
      
      
      axis.title = element_text(
        
        face = "bold",
        
        size = 13
        
      ),
      
      
      axis.text = element_text(
        
        color = "black",
        
        size = 11
        
      ),
      
      
      # ------------------------------------------------------
      # 外框
      # ------------------------------------------------------
      
      panel.border = element_rect(
        
        color = "black",
        
        fill = NA,
        
        linewidth = 0.8
        
      ),
      
      
      axis.line = element_blank(),
      
      
      # ------------------------------------------------------
      # 图例
      # ------------------------------------------------------
      
      legend.position = c(
        0.68,
        0.27
      ),
      
      
      legend.background = element_blank(),
      
      legend.key = element_blank(),
      
      legend.text = element_text(
        
        size = 8.5
        
      ),
      
      
      legend.spacing.y = unit(
        
        0.08,
        
        "cm"
        
      )
      
    )
  
  
  return(
    p
  )
}


# ============================================================
# 16. Training ROC图
# ============================================================

p_training <- plot_smooth_roc(
  
  smooth_df =
    smooth_train_df,
  
  legend_labels =
    legend_train,
  
  title_text =
    "Training cohort"
  
)


# ============================================================
# 17. Validation ROC图
# ============================================================

p_validation <- plot_smooth_roc(
  
  smooth_df =
    smooth_validation_df,
  
  legend_labels =
    legend_validation,
  
  title_text =
    "Validation cohort"
  
)


# ============================================================
# 18. 显示Training
# ============================================================

print(
  p_training
)


# ============================================================
# 19. 显示Validation
# ============================================================

print(
  p_validation
)


# ============================================================
# 20. 保存Training TIFF
# ============================================================

ggsave(
  
  "STAS_8models_ROC_Training_Smooth.tiff",
  
  p_training,
  
  width = 7.5,
  
  height = 7.5,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
  
)


# ============================================================
# 21. 保存Validation TIFF
# ============================================================

ggsave(
  
  "STAS_8models_ROC_Validation_Smooth.tiff",
  
  p_validation,
  
  width = 7.5,
  
  height = 7.5,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
  
)


# ============================================================
# 22. 保存Training PDF
# ============================================================

ggsave(
  
  "STAS_8models_ROC_Training_Smooth.pdf",
  
  p_training,
  
  width = 7.5,
  
  height = 7.5,
  
  units = "in"
  
)


# ============================================================
# 23. 保存Validation PDF
# ============================================================

ggsave(
  
  "STAS_8models_ROC_Validation_Smooth.pdf",
  
  p_validation,
  
  width = 7.5,
  
  height = 7.5,
  
  units = "in"
  
)


# ============================================================
# 24. 保存平滑ROC坐标
# ============================================================

write.csv(
  
  smooth_train_df,
  
  "STAS_8models_ROC_Training_Smooth_FINAL.csv",
  
  row.names = FALSE
  
)


write.csv(
  
  smooth_validation_df,
  
  "STAS_8models_ROC_Validation_Smooth_FINAL.csv",
  
  row.names = FALSE
  
)


# ============================================================
# 25. 最终AUROC结果
# ============================================================

cat(
  "\n\n============================================\n"
)

cat(
  "Training AUROC\n"
)

cat(
  "============================================\n"
)


print(
  train_auc_table[
    ,
    c(
      "Model",
      "AUROC",
      "CI_lower",
      "CI_upper"
    )
  ]
)


cat(
  "\n\n============================================\n"
)

cat(
  "Validation AUROC\n"
)

cat(
  "============================================\n"
)


print(
  validation_auc_table[
    ,
    c(
      "Model",
      "AUROC",
      "CI_lower",
      "CI_upper"
    )
  ]
)


cat(
  "\n\n============================================\n"
)

cat(
  "ROC plotting completed!\n"
)

cat(
  "============================================\n"
)

cat(
  "\n本版本不显示95% CI阴影。\n"
)

cat(
  "仅显示8个模型的平滑ROC曲线。\n"
)