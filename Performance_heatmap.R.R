# ============================================================
# STAS 8 Models
# Performance Heatmap
# Training + Validation
# MCC removed
# Multi-color gradient
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)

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
# 2. 指标
# ============================================================

metric_order <- c(
  "Sensitivity",
  "Specificity",
  "PPV",
  "NPV",
  "Accuracy",
  "F1"
)

# ============================================================
# 3. 转成长格式
# ============================================================

train_heatmap <- train_metrics %>%
  select(
    Model,
    Sensitivity,
    Specificity,
    PPV,
    NPV,
    Accuracy,
    F1
  ) %>%
  pivot_longer(
    cols = -Model,
    names_to = "Metric",
    values_to = "Value"
  )

validation_heatmap <- validation_metrics %>%
  select(
    Model,
    Sensitivity,
    Specificity,
    PPV,
    NPV,
    Accuracy,
    F1
  ) %>%
  pivot_longer(
    cols = -Model,
    names_to = "Metric",
    values_to = "Value"
  )

# ============================================================
# 4. 设置因子顺序
# ============================================================

train_heatmap$Model <- factor(
  train_heatmap$Model,
  levels = rev(model_order)
)

validation_heatmap$Model <- factor(
  validation_heatmap$Model,
  levels = rev(model_order)
)

train_heatmap$Metric <- factor(
  train_heatmap$Metric,
  levels = metric_order
)

validation_heatmap$Metric <- factor(
  validation_heatmap$Metric,
  levels = metric_order
)

# ============================================================
# 5. 多级渐变颜色
# ============================================================

heat_colors <- c(
  "#FFF7EC",
  "#FEE8C8",
  "#FDD49E",
  "#FDBB84",
  "#FC8D59",
  "#EF6548",
  "#D7301F",
  "#990000"
)

# ============================================================
# 6. 训练集热图
# ============================================================

p_train_heatmap <- ggplot(
  train_heatmap,
  aes(
    x = Metric,
    y = Model,
    fill = Value
  )
) +
  
  geom_tile(
    color = "white",
    linewidth = 1.2
  ) +
  
  # 数值
  geom_text(
    aes(
      label = sprintf("%.3f", Value)
    ),
    size = 4,
    fontface = "bold"
  ) +
  
  # XGB突出
  geom_tile(
    data = train_heatmap %>%
      filter(Model == "XGB"),
    fill = NA,
    color = "black",
    linewidth = 1.6
  ) +
  
  scale_fill_gradientn(
    colors = heat_colors,
    limits = c(0, 1),
    values = c(
      0,
      0.15,
      0.30,
      0.45,
      0.60,
      0.75,
      0.90,
      1
    ),
    breaks = seq(
      0,
      1,
      0.2
    ),
    name = "Performance"
  ) +
  
  labs(
    title = "Training cohort",
    x = NULL,
    y = NULL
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
    
    axis.text.x =
      element_text(
        angle = 45,
        hjust = 1,
        color = "black",
        size = 11
      ),
    
    axis.text.y =
      element_text(
        color = "black",
        size = 11,
        face = "bold"
      ),
    
    plot.title =
      element_text(
        hjust = 0.5,
        face = "bold",
        size = 15
      ),
    
    legend.title =
      element_text(
        face = "bold"
      ),
    
    legend.position = "right"
  )

print(p_train_heatmap)


# ============================================================
# 7. 保存训练集
# ============================================================

ggsave(
  "STAS_8models_Performance_Heatmap_Training_FINAL.tiff",
  p_train_heatmap,
  width = 9,
  height = 6.5,
  units = "in",
  dpi = 600,
  compression = "lzw"
)


# ============================================================
# 8. 验证集热图
# ============================================================

p_validation_heatmap <- ggplot(
  validation_heatmap,
  aes(
    x = Metric,
    y = Model,
    fill = Value
  )
) +
  
  geom_tile(
    color = "white",
    linewidth = 1.2
  ) +
  
  geom_text(
    aes(
      label = sprintf("%.3f", Value)
    ),
    size = 4,
    fontface = "bold"
  ) +
  
  # XGB突出
  geom_tile(
    data = validation_heatmap %>%
      filter(Model == "XGB"),
    fill = NA,
    color = "black",
    linewidth = 1.6
  ) +
  
  scale_fill_gradientn(
    colors = heat_colors,
    limits = c(0, 1),
    values = c(
      0,
      0.15,
      0.30,
      0.45,
      0.60,
      0.75,
      0.90,
      1
    ),
    breaks = seq(
      0,
      1,
      0.2
    ),
    name = "Performance"
  ) +
  
  labs(
    title = "Validation cohort",
    x = NULL,
    y = NULL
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
    
    axis.text.x =
      element_text(
        angle = 45,
        hjust = 1,
        color = "black",
        size = 11
      ),
    
    axis.text.y =
      element_text(
        color = "black",
        size = 11,
        face = "bold"
      ),
    
    plot.title =
      element_text(
        hjust = 0.5,
        face = "bold",
        size = 15
      ),
    
    legend.title =
      element_text(
        face = "bold"
      ),
    
    legend.position = "right"
  )

print(p_validation_heatmap)


# ============================================================
# 9. 保存验证集
# ============================================================

ggsave(
  "STAS_8models_Performance_Heatmap_Validation_FINAL.tiff",
  p_validation_heatmap,
  width = 9,
  height = 6.5,
  units = "in",
  dpi = 600,
  compression = "lzw"
)


# ============================================================
# 10. 保存数据
# ============================================================

write.csv(
  train_heatmap,
  "STAS_8models_Performance_Heatmap_Training_DATA.csv",
  row.names = FALSE
)

write.csv(
  validation_heatmap,
  "STAS_8models_Performance_Heatmap_Validation_DATA.csv",
  row.names = FALSE
)


cat("\n============================================\n")
cat("Heatmaps completed successfully!\n")
cat("============================================\n")