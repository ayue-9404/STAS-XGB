# ============================================================
# Figure：8个模型 CV AUROC 比较
# SCI style
# ============================================================

library(ggplot2)

# ============================================================
# 1. 数据
# ============================================================

cv_auc <- data.frame(
  Model = c(
    "GLM",
    "DT",
    "RF",
    "SVM",
    "XGB",
    "NN",
    "KNN",
    "ADA"
  ),
  AUROC = c(
    0.832,
    0.751,
    0.809,
    0.835,
    0.844,
    0.839,
    0.789,
    0.838
  )
)

# 保持模型顺序
cv_auc$Model <- factor(
  cv_auc$Model,
  levels = c(
    "GLM",
    "DT",
    "RF",
    "SVM",
    "XGB",
    "NN",
    "KNN",
    "ADA"
  )
)

# XGB突出
cv_auc$Group <- ifelse(
  cv_auc$Model == "XGB",
  "XGB",
  "Other"
)


# ============================================================
# 2. 绘图
# ============================================================

p_cv_auc <- ggplot(
  cv_auc,
  aes(
    x = Model,
    y = AUROC,
    fill = Group
  )
) +
  
  # ----------------------------------------------------------
# 柱子
# 从0.70开始，避免坐标轴裁剪问题
# ----------------------------------------------------------

geom_rect(
  aes(
    xmin = as.numeric(Model) - 0.32,
    xmax = as.numeric(Model) + 0.32,
    ymin = 0.70,
    ymax = AUROC
  ),
  color = NA
) +
  
  # ----------------------------------------------------------
# AUROC数值
# ----------------------------------------------------------

geom_text(
  aes(
    y = AUROC,
    label = sprintf("%.3f", AUROC)
  ),
  vjust = -0.55,
  size = 4.2,
  color = "black"
) +
  
  # ----------------------------------------------------------
# XGB = 深色
# 其他模型 = 浅灰色
# ----------------------------------------------------------

scale_fill_manual(
  values = c(
    "Other" = "grey75",
    "XGB" = "grey20"
  )
) +
  
  # ----------------------------------------------------------
# Y轴
# ----------------------------------------------------------

scale_y_continuous(
  breaks = seq(
    0.70,
    0.90,
    by = 0.05
  ),
  labels = sprintf(
    "%.2f",
    seq(
      0.70,
      0.90,
      by = 0.05
    )
  ),
  expand = expansion(
    mult = c(
      0,
      0.08
    )
  )
) +
  
  coord_cartesian(
    ylim = c(
      0.70,
      0.90
    ),
    clip = "off"
  ) +
  
  # ----------------------------------------------------------
# 坐标轴标题
# ----------------------------------------------------------

labs(
  x = NULL,
  y = "Cross-validated AUROC"
) +
  
  # ----------------------------------------------------------
# SCI风格
# ----------------------------------------------------------

theme_classic(
  base_size = 14
) +
  
  theme(
    
    # X轴文字
    axis.text.x = element_text(
      color = "black",
      size = 12
    ),
    
    # Y轴文字
    axis.text.y = element_text(
      color = "black",
      size = 12
    ),
    
    # Y轴标题
    axis.title.y = element_text(
      color = "black",
      size = 14
    ),
    
    # 坐标轴
    axis.line = element_line(
      color = "black",
      linewidth = 0.7
    ),
    
    axis.ticks = element_line(
      color = "black",
      linewidth = 0.6
    ),
    
    # 不显示图例
    legend.position = "none",
    
    # 不显示网格
    panel.grid = element_blank(),
    
    # 图边距
    plot.margin = margin(
      10,
      15,
      10,
      10
    )
  )


# ============================================================
# 3. 显示图形
# ============================================================

print(p_cv_auc)


# ============================================================
# 4. 保存PNG
# ============================================================

ggsave(
  filename = "Figure_CV_AUROC_8models.png",
  plot = p_cv_auc,
  width = 8,
  height = 5.5,
  units = "in",
  dpi = 600
)


# ============================================================
# 5. 保存PDF
# ============================================================

ggsave(
  filename = "Figure_CV_AUROC_8models.pdf",
  plot = p_cv_auc,
  width = 8,
  height = 5.5,
  units = "in"
)