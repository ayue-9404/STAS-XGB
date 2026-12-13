# ============================================================
# DeLong 两两比较 + 多色渐变三角热图
# Training / Validation
# ============================================================


# ============================================================
# 1. 安装并加载 R 包
# ============================================================

packages <- c(
  "pROC",
  "ggplot2",
  "reshape2"
)

for (pkg in packages) {
  
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  
}

library(pROC)
library(ggplot2)
library(reshape2)


# ============================================================
# 2. 读取数据
# ============================================================

train <- read.csv(
  "训练delong.csv",
  check.names = FALSE,
  fileEncoding = "UTF-8-BOM"
)

valid <- read.csv(
  "验证delong.csv",
  check.names = FALSE,
  fileEncoding = "UTF-8-BOM"
)


# ============================================================
# 3. 查看数据
# ============================================================

cat("\n==============================\n")
cat("Training data\n")
cat("==============================\n")

print(dim(train))
print(colnames(train))


cat("\n==============================\n")
cat("Validation data\n")
cat("==============================\n")

print(dim(valid))
print(colnames(valid))


# ============================================================
# 4. 检查 STAS
# ============================================================

train$STAS <- as.numeric(train$STAS)
valid$STAS <- as.numeric(valid$STAS)


cat("\n==============================\n")
cat("Training STAS distribution\n")
cat("==============================\n")

print(table(train$STAS))


cat("\n==============================\n")
cat("Validation STAS distribution\n")
cat("==============================\n")

print(table(valid$STAS))


# ============================================================
# 5. 检查 STAS 是否同时存在 0 和 1
# ============================================================

if (length(unique(na.omit(train$STAS))) < 2) {
  
  stop(
    "Training 数据中的 STAS 没有同时包含 0 和 1，无法进行 ROC / DeLong 检验。"
  )
  
}


if (length(unique(na.omit(valid$STAS))) < 2) {
  
  stop(
    "Validation 数据中的 STAS 没有同时包含 0 和 1，无法进行 ROC / DeLong 检验。"
  )
  
}


# ============================================================
# 6. 自动识别模型列
# ============================================================

model_cols <- setdiff(
  colnames(train),
  c("ID", "STAS")
)


cat("\n==============================\n")
cat("Models used\n")
cat("==============================\n")

print(model_cols)


# ============================================================
# 7. 检查训练集和验证集模型名称
# ============================================================

missing_models <- setdiff(
  model_cols,
  colnames(valid)
)

if (length(missing_models) > 0) {
  
  stop(
    paste(
      "验证集缺少以下模型列：",
      paste(missing_models, collapse = ", ")
    )
  )
  
}


# ============================================================
# 8. 将预测概率转换为 numeric
# ============================================================

for (m in model_cols) {
  
  train[[m]] <- as.numeric(train[[m]])
  
  valid[[m]] <- as.numeric(valid[[m]])
  
}


# ============================================================
# 9. 检查预测概率范围
# ============================================================

cat("\n==============================\n")
cat("Prediction probability range\n")
cat("==============================\n")

for (m in model_cols) {
  
  train_range <- range(
    train[[m]],
    na.rm = TRUE
  )
  
  valid_range <- range(
    valid[[m]],
    na.rm = TRUE
  )
  
  cat(
    "\n", m,
    "\nTraining:",
    round(train_range[1], 4),
    "~",
    round(train_range[2], 4),
    "\nValidation:",
    round(valid_range[1], 4),
    "~",
    round(valid_range[2], 4),
    "\n"
  )
  
}


# ============================================================
# 10. DeLong P值矩阵函数
# ============================================================

get_delong_p_matrix <- function(
    data,
    outcome_col = "STAS",
    model_cols
) {
  
  outcome <- data[[outcome_col]]
  
  n_models <- length(model_cols)
  
  # 创建空矩阵
  p_matrix <- matrix(
    NA_real_,
    nrow = n_models,
    ncol = n_models
  )
  
  rownames(p_matrix) <- model_cols
  colnames(p_matrix) <- model_cols
  
  
  # ----------------------------------------------------------
  # 两两 DeLong 比较
  # ----------------------------------------------------------
  
  for (i in seq_along(model_cols)) {
    
    for (j in seq_along(model_cols)) {
      
      # 对角线
      if (i == j) {
        
        p_matrix[i, j] <- NA_real_
        
        next
        
      }
      
      
      # ------------------------------------------------------
      # 提取预测概率
      # ------------------------------------------------------
      
      pred1 <- data[[model_cols[i]]]
      pred2 <- data[[model_cols[j]]]
      
      
      # ------------------------------------------------------
      # 删除缺失值
      # ------------------------------------------------------
      
      complete_idx <- complete.cases(
        outcome,
        pred1,
        pred2
      )
      
      y <- outcome[complete_idx]
      
      p1 <- pred1[complete_idx]
      
      p2 <- pred2[complete_idx]
      
      
      # ------------------------------------------------------
      # 检查 STAS
      # ------------------------------------------------------
      
      if (length(unique(y)) < 2) {
        
        p_matrix[i, j] <- NA_real_
        
        next
        
      }
      
      
      # ------------------------------------------------------
      # ROC 1
      # ------------------------------------------------------
      
      roc1 <- roc(
        response = y,
        predictor = p1,
        quiet = TRUE,
        direction = "<"
      )
      
      
      # ------------------------------------------------------
      # ROC 2
      # ------------------------------------------------------
      
      roc2 <- roc(
        response = y,
        predictor = p2,
        quiet = TRUE,
        direction = "<"
      )
      
      
      # ------------------------------------------------------
      # DeLong test
      # ------------------------------------------------------
      
      test <- roc.test(
        roc1,
        roc2,
        method = "delong",
        paired = TRUE
      )
      
      
      # ------------------------------------------------------
      # 保存 P 值
      # ------------------------------------------------------
      
      p_matrix[i, j] <- test$p.value
      
    }
  }
  
  return(p_matrix)
}


# ============================================================
# 11. Training DeLong
# ============================================================

cat("\n\n")
cat("==============================\n")
cat("Calculating Training DeLong\n")
cat("==============================\n")

train_p <- get_delong_p_matrix(
  data = train,
  outcome_col = "STAS",
  model_cols = model_cols
)


cat("\nTraining DeLong P-value matrix:\n")

print(
  round(train_p, 4)
)


# ============================================================
# 12. Validation DeLong
# ============================================================

cat("\n\n")
cat("==============================\n")
cat("Calculating Validation DeLong\n")
cat("==============================\n")

valid_p <- get_delong_p_matrix(
  data = valid,
  outcome_col = "STAS",
  model_cols = model_cols
)


cat("\nValidation DeLong P-value matrix:\n")

print(
  round(valid_p, 4)
)


# ============================================================
# 13. 保存 P 值矩阵
# ============================================================

write.csv(
  train_p,
  "DeLong_P_matrix_training.csv",
  row.names = TRUE
)

write.csv(
  valid_p,
  "DeLong_P_matrix_validation.csv",
  row.names = TRUE
)


# ============================================================
# 14. 三角热图函数
# ============================================================

plot_delong_heatmap <- function(
    p_matrix,
    title = NULL
) {
  
  
  # ----------------------------------------------------------
  # 转成长格式
  # ----------------------------------------------------------
  
  df <- melt(
    p_matrix,
    varnames = c(
      "Model1",
      "Model2"
    ),
    value.name = "P"
  )
  
  
  # ----------------------------------------------------------
  # 获取行列位置
  # ----------------------------------------------------------
  
  df$row <- match(
    df$Model1,
    rownames(p_matrix)
  )
  
  df$col <- match(
    df$Model2,
    colnames(p_matrix)
  )
  
  
  # ----------------------------------------------------------
  # 只保留下三角
  # ----------------------------------------------------------
  
  df <- df[
    df$row > df$col,
  ]
  
  
  # ----------------------------------------------------------
  # -log10(P)
  # ----------------------------------------------------------
  
  df$logP <- -log10(df$P)
  
  
  # ----------------------------------------------------------
  # 防止 P = 0
  # ----------------------------------------------------------
  
  df$logP[
    is.infinite(df$logP)
  ] <- NA
  
  
  # ----------------------------------------------------------
  # 显著性标记
  # ----------------------------------------------------------
  
  df$significance <- ""
  
  
  # P < 0.05
  df$significance[
    !is.na(df$P) &
      df$P < 0.05
  ] <- "*"
  
  
  # P < 0.01
  df$significance[
    !is.na(df$P) &
      df$P < 0.01
  ] <- "**"
  
  
  # P < 0.001
  df$significance[
    !is.na(df$P) &
      df$P < 0.001
  ] <- "***"
  
  
  # ----------------------------------------------------------
  # 设置模型顺序
  # ----------------------------------------------------------
  
  model_order <- rownames(p_matrix)
  
  
  df$Model1 <- factor(
    df$Model1,
    levels = rev(model_order)
  )
  
  
  df$Model2 <- factor(
    df$Model2,
    levels = model_order
  )
  
  
  # ==========================================================
  # 绘图
  # ==========================================================
  
  p <- ggplot(
    df,
    aes(
      x = Model2,
      y = Model1,
      fill = logP
    )
  ) +
    
    
    # --------------------------------------------------------
  # 热图格子
  # --------------------------------------------------------
  
  geom_tile(
    color = "white",
    linewidth = 0.6
  ) +
    
    
    # --------------------------------------------------------
  # 显著性星号
  # --------------------------------------------------------
  
  geom_text(
    aes(
      label = significance
    ),
    size = 5,
    color = "black"
  ) +
    
    
    # ========================================================
  # ★ 丰富渐变颜色
  # ========================================================
  
  scale_fill_gradientn(
    
    colours = c(
      
      "#F7FBFF",
      "#D7EEF7",
      "#9ECAE1",
      "#41B6C4",
      "#78C679",
      "#D9EF8B",
      "#FEE08B",
      "#FDAE61",
      "#F46D43",
      "#D73027",
      "#A50026"
      
    ),
    
    name = expression(
      -log[10](P)
    ),
    
    na.value = "white"
  ) +
    
    
    # --------------------------------------------------------
  # 坐标轴
  # --------------------------------------------------------
  
  labs(
    title = title,
    x = NULL,
    y = NULL
  ) +
    
    
    # --------------------------------------------------------
  # SCI 风格
  # --------------------------------------------------------
  
  theme_classic(
    base_size = 13
  ) +
    
    
    theme(
      
      # 不显示标题
      plot.title = element_blank(),
      
      # 不要外围方框
      panel.border = element_blank(),
      
      # 不要坐标轴线
      axis.line = element_blank(),
      
      # X轴文字
      axis.text.x = element_text(
        angle = 45,
        hjust = 1,
        vjust = 1,
        color = "black",
        size = 11
      ),
      
      # Y轴文字
      axis.text.y = element_text(
        color = "black",
        size = 11
      ),
      
      # 不要刻度
      axis.ticks = element_blank(),
      
      # 图例标题
      legend.title = element_text(
        size = 11
      ),
      
      # 图例文字
      legend.text = element_text(
        size = 10
      ),
      
      # 白色背景
      panel.background = element_blank(),
      
      plot.background = element_blank()
    ) +
    
    
    # 保持正方形
    coord_fixed()
  
  
  return(p)
}


# ============================================================
# 15. 绘制 Training 热图
# ============================================================

p_train <- plot_delong_heatmap(
  p_matrix = train_p,
  title = "Training cohort"
)

print(p_train)


# ============================================================
# 16. 绘制 Validation 热图
# ============================================================

p_valid <- plot_delong_heatmap(
  p_matrix = valid_p,
  title = "Validation cohort"
)

print(p_valid)


# ============================================================
# 17. 保存 Training PNG
# ============================================================

ggsave(
  filename = "DeLong_heatmap_training.png",
  plot = p_train,
  width = 7,
  height = 7,
  dpi = 600,
  bg = "white"
)


# ============================================================
# 18. 保存 Validation PNG
# ============================================================

ggsave(
  filename = "DeLong_heatmap_validation.png",
  plot = p_valid,
  width = 7,
  height = 7,
  dpi = 600,
  bg = "white"
)


# ============================================================
# 19. 保存 Training PDF
# ============================================================

ggsave(
  filename = "DeLong_heatmap_training.pdf",
  plot = p_train,
  width = 7,
  height = 7,
  bg = "white"
)


# ============================================================
# 20. 保存 Validation PDF
# ============================================================

ggsave(
  filename = "DeLong_heatmap_validation.pdf",
  plot = p_valid,
  width = 7,
  height = 7,
  bg = "white"
)


# ============================================================
# 21. 最终输出
# ============================================================

cat("\n\n")
cat("============================================\n")
cat("DeLong analysis completed successfully!\n")
cat("============================================\n")

cat("\nTraining P-value matrix:\n")
print(round(train_p, 4))

cat("\nValidation P-value matrix:\n")
print(round(valid_p, 4))

cat("\nGenerated files:\n")
cat("--------------------------------------------\n")
cat("DeLong_P_matrix_training.csv\n")
cat("DeLong_P_matrix_validation.csv\n")
cat("DeLong_heatmap_training.png\n")
cat("DeLong_heatmap_validation.png\n")
cat("DeLong_heatmap_training.pdf\n")
cat("DeLong_heatmap_validation.pdf\n")
cat("--------------------------------------------\n")