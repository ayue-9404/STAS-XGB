# ============================================================
# Time-dependent ROC curves for recurrence-free survival
#
# Predictor:
#   Predicted_Risk = continuous predicted probability
#
# Outcome:
#   Recurrence = 0/1
#
# Survival time:
#   RFS_time = MONTHS
#
# Time points:
#   6, 12, 18 months
#
# ============================================================


# ============================================================
# 1. 加载R包
# ============================================================

packages <- c(
  "readxl",
  "timeROC",
  "ggplot2",
  "dplyr"
)

for(pkg in packages){
  
  if(!require(pkg, character.only = TRUE)){
    
    install.packages(pkg)
    
    library(
      pkg,
      character.only = TRUE
    )
    
  }
}


# ============================================================
# 2. 读取Excel
# ============================================================

KM <- read_excel(
  "KM.xlsx"
)


# ============================================================
# 3. 检查变量
# ============================================================

required_vars <- c(
  "STAS",
  "Recurrence",
  "RFS_time",
  "Predicted_Risk"
)

missing_vars <- setdiff(
  required_vars,
  colnames(KM)
)

if(length(missing_vars) > 0){
  
  stop(
    paste(
      "以下变量在KM.xlsx中不存在：",
      paste(
        missing_vars,
        collapse = ", "
      )
    )
  )
}


# ============================================================
# 4. 数据转换
# ============================================================

KM <- KM %>%
  
  mutate(
    
    STAS = as.numeric(STAS),
    
    Recurrence = as.numeric(Recurrence),
    
    RFS_time = as.numeric(RFS_time),
    
    Predicted_Risk = as.numeric(Predicted_Risk)
    
  )


# ============================================================
# 5. 删除缺失值
# ============================================================

KM <- KM %>%
  
  filter(
    
    !is.na(Recurrence),
    
    !is.na(RFS_time),
    
    !is.na(Predicted_Risk)
    
  )


# ============================================================
# 6. 基本数据检查
# ============================================================

cat("\n")
cat("============================================\n")
cat("Basic data information\n")
cat("============================================\n")

cat(
  "Sample size = ",
  nrow(KM),
  "\n"
)

cat(
  "Events = ",
  sum(KM$Recurrence == 1),
  "\n"
)

cat(
  "Censored = ",
  sum(KM$Recurrence == 0),
  "\n"
)

cat(
  "Minimum RFS time = ",
  min(KM$RFS_time),
  " months\n"
)

cat(
  "Maximum RFS time = ",
  max(KM$RFS_time),
  " months\n"
)

cat(
  "Unique Predicted_Risk = ",
  length(
    unique(KM$Predicted_Risk)
  ),
  "\n"
)


# ============================================================
# 7. 检查Predicted_Risk范围
# ============================================================

if(
  any(
    KM$Predicted_Risk < 0 |
    KM$Predicted_Risk > 1,
    na.rm = TRUE
  )
){
  
  stop(
    "Predicted_Risk必须在0到1之间，请检查数据。"
  )
}


# ============================================================
# 8. 检查Recurrence编码
# ============================================================

if(
  !all(
    unique(KM$Recurrence) %in% c(0, 1)
  )
){
  
  stop(
    "Recurrence必须编码为0/1。"
  )
}


# ============================================================
# 9. Predicted_Risk描述
# ============================================================

cat("\n")
cat("============================================\n")
cat("Predicted_Risk summary\n")
cat("============================================\n")

print(
  summary(
    KM$Predicted_Risk
  )
)


# ============================================================
# 10. RFS_time描述
# ============================================================

cat("\n")
cat("============================================\n")
cat("RFS_time summary (months)\n")
cat("============================================\n")

print(
  summary(
    KM$RFS_time
  )
)


# ============================================================
# 11. 设置Time points
# ============================================================

# RFS_time已经是月份
# 因此直接使用6、12、18

time_points <- c(
  6,
  12,
  18
)

time_labels <- c(
  "6 months",
  "12 months",
  "18 months"
)


# ============================================================
# 12. 检查每个时间点
# ============================================================

cat("\n")
cat("============================================\n")
cat("Follow-up information\n")
cat("============================================\n")

for(i in seq_along(time_points)){
  
  t <- time_points[i]
  
  # 随访达到该时间点
  n_followup <- sum(
    KM$RFS_time >= t,
    na.rm = TRUE
  )
  
  # 该时间点之前发生复发
  n_events <- sum(
    KM$RFS_time <= t &
      KM$Recurrence == 1,
    na.rm = TRUE
  )
  
  cat(
    time_labels[i],
    ":\n"
  )
  
  cat(
    "  Follow-up >= ",
    t,
    " months: ",
    n_followup,
    "\n"
  )
  
  cat(
    "  Events by ",
    t,
    " months: ",
    n_events,
    "\n"
  )
}


# ============================================================
# 13. Time-dependent ROC
# ============================================================

tdROC <- timeROC(
  
  T = KM$RFS_time,
  
  delta = KM$Recurrence,
  
  marker = KM$Predicted_Risk,
  
  cause = 1,
  
  weighting = "marginal",
  
  times = time_points,
  
  iid = TRUE
  
)


# ============================================================
# 14. 输出AUC
# ============================================================

cat("\n")
cat("============================================\n")
cat("Time-dependent AUC\n")
cat("============================================\n")

print(
  tdROC$AUC
)


# ============================================================
# 15. 计算AUC 95% CI
# ============================================================

AUC <- tdROC$AUC

AUC_SE <- tdROC$inference$vect_sd_1

AUC_lower <- AUC -
  1.96 * AUC_SE

AUC_upper <- AUC +
  1.96 * AUC_SE


# 限制在0–1
AUC_lower <- pmax(
  0,
  AUC_lower
)

AUC_upper <- pmin(
  1,
  AUC_upper
)


# ============================================================
# 16. 建立AUC结果表
# ============================================================

AUC_table <- data.frame(
  
  Time = time_labels,
  
  Time_months = time_points,
  
  AUC = AUC,
  
  Lower95CI = AUC_lower,
  
  Upper95CI = AUC_upper
  
)


# ============================================================
# 17. 保留3位小数
# ============================================================

AUC_table <- AUC_table %>%
  
  mutate(
    
    AUC = round(
      AUC,
      3
    ),
    
    Lower95CI = round(
      Lower95CI,
      3
    ),
    
    Upper95CI = round(
      Upper95CI,
      3
    )
    
  )


# ============================================================
# 18. 输出AUC结果
# ============================================================

cat("\n")
cat("============================================\n")
cat("AUC with 95% CI\n")
cat("============================================\n")

print(
  AUC_table
)


# ============================================================
# 19. 保存AUC结果
# ============================================================

write.csv(
  
  AUC_table,
  
  "Time_dependent_ROC_RFS_AUC_6_12_18months.csv",
  
  row.names = FALSE
  
)


# ============================================================
# 20. 提取并平滑ROC曲线
# ============================================================

roc_list <- list()


for(i in seq_along(time_points)){
  
  
  # ----------------------------------------------------------
  # 20.1 提取timeROC原始ROC坐标
  # ----------------------------------------------------------
  
  tmp <- data.frame(
    
    FP = tdROC$FP[, i],
    
    TP = tdROC$TP[, i]
    
  )
  
  
  # ----------------------------------------------------------
  # 20.2 删除NA / Inf
  # ----------------------------------------------------------
  
  tmp <- tmp %>%
    
    filter(
      
      is.finite(FP),
      
      is.finite(TP)
      
    ) %>%
    
    arrange(
      FP,
      TP
    )
  
  
  # ----------------------------------------------------------
  # 20.3 添加ROC起点和终点
  # ----------------------------------------------------------
  
  tmp <- bind_rows(
    
    data.frame(
      FP = 0,
      TP = 0
    ),
    
    tmp,
    
    data.frame(
      FP = 1,
      TP = 1
    )
    
  )
  
  
  # ----------------------------------------------------------
  # 20.4 删除重复FP
  # ----------------------------------------------------------
  
  tmp <- tmp %>%
    
    group_by(
      FP
    ) %>%
    
    summarise(
      
      TP = max(TP),
      
      .groups = "drop"
      
    ) %>%
    
    arrange(
      FP
    )
  
  
  # ----------------------------------------------------------
  # 20.5 spline平滑
  # ----------------------------------------------------------
  
  x_new <- seq(
    
    0,
    1,
    
    length.out = 500
    
  )
  
  
  spline_fit <- spline(
    
    x = tmp$FP,
    
    y = tmp$TP,
    
    xout = x_new,
    
    method = "natural"
    
  )
  
  
  # ----------------------------------------------------------
  # 20.6 限制TP在0–1范围
  # ----------------------------------------------------------
  
  y_new <- spline_fit$y
  
  y_new <- pmax(
    
    0,
    
    pmin(
      1,
      y_new
    )
    
  )
  
  
  # ----------------------------------------------------------
  # 20.7 保存
  # ----------------------------------------------------------
  
  roc_list[[i]] <- data.frame(
    
    FP = x_new,
    
    TP = y_new,
    
    Time = time_labels[i]
    
  )
  
}


# ============================================================
# 21. 合并ROC数据
# ============================================================

roc_smooth_df <- bind_rows(
  
  roc_list
  
)


roc_smooth_df$Time <- factor(
  
  roc_smooth_df$Time,
  
  levels = time_labels
  
)


# ============================================================
# 22. AUC文字
# ============================================================

auc_text <- paste0(
  
  "6 months: AUC = ",
  sprintf(
    "%.3f",
    tdROC$AUC[1]
  ),
  
  "\n",
  
  "12 months: AUC = ",
  sprintf(
    "%.3f",
    tdROC$AUC[2]
  ),
  
  "\n",
  
  "18 months: AUC = ",
  sprintf(
    "%.3f",
    tdROC$AUC[3]
  )
  
)


# ============================================================
# 23. 绘制平滑Time-dependent ROC
# ============================================================

p <- ggplot(
  
  roc_smooth_df,
  
  aes(
    x = FP,
    y = TP,
    group = Time,
    color = Time
  )
  
) +
  
  
  # ----------------------------------------------------------
# 平滑ROC曲线
# ----------------------------------------------------------

geom_line(
  
  linewidth = 1.2
  
) +
  
  
  # ----------------------------------------------------------
# 对角参考线
# ----------------------------------------------------------

geom_abline(
  
  slope = 1,
  
  intercept = 0,
  
  linetype = "dashed",
  
  linewidth = 0.8,
  
  color = "grey50"
  
) +
  
  
  # ----------------------------------------------------------
# AUC放在右下角
# ----------------------------------------------------------

annotate(
  
  "label",
  
  x = 0.96,
  
  y = 0.10,
  
  label = auc_text,
  
  hjust = 1,
  
  vjust = 0,
  
  size = 3.8,
  
  lineheight = 1.2,
  
  label.padding = grid::unit(
    0.25,
    "lines"
  ),
  
  label.r = grid::unit(
    0.05,
    "lines"
  ),
  
  fill = "white",
  
  color = "black"
  
) +
  
  
  # ----------------------------------------------------------
# 曲线颜色
# ----------------------------------------------------------

scale_color_manual(
  
  values = c(
    
    "6 months" = "#D62728",
    
    "12 months" = "#1F77B4",
    
    "18 months" = "#2CA02C"
    
  )
  
) +
  
  
  # ----------------------------------------------------------
# X轴
# ----------------------------------------------------------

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
  
  
  # ----------------------------------------------------------
# Y轴
# ----------------------------------------------------------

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
  
  
  # ----------------------------------------------------------
# 坐标轴标题
# ----------------------------------------------------------

labs(
  title = "Time-dependent ROC curves for recurrence-free survival",
  x = "1 - Specificity",
  y = "Sensitivity"
)
  
  # ----------------------------------------------------------
# SCI/Nature风格
# ----------------------------------------------------------

theme_classic(
  
  base_size = 13
  
) +
  
  theme(
    
    # 完整黑色边框
    panel.border = element_rect(
      
      colour = "black",
      
      fill = NA,
      
      linewidth = 0.9
      
    ),
    
    
    # 坐标轴
    axis.line = element_line(
      
      colour = "black",
      
      linewidth = 0.7
      
    ),
    
    
    # 刻度
    axis.ticks = element_line(
      
      colour = "black",
      
      linewidth = 0.6
      
    ),
    
    
    # 坐标文字
    axis.text = element_text(
      
      colour = "black",
      
      size = 11
      
    ),
    
    
    # 坐标轴标题
    axis.title = element_text(
      
      colour = "black",
      
      size = 13
      
    ),
    
    
    # 不显示legend
    legend.position = "none",
    
    
    # 无网格
    panel.grid = element_blank(),
    
    
    # 正方形
    aspect.ratio = 1
    
  )


# ============================================================
# 24. 显示图形
# ============================================================

print(p)


# ============================================================
# 25. 保存PDF
# ============================================================

ggsave(
  
  filename =
    "Time_dependent_ROC_RFS_6_12_18months.pdf",
  
  plot = p,
  
  width = 7,
  
  height = 6,
  
  units = "in"
  
)


# ============================================================
# 26. 保存600 dpi PNG
# ============================================================

ggsave(
  
  filename =
    "Time_dependent_ROC_RFS_6_12_18months.png",
  
  plot = p,
  
  width = 7,
  
  height = 6,
  
  units = "in",
  
  dpi = 600
  
)


# ============================================================
# 27. 保存平滑ROC坐标
# ============================================================

write.csv(
  
  roc_smooth_df,
  
  "Time_dependent_ROC_RFS_smooth_ROC_coordinates.csv",
  
  row.names = FALSE
  
)


# ============================================================
# 28. 最终输出
# ============================================================

cat("\n")
cat("============================================\n")
cat("Analysis completed successfully!\n")
cat("============================================\n")


cat("\nFinal AUC results:\n")

print(
  AUC_table
)


cat("\nOutput files:\n")

cat(
  "1. Time_dependent_ROC_RFS_6_12_18months.pdf\n"
)

cat(
  "2. Time_dependent_ROC_RFS_6_12_18months.png\n"
)

cat(
  "3. Time_dependent_ROC_RFS_AUC_6_12_18months.csv\n"
)

cat(
  "4. Time_dependent_ROC_RFS_smooth_ROC_coordinates.csv\n"
)