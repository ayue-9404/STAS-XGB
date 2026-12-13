# ============================================================
# STAS 8 Models
# External Validation
# Blue Confusion Matrix
# ============================================================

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
# 2. 分类阈值
# ============================================================

cutoff <- 0.50


# ============================================================
# 3. 检查 external
# ============================================================

if (!exists("external")) {
  
  stop(
    "当前环境没有 external，请先读取外部验证数据。"
  )
  
}


# ============================================================
# 4. 检查 external_probability
# ============================================================

if (!exists("external_probability")) {
  
  if (file.exists("STAS_8models_EXTERNAL_probability.rds")) {
    
    external_probability <-
      readRDS(
        "STAS_8models_EXTERNAL_probability.rds"
      )
    
  } else {
    
    stop(
      "当前环境没有 external_probability，",
      "也没有 STAS_8models_EXTERNAL_probability.rds。"
    )
    
  }
  
}


# ============================================================
# 5. 检查 external
# ============================================================

cat("\n============================================\n")
cat("External data\n")
cat("============================================\n")

print(
  dim(external)
)

print(
  names(external)
)


# ============================================================
# 6. 检查 STAS
# ============================================================

if (!"STAS" %in% names(external)) {
  
  stop(
    "external 数据中没有 STAS 列。"
  )
  
}


# ============================================================
# 7. 转换 STAS 为 0 / 1
# ============================================================

y_external <- external$STAS


# 如果是 factor
if (is.factor(y_external)) {
  
  y_external <- as.character(y_external)
  
}


# 如果是字符型 No / Yes
if (is.character(y_external)) {
  
  if (
    all(
      na.omit(y_external) %in%
      c("No", "Yes")
    )
  ) {
    
    y_external <- ifelse(
      y_external == "Yes",
      1,
      0
    )
    
  } else {
    
    y_external <- as.numeric(
      y_external
    )
    
  }
  
}


# 如果原本就是 numeric
if (is.numeric(y_external)) {
  
  y_external <- as.numeric(
    y_external
  )
  
}


# ============================================================
# 8. 检查 STAS 分布
# ============================================================

cat("\n============================================\n")
cat("External STAS distribution\n")
cat("============================================\n")

print(
  table(
    y_external,
    useNA = "ifany"
  )
)


# ============================================================
# 9. 检查 external_probability
# ============================================================

cat("\n============================================\n")
cat("External probability\n")
cat("============================================\n")

print(
  dim(
    external_probability
  )
)

print(
  names(
    external_probability
  )
)


# ============================================================
# 10. 检查8个模型
# ============================================================

missing_models <- setdiff(
  model_order,
  names(
    external_probability
  )
)


if (length(missing_models) > 0) {
  
  stop(
    paste(
      "external_probability 缺少以下模型：",
      paste(
        missing_models,
        collapse = ", "
      )
    )
  )
  
}


# ============================================================
# 11. 检查病例数
# ============================================================

if (
  length(y_external) !=
  nrow(external_probability)
) {
  
  stop(
    paste0(
      "STAS 和 external_probability 病例数不一致。\n",
      "STAS = ",
      length(y_external),
      "\n",
      "Probability = ",
      nrow(external_probability)
    )
  )
  
}


# ============================================================
# 12. 混淆矩阵计算函数
# ============================================================

calculate_cm <- function(
    y,
    prob,
    model_name,
    cutoff = 0.50
) {
  
  y <- as.numeric(y)
  
  prob <- as.numeric(prob)
  
  
  # ----------------------------------------------------------
  # 删除缺失
  # ----------------------------------------------------------
  
  keep <- complete.cases(
    y,
    prob
  )
  
  y <- y[keep]
  
  prob <- prob[keep]
  
  
  # ----------------------------------------------------------
  # 预测类别
  # ----------------------------------------------------------
  
  pred <- ifelse(
    prob >= cutoff,
    1,
    0
  )
  
  
  # ----------------------------------------------------------
  # 混淆矩阵
  # ----------------------------------------------------------
  
  TN <- sum(
    y == 0 &
      pred == 0
  )
  
  
  FP <- sum(
    y == 0 &
      pred == 1
  )
  
  
  FN <- sum(
    y == 1 &
      pred == 0
  )
  
  
  TP <- sum(
    y == 1 &
      pred == 1
  )
  
  
  # ----------------------------------------------------------
  # 指标
  # ----------------------------------------------------------
  
  Accuracy <- (
    TP + TN
  ) / length(y)
  
  
  Sensitivity <- NA
  
  if (
    TP + FN > 0
  ) {
    
    Sensitivity <-
      TP /
      (
        TP + FN
      )
    
  }
  
  
  Specificity <- NA
  
  if (
    TN + FP > 0
  ) {
    
    Specificity <-
      TN /
      (
        TN + FP
      )
    
  }
  
  
  PPV <- NA
  
  if (
    TP + FP > 0
  ) {
    
    PPV <-
      TP /
      (
        TP + FP
      )
    
  }
  
  
  NPV <- NA
  
  if (
    TN + FN > 0
  ) {
    
    NPV <-
      TN /
      (
        TN + FN
      )
    
  }
  
  
  F1 <- NA
  
  if (
    2 * TP + FP + FN > 0
  ) {
    
    F1 <-
      2 * TP /
      (
        2 * TP +
          FP +
          FN
      )
    
  }
  
  
  # ----------------------------------------------------------
  # 返回
  # ----------------------------------------------------------
  
  data.frame(
    
    Model = model_name,
    
    TN = TN,
    
    FP = FP,
    
    FN = FN,
    
    TP = TP,
    
    Accuracy = Accuracy,
    
    Sensitivity = Sensitivity,
    
    Specificity = Specificity,
    
    PPV = PPV,
    
    NPV = NPV,
    
    F1 = F1,
    
    N = length(y),
    
    Cutoff = cutoff
    
  )
  
}


# ============================================================
# 13. 计算8个模型
# ============================================================

cm_list <- list()


for (m in model_order) {
  
  cat(
    "\n正在计算 External：",
    m,
    "\n"
  )
  
  
  cm_list[[m]] <-
    calculate_cm(
      
      y =
        y_external,
      
      prob =
        external_probability[[m]],
      
      model_name =
        m,
      
      cutoff =
        cutoff
      
    )
  
}


# ============================================================
# 14. 合并结果
# ============================================================

cm_external <- bind_rows(
  cm_list
)


# ============================================================
# 15. 打印结果
# ============================================================

cat(
  "\n\n============================================\n"
)

cat(
  "EXTERNAL CONFUSION MATRIX\n"
)

cat(
  "============================================\n"
)

print(
  cm_external
)


# ============================================================
# 16. 保存统计结果
# ============================================================

write.csv(
  
  cm_external,
  
  "STAS_8models_ConfusionMatrix_External.csv",
  
  row.names = FALSE
  
)


saveRDS(
  
  cm_external,
  
  "STAS_8models_ConfusionMatrix_External.rds"
  
)


# ============================================================
# 17. 创建绘图数据
# ============================================================

plot_external <- bind_rows(
  
  
  # ----------------------------------------------------------
  # TN
  # ----------------------------------------------------------
  
  cm_external %>%
    
    transmute(
      
      Model,
      
      Actual =
        "No STAS",
      
      Predicted =
        "No STAS",
      
      Count =
        TN
      
    ),
  
  
  # ----------------------------------------------------------
  # FP
  # ----------------------------------------------------------
  
  cm_external %>%
    
    transmute(
      
      Model,
      
      Actual =
        "No STAS",
      
      Predicted =
        "STAS",
      
      Count =
        FP
      
    ),
  
  
  # ----------------------------------------------------------
  # FN
  # ----------------------------------------------------------
  
  cm_external %>%
    
    transmute(
      
      Model,
      
      Actual =
        "STAS",
      
      Predicted =
        "No STAS",
      
      Count =
        FN
      
    ),
  
  
  # ----------------------------------------------------------
  # TP
  # ----------------------------------------------------------
  
  cm_external %>%
    
    transmute(
      
      Model,
      
      Actual =
        "STAS",
      
      Predicted =
        "STAS",
      
      Count =
        TP
      
    )
  
)


# ============================================================
# 18. 设置顺序
# ============================================================

plot_external$Model <-
  factor(
    
    plot_external$Model,
    
    levels =
      model_order
    
  )


plot_external$Actual <-
  factor(
    
    plot_external$Actual,
    
    levels =
      c(
        "No STAS",
        "STAS"
      )
    
  )


plot_external$Predicted <-
  factor(
    
    plot_external$Predicted,
    
    levels =
      c(
        "No STAS",
        "STAS"
      )
    
  )


# ============================================================
# 19. 绘制外部验证混淆矩阵
#
# 与你之前的蓝色图一致
# ============================================================

p_external_cm <-
  
  ggplot(
    
    plot_external,
    
    aes(
      
      x =
        Predicted,
      
      y =
        Actual,
      
      fill =
        Count
      
    )
    
  ) +
  
  
  # ----------------------------------------------------------
# 格子
# ----------------------------------------------------------

geom_tile(
  
  color =
    "white",
  
  linewidth =
    0.9
  
) +
  
  
  # ----------------------------------------------------------
# 数值
# ----------------------------------------------------------

geom_text(
  
  aes(
    
    label =
      Count
    
  ),
  
  size =
    5.5,
  
  fontface =
    "bold"
  
) +
  
  
  # ----------------------------------------------------------
# 8个模型
# ----------------------------------------------------------

facet_wrap(
  
  ~ Model,
  
  nrow =
    2,
  
  ncol =
    4
  
) +
  
  
  # ----------------------------------------------------------
# 蓝色渐变
# ----------------------------------------------------------

scale_fill_gradient(
  
  low =
    "white",
  
  high =
    "#3C5488",
  
  name =
    "Count"
  
) +
  
  
  # ----------------------------------------------------------
# 坐标
# ----------------------------------------------------------

scale_x_discrete(
  
  labels =
    c(
      "No STAS",
      "STAS"
    )
  
) +
  
  
  scale_y_discrete(
    
    labels =
      c(
        "No STAS",
        "STAS"
      )
    
  ) +
  
  
  # ----------------------------------------------------------
# 标题
# ----------------------------------------------------------

labs(
  
  title =
    "Confusion matrices — External validation cohort",
  
  x =
    "Predicted",
  
  y =
    "Observed"
  
) +
  
  
  # ----------------------------------------------------------
# 主题
# ----------------------------------------------------------

theme_classic(
  
  base_size =
    13
  
) +
  
  
  theme(
    
    plot.title =
      element_text(
        
        hjust =
          0.5,
        
        face =
          "bold",
        
        size =
          16
        
      ),
    
    
    axis.title =
      element_text(
        
        face =
          "bold",
        
        size =
          12
        
      ),
    
    
    axis.text =
      element_text(
        
        color =
          "black",
        
        size =
          9
        
      ),
    
    
    strip.background =
      element_rect(
        
        fill =
          "white",
        
        color =
          "black",
        
        linewidth =
          0.7
        
      ),
    
    
    strip.text =
      element_text(
        
        face =
          "bold",
        
        size =
          11
        
      ),
    
    
    panel.spacing =
      unit(
        0.6,
        "cm"
      ),
    
    
    legend.position =
      "right",
    
    
    panel.border =
      element_rect(
        
        color =
          "black",
        
        fill =
          NA,
        
        linewidth =
          0.7
        
      ),
    
    
    axis.line =
      element_blank()
    
  )


# ============================================================
# 20. 显示
# ============================================================

print(
  p_external_cm
)


# ============================================================
# 21. 保存 TIFF
# ============================================================

ggsave(
  
  "STAS_8models_ConfusionMatrix_External.tiff",
  
  p_external_cm,
  
  width =
    12,
  
  height =
    7,
  
  units =
    "in",
  
  dpi =
    600,
  
  compression =
    "lzw"
  
)


# ============================================================
# 22. 保存 PDF
# ============================================================

ggsave(
  
  "STAS_8models_ConfusionMatrix_External.pdf",
  
  p_external_cm,
  
  width =
    12,
  
  height =
    7,
  
  units =
    "in"
  
)


# ============================================================
# 23. 保存绘图数据
# ============================================================

write.csv(
  
  plot_external,
  
  "STAS_8models_ConfusionMatrix_External_plotdata.csv",
  
  row.names =
    FALSE
  
)


# ============================================================
# 24. 最终结果
# ============================================================

cat(
  "\n\n============================================\n"
)

cat(
  "EXTERNAL VALIDATION CONFUSION MATRIX DONE\n"
)

cat(
  "============================================\n"
)

cat(
  "\nCutoff = ",
  cutoff,
  "\n",
  sep = ""
)

cat(
  "\n已保存：\n"
)

cat(
  "1. STAS_8models_ConfusionMatrix_External.tiff\n"
)

cat(
  "2. STAS_8models_ConfusionMatrix_External.pdf\n"
)

cat(
  "3. STAS_8models_ConfusionMatrix_External.csv\n"
)

cat(
  "4. STAS_8models_ConfusionMatrix_External.rds\n"
)

cat(
  "5. STAS_8models_ConfusionMatrix_External_plotdata.csv\n"
)