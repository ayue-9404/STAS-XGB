# ============================================================
# STAS 8-model DCA
# Training + Internal Validation
#
# 使用已经保存好的：
# train_data
# valid_data
# training_prob
# validation_prob
#
# 不重新训练
# 不重新随机划分
#
# 8 models:
# GLM / DT / RF / SVM / XGB / NN / KNN / ADA
# ============================================================


# ============================================================
# 0. 清空绘图对象，但不删除已有数据
# ============================================================

# 不使用 rm(list = ls())
# 防止误删已经保存/加载的数据


# ============================================================
# 1. 加载R包
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)


# ============================================================
# 2. 模型顺序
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
# 3. 模型颜色
# ============================================================

dca_colors <- c(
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
# 4. 检查对象
# ============================================================

required_objects <- c(
  "train_data",
  "valid_data",
  "training_prob",
  "validation_prob"
)

missing_objects <- required_objects[
  !sapply(
    required_objects,
    exists
  )
]

if (
  length(missing_objects) > 0
) {
  
  stop(
    paste0(
      "\n当前环境缺少以下对象：\n",
      paste(
        missing_objects,
        collapse = ", "
      ),
      "\n\n请先加载：\n",
      "STAS_8models_FINAL_complete.RData"
    )
  )
}


# ============================================================
# 5. 检查数据
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "Training data\n"
)

cat(
  "====================================\n"
)

print(
  dim(train_data)
)

print(
  table(
    train_data$STAS,
    useNA = "ifany"
  )
)


cat(
  "\n====================================\n"
)

cat(
  "Validation data\n"
)

cat(
  "====================================\n"
)

print(
  dim(valid_data)
)

print(
  table(
    valid_data$STAS,
    useNA = "ifany"
  )
)


# ============================================================
# 6. 检查概率数据
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "Training probability\n"
)

cat(
  "====================================\n"
)

print(
  dim(training_prob)
)

print(
  names(training_prob)
)


cat(
  "\n====================================\n"
)

cat(
  "Validation probability\n"
)

cat(
  "====================================\n"
)

print(
  dim(validation_prob)
)

print(
  names(validation_prob)
)


# ============================================================
# 7. 确保STAS为0/1
# ============================================================

convert_outcome <- function(x) {
  
  if (is.factor(x)) {
    
    if (
      all(
        levels(x) %in%
        c(
          "No",
          "Yes"
        )
      )
    ) {
      
      return(
        ifelse(
          x == "Yes",
          1,
          0
        )
      )
    }
    
    if (
      all(
        levels(x) %in%
        c(
          "0",
          "1"
        )
      )
    ) {
      
      return(
        as.numeric(
          as.character(x)
        )
      )
    }
  }
  
  
  if (
    is.character(x)
  ) {
    
    return(
      ifelse(
        x %in%
          c(
            "Yes",
            "1",
            "STAS+",
            "Positive",
            "positive"
          ),
        1,
        0
      )
    )
  }
  
  
  return(
    as.numeric(x)
  )
}


y_train <- convert_outcome(
  train_data$STAS
)

y_valid <- convert_outcome(
  valid_data$STAS
)


# ============================================================
# 8. 检查结局
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "Training outcome\n"
)

cat(
  "====================================\n"
)

print(
  table(
    y_train,
    useNA = "ifany"
  )
)


cat(
  "\n====================================\n"
)

cat(
  "Validation outcome\n"
)

cat(
  "====================================\n"
)

print(
  table(
    y_valid,
    useNA = "ifany"
  )
)


if (
  !all(
    c(0, 1) %in%
    unique(
      y_train
    )
  )
) {
  
  stop(
    "Training STAS必须同时包含0和1。"
  )
}


if (
  !all(
    c(0, 1) %in%
    unique(
      y_valid
    )
  )
) {
  
  stop(
    "Validation STAS必须同时包含0和1。"
  )
}


# ============================================================
# 9. 确保概率列存在
# ============================================================

missing_train_models <-
  setdiff(
    model_order,
    names(training_prob)
  )


missing_valid_models <-
  setdiff(
    model_order,
    names(validation_prob)
  )


if (
  length(missing_train_models) > 0
) {
  
  stop(
    paste0(
      "Training probability缺少：",
      paste(
        missing_train_models,
        collapse = ", "
      )
    )
  )
}


if (
  length(missing_valid_models) > 0
) {
  
  stop(
    paste0(
      "Validation probability缺少：",
      paste(
        missing_valid_models,
        collapse = ", "
      )
    )
  )
}


# ============================================================
# 10. 检查预测概率
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "Prediction probability range\n"
)

cat(
  "====================================\n"
)


for (
  m in model_order
) {
  
  cat(
    "\n",
    m,
    "\n"
  )
  
  cat(
    "Training:",
    min(
      training_prob[[m]],
      na.rm = TRUE
    ),
    "~",
    max(
      training_prob[[m]],
      na.rm = TRUE
    ),
    "\n"
  )
  
  cat(
    "Validation:",
    min(
      validation_prob[[m]],
      na.rm = TRUE
    ),
    "~",
    max(
      validation_prob[[m]],
      na.rm = TRUE
    ),
    "\n"
  )
}


# ============================================================
# 11. DCA函数
#
# 计算：
# Net Benefit =
# TP/N - FP/N * threshold/(1-threshold)
# ============================================================

calculate_dca <- function(
    y,
    prob,
    model_name,
    dataset_name,
    thresholds
) {
  
  
  result <- data.frame()
  
  
  keep <- complete.cases(
    y,
    prob
  )
  
  
  y <- y[keep]
  prob <- prob[keep]
  
  
  N <- length(y)
  
  
  prevalence <- mean(
    y == 1
  )
  
  
  for (
    pt in thresholds
  ) {
    
    predicted_positive <-
      prob >= pt
    
    
    TP <- sum(
      predicted_positive &
        y == 1
    )
    
    
    FP <- sum(
      predicted_positive &
        y == 0
    )
    
    
    # --------------------------------------------
    # 模型Net Benefit
    # --------------------------------------------
    
    net_benefit <-
      (
        TP / N
      ) -
      (
        FP / N
      ) *
      (
        pt / (1 - pt)
      )
    
    
    # --------------------------------------------
    # Treat All
    # --------------------------------------------
    
    net_benefit_all <-
      prevalence -
      (
        1 - prevalence
      ) *
      (
        pt / (1 - pt)
      )
    
    
    # --------------------------------------------
    # Treat None
    # --------------------------------------------
    
    net_benefit_none <- 0
    
    
    result <- rbind(
      result,
      data.frame(
        Dataset =
          dataset_name,
        Model =
          model_name,
        Threshold =
          pt,
        NetBenefit =
          net_benefit,
        TreatAll =
          net_benefit_all,
        TreatNone =
          net_benefit_none
      )
    )
    
  }
  
  
  return(
    result
  )
}


# ============================================================
# 12. 阈值范围
#
# 不再固定0.8
# 根据实际研究场景：
# 0.01 ~ 0.99
#
# 这样可以避免你之前出现：
# “横坐标到0.8但曲线还没落下来”
# ============================================================

thresholds <- seq(
  0.01,
  0.99,
  by = 0.01
)


# ============================================================
# 13. 计算Training DCA
# ============================================================

dca_train_list <- list()


for (
  m in model_order
) {
  
  cat(
    "Training DCA:",
    m,
    "\n"
  )
  
  
  dca_train_list[[m]] <-
    calculate_dca(
      y =
        y_train,
      prob =
        training_prob[[m]],
      model_name =
        m,
      dataset_name =
        "Training",
      thresholds =
        thresholds
    )
}


dca_train <- bind_rows(
  dca_train_list
)


# ============================================================
# 14. 计算Validation DCA
# ============================================================

dca_valid_list <- list()


for (
  m in model_order
) {
  
  cat(
    "Validation DCA:",
    m,
    "\n"
  )
  
  
  dca_valid_list[[m]] <-
    calculate_dca(
      y =
        y_valid,
      prob =
        validation_prob[[m]],
      model_name =
        m,
      dataset_name =
        "Validation",
      thresholds =
        thresholds
    )
}


dca_validation <- bind_rows(
  dca_valid_list
)


# ============================================================
# 15. 合并DCA
# ============================================================

dca_all <- bind_rows(
  dca_train,
  dca_validation
)


# ============================================================
# 16. 检查DCA
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "DCA data\n"
)

cat(
  "====================================\n"
)

print(
  head(
    dca_all
  )
)

print(
  table(
    dca_all$Dataset,
    dca_all$Model
  )
)


# ============================================================
# 17. 自动确定Y轴
#
# 重点：
# 不让Y轴出现 -50 这种错误
#
# DCA Net Benefit本身通常在较小范围内。
# 我们只显示实际数据的合理范围。
# ============================================================

model_only_values <-
  dca_all %>%
  filter(
    Model %in%
      model_order
  ) %>%
  pull(
    NetBenefit
  )


# 取模型曲线的最大值
y_max_model <-
  max(
    model_only_values,
    na.rm = TRUE
  )


# 如果最大值异常
if (
  !is.finite(
    y_max_model
  )
) {
  
  stop(
    "DCA Net Benefit计算失败，请检查概率数据。"
  )
}


# --------------------------------------------
# Y轴上限
# --------------------------------------------

y_upper <-
  max(
    0.05,
    y_max_model * 1.15
  )


# --------------------------------------------
# Y轴下限
#
# 为了避免图下面出现大片空白，
# 只允许轻微显示负值。
# --------------------------------------------

y_min_model <-
  min(
    model_only_values,
    na.rm = TRUE
  )


y_lower <-
  min(
    0,
    y_min_model
  )


# 如果负值特别极端
# 限制到最大值的合理范围
if (
  y_lower <
  -0.05
) {
  
  y_lower <- -0.05
}


# ============================================================
# 18. DCA绘图函数
# ============================================================

plot_dca <- function(
    dca_df,
    title_text
) {
  
  
  # ----------------------------------------------------------
  # 模型数据
  # ----------------------------------------------------------
  
  model_df <-
    dca_df %>%
    filter(
      Model %in%
        model_order
    ) %>%
    mutate(
      Model =
        factor(
          Model,
          levels =
            model_order
        )
    )
  
  
  # ----------------------------------------------------------
  # Treat All
  # ----------------------------------------------------------
  
  all_df <-
    dca_df %>%
    distinct(
      Threshold,
      TreatAll
    ) %>%
    arrange(
      Threshold
    )
  
  
  # ----------------------------------------------------------
  # Treat None
  # ----------------------------------------------------------
  
  none_df <-
    data.frame(
      Threshold =
        thresholds,
      TreatNone =
        0
    )
  
  
  # ----------------------------------------------------------
  # 作图
  # ----------------------------------------------------------
  
  p <-
    ggplot() +
    
    
    # ========================================================
  # Treat All
  # ========================================================
  
  geom_line(
    data =
      all_df,
    aes(
      x =
        Threshold,
      y =
        TreatAll
    ),
    color =
      "grey45",
    linetype =
      "dashed",
    linewidth =
      0.8
  ) +
    
    
    # ========================================================
  # Treat None
  # ========================================================
  
  geom_line(
    data =
      none_df,
    aes(
      x =
        Threshold,
      y =
        TreatNone
    ),
    color =
      "black",
    linetype =
      "dotted",
    linewidth =
      0.8
  ) +
    
    
    # ========================================================
  # 8个模型
  # ========================================================
  
  geom_line(
    data =
      model_df,
    aes(
      x =
        Threshold,
      y =
        NetBenefit,
      color =
        Model,
      linewidth =
        Model
    ),
    lineend =
      "round"
  ) +
    
    
    # ========================================================
  # 0线
  # ========================================================
  
  geom_hline(
    yintercept =
      0,
    color =
      "black",
    linewidth =
      0.5
  ) +
    
    
    # ========================================================
  # 颜色
  # ========================================================
  
  scale_color_manual(
    values =
      dca_colors,
    breaks =
      model_order
  ) +
    
    
    # ========================================================
  # XGB加粗
  # ========================================================
  
  scale_linewidth_manual(
    values =
      c(
        GLM = 0.9,
        DT  = 0.9,
        RF  = 0.9,
        SVM = 0.9,
        XGB = 1.6,
        NN  = 0.9,
        KNN = 0.9,
        ADA = 0.9
      ),
    guide =
      "none"
  ) +
    
    
    # ========================================================
  # X轴
  #
  # 0.99结束
  # 确保曲线可以完整落到接近X轴的位置
  # ========================================================
  
  scale_x_continuous(
    limits =
      c(
        0,
        0.99
      ),
    breaks =
      seq(
        0,
        0.8,
        0.1
      ),
    expand =
      c(
        0,
        0
      )
  ) +
    
    
    # ========================================================
  # Y轴
  # ========================================================
  
  scale_y_continuous(
    limits =
      c(
        y_lower,
        y_upper
      ),
    expand =
      expansion(
        mult =
          c(
            0.02,
            0.04
          )
      )
  ) +
    
    
    # ========================================================
  # 标签
  # ========================================================
  
  labs(
    title =
      title_text,
    x =
      "Threshold probability",
    y =
      "Net benefit",
    color =
      NULL
  ) +
    
    
    # ========================================================
  # 主题
  # ========================================================
  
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
            15
        ),
      
      
      axis.title =
        element_text(
          face =
            "bold",
          size =
            13
        ),
      
      
      axis.text =
        element_text(
          color =
            "black",
          size =
            11
        ),
      
      
      panel.border =
        element_rect(
          color =
            "black",
          fill =
            NA,
          linewidth =
            0.8
        ),
      
      
      axis.line =
        element_blank(),
      
      
      # ======================================================
      # 图例
      #
      # 往右 + 往下
      # ======================================================
      
      legend.position =
        c(
          0.90,
          0.68
        ),
      
      
      legend.background =
        element_blank(),
      
      
      legend.key =
        element_blank(),
      
      
      legend.text =
        element_text(
          size =
            8.5
        ),
      
      
      legend.spacing.y =
        unit(
          0.05,
          "cm"
        )
    )
  
  
  return(
    p
  )
}


# ============================================================
# 19. Training DCA图
# ============================================================

p_dca_training <-
  plot_dca(
    dca_train,
    "Training cohort"
  )


# ============================================================
# 20. Validation DCA图
# ============================================================

p_dca_validation <-
  plot_dca(
    dca_validation,
    "Internal validation cohort"
  )


# ============================================================
# 21. 显示Training
# ============================================================

print(
  p_dca_training
)


# ============================================================
# 22. 显示Validation
# ============================================================

print(
  p_dca_validation
)


# ============================================================
# 23. 合并图
# ============================================================

p_dca_combined <-
  p_dca_training /
  p_dca_validation


print(
  p_dca_combined
)


# ============================================================
# 24. 保存Training TIFF
# ============================================================

ggsave(
  "STAS_8models_DCA_Training.tiff",
  p_dca_training,
  width =
    8,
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
# 25. 保存Validation TIFF
# ============================================================

ggsave(
  "STAS_8models_DCA_Validation.tiff",
  p_dca_validation,
  width =
    8,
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
# 26. 保存Combined TIFF
# ============================================================

ggsave(
  "STAS_8models_DCA_Training_Validation.tiff",
  p_dca_combined,
  width =
    8,
  height =
    13,
  units =
    "in",
  dpi =
    600,
  compression =
    "lzw"
)


# ============================================================
# 27. 保存Training PDF
# ============================================================

ggsave(
  "STAS_8models_DCA_Training.pdf",
  p_dca_training,
  width =
    8,
  height =
    7,
  units =
    "in"
)


# ============================================================
# 28. 保存Validation PDF
# ============================================================

ggsave(
  "STAS_8models_DCA_Validation.pdf",
  p_dca_validation,
  width =
    8,
  height =
    7,
  units =
    "in"
)


# ============================================================
# 29. 保存Combined PDF
# ============================================================

ggsave(
  "STAS_8models_DCA_Training_Validation.pdf",
  p_dca_combined,
  width =
    8,
  height =
    13,
  units =
    "in"
)


# ============================================================
# 30. 保存DCA全部原始数据
# ============================================================

write.csv(
  dca_train,
  "STAS_8models_DCA_training_data.csv",
  row.names =
    FALSE
)


write.csv(
  dca_validation,
  "STAS_8models_DCA_validation_data.csv",
  row.names =
    FALSE
)


write.csv(
  dca_all,
  "STAS_8models_DCA_all_data.csv",
  row.names =
    FALSE
)


saveRDS(
  dca_train,
  "STAS_8models_DCA_training_data.rds"
)


saveRDS(
  dca_validation,
  "STAS_8models_DCA_validation_data.rds"
)


saveRDS(
  dca_all,
  "STAS_8models_DCA_all_data.rds"
)


# ============================================================
# 31. 输出完成信息
# ============================================================

cat(
  "\n\n"
)

cat(
  "====================================================\n"
)

cat(
  "STAS 8-MODEL DCA COMPLETED\n"
)

cat(
  "====================================================\n"
)

cat(
  "\nTraining:\n"
)

cat(
  "STAS_8models_DCA_Training.tiff\n"
)

cat(
  "STAS_8models_DCA_Training.pdf\n"
)

cat(
  "\nValidation:\n"
)

cat(
  "STAS_8models_DCA_Validation.tiff\n"
)

cat(
  "STAS_8models_DCA_Validation.pdf\n"
)

cat(
  "\nCombined:\n"
)

cat(
  "STAS_8models_DCA_Training_Validation.tiff\n"
)

cat(
  "STAS_8models_DCA_Training_Validation.pdf\n"
)

cat(
  "\nRaw data:\n"
)

cat(
  "STAS_8models_DCA_training_data.csv\n"
)

cat(
  "STAS_8models_DCA_validation_data.csv\n"
)

cat(
  "STAS_8models_DCA_all_data.csv\n"
)

cat(
  "\n====================================================\n"
)