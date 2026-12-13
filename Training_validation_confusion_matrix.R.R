# ============================================================
# STAS 8 Models
# Confusion Matrix
#
# Training + Internal Validation
#
# 8 models together
#
# Threshold = 0.50
#
# ============================================================


# ============================================================
# 0. 加载包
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
# 2. ROC相同颜色
# ============================================================

model_colors <- c(
  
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
# 3. 分类阈值
# ============================================================

threshold <- 0.50


# ============================================================
# 4. 检查training_prob
# ============================================================

if (
  !exists("training_prob")
) {
  
  if (
    file.exists(
      "STAS_8models_training_probability.rds"
    )
  ) {
    
    training_prob <-
      readRDS(
        "STAS_8models_training_probability.rds"
      )
    
  } else {
    
    stop(
      "没有 training_prob，请先加载预测概率文件。"
    )
    
  }
  
}


# ============================================================
# 5. 检查validation_prob
# ============================================================

if (
  !exists("validation_prob")
) {
  
  if (
    file.exists(
      "STAS_8models_validation_probability.rds"
    )
  ) {
    
    validation_prob <-
      readRDS(
        "STAS_8models_validation_probability.rds"
      )
    
  } else {
    
    stop(
      "没有 validation_prob，请先加载预测概率文件。"
    )
    
  }
  
}


# ============================================================
# 6. 检查train_data
# ============================================================

if (
  !exists("train_data")
) {
  
  if (
    file.exists(
      "STAS_8models_FINAL_complete.RData"
    )
  ) {
    
    load(
      "STAS_8models_FINAL_complete.RData"
    )
    
  }
  
}


# ============================================================
# 7. 检查valid_data
# ============================================================

if (
  !exists("train_data") ||
  !exists("valid_data")
) {
  
  stop(
    "\n当前环境中没有 train_data / valid_data。\n",
    "请先加载 STAS_8models_FINAL_complete.RData。"
  )
  
}


# ============================================================
# 8. 创建结局变量
# ============================================================

get_y <- function(x) {
  
  if (
    is.factor(x)
  ) {
    
    x <-
      as.character(x)
    
  }
  
  
  if (
    all(
      x %in%
      c(
        "No",
        "Yes"
      )
    )
  ) {
    
    x <-
      ifelse(
        x == "Yes",
        1,
        0
      )
    
  } else {
    
    x <-
      as.numeric(x)
    
  }
  
  
  return(x)
  
}


y_train <-
  get_y(
    train_data$STAS
  )


y_valid <-
  get_y(
    valid_data$STAS
  )


# ============================================================
# 9. 检查
# ============================================================

cat("\n====================================\n")
cat("Training STAS\n")
cat("====================================\n")

print(
  table(
    y_train,
    useNA = "ifany"
  )
)


cat("\n====================================\n")
cat("Validation STAS\n")
cat("====================================\n")

print(
  table(
    y_valid,
    useNA = "ifany"
  )
)


# ============================================================
# 10. 单个模型计算混淆矩阵
# ============================================================

calculate_cm <- function(
    y,
    prob,
    model_name,
    dataset_name,
    threshold = 0.50
) {
  
  
  # ----------------------------------------------------------
  # 转换
  # ----------------------------------------------------------
  
  y <-
    as.numeric(y)
  
  prob <-
    as.numeric(prob)
  
  
  # ----------------------------------------------------------
  # 去掉NA
  # ----------------------------------------------------------
  
  keep <-
    complete.cases(
      y,
      prob
    )
  
  
  y <-
    y[keep]
  
  prob <-
    prob[keep]
  
  
  # ----------------------------------------------------------
  # 预测
  # ----------------------------------------------------------
  
  pred <-
    ifelse(
      prob >= threshold,
      1,
      0
    )
  
  
  # ----------------------------------------------------------
  # 四格
  # ----------------------------------------------------------
  
  TN <-
    sum(
      pred == 0 &
        y == 0
    )
  
  
  FP <-
    sum(
      pred == 1 &
        y == 0
    )
  
  
  FN <-
    sum(
      pred == 0 &
        y == 1
    )
  
  
  TP <-
    sum(
      pred == 1 &
        y == 1
    )
  
  
  # ----------------------------------------------------------
  # 样本量
  # ----------------------------------------------------------
  
  N <-
    TN +
    FP +
    FN +
    TP
  
  
  # ----------------------------------------------------------
  # Accuracy
  # ----------------------------------------------------------
  
  Accuracy <-
    (
      TP +
        TN
    ) /
    N
  
  
  # ----------------------------------------------------------
  # Sensitivity
  # ----------------------------------------------------------
  
  Sensitivity <-
    ifelse(
      TP + FN == 0,
      NA,
      TP /
        (
          TP +
            FN
        )
    )
  
  
  # ----------------------------------------------------------
  # Specificity
  # ----------------------------------------------------------
  
  Specificity <-
    ifelse(
      TN + FP == 0,
      NA,
      TN /
        (
          TN +
            FP
        )
    )
  
  
  # ----------------------------------------------------------
  # PPV
  # ----------------------------------------------------------
  
  PPV <-
    ifelse(
      TP + FP == 0,
      NA,
      TP /
        (
          TP +
            FP
        )
    )
  
  
  # ----------------------------------------------------------
  # NPV
  # ----------------------------------------------------------
  
  NPV <-
    ifelse(
      TN + FN == 0,
      NA,
      TN /
        (
          TN +
            FN
        )
    )
  
  
  # ----------------------------------------------------------
  # F1
  # ----------------------------------------------------------
  
  F1 <-
    ifelse(
      2 * TP + FP + FN == 0,
      NA,
      2 * TP /
        (
          2 * TP +
            FP +
            FN
        )
    )
  
  
  # ----------------------------------------------------------
  # 返回
  # ----------------------------------------------------------
  
  data.frame(
    
    Model =
      model_name,
    
    Dataset =
      dataset_name,
    
    TN =
      TN,
    
    FP =
      FP,
    
    FN =
      FN,
    
    TP =
      TP,
    
    N =
      N,
    
    Accuracy =
      Accuracy,
    
    Sensitivity =
      Sensitivity,
    
    Specificity =
      Specificity,
    
    PPV =
      PPV,
    
    NPV =
      NPV,
    
    F1 =
      F1,
    
    Threshold =
      threshold
    
  )
  
}


# ============================================================
# 11. Training 8模型
# ============================================================

cm_train_list <-
  list()


for (
  m in model_order
) {
  
  cat(
    "\nTraining:",
    m,
    "\n"
  )
  
  
  cm_train_list[[m]] <-
    calculate_cm(
      
      y =
        y_train,
      
      prob =
        training_prob[[m]],
      
      model_name =
        m,
      
      dataset_name =
        "Training",
      
      threshold =
        threshold
      
    )
  
}


cm_training <-
  bind_rows(
    cm_train_list
  )


# ============================================================
# 12. Validation 8模型
# ============================================================

cm_valid_list <-
  list()


for (
  m in model_order
) {
  
  cat(
    "\nValidation:",
    m,
    "\n"
  )
  
  
  cm_valid_list[[m]] <-
    calculate_cm(
      
      y =
        y_valid,
      
      prob =
        validation_prob[[m]],
      
      model_name =
        m,
      
      dataset_name =
        "Internal validation",
      
      threshold =
        threshold
      
    )
  
}


cm_validation <-
  bind_rows(
    cm_valid_list
  )


# ============================================================
# 13. 查看结果
# ============================================================

cat("\n")
cat("====================================================\n")
cat("TRAINING CONFUSION MATRIX RESULTS\n")
cat("====================================================\n")

print(
  cm_training
)


cat("\n")
cat("====================================================\n")
cat("VALIDATION CONFUSION MATRIX RESULTS\n")
cat("====================================================\n")

print(
  cm_validation
)


# ============================================================
# 14. 合并
# ============================================================

cm_all <-
  bind_rows(
    
    cm_training,
    
    cm_validation
    
  )


# ============================================================
# 15. 保存完整结果
# ============================================================

write.csv(
  
  cm_training,
  
  "STAS_8models_ConfusionMatrix_Training.csv",
  
  row.names =
    FALSE
  
)


write.csv(
  
  cm_validation,
  
  "STAS_8models_ConfusionMatrix_Validation.csv",
  
  row.names =
    FALSE
  
)


write.csv(
  
  cm_all,
  
  "STAS_8models_ConfusionMatrix_All.csv",
  
  row.names =
    FALSE
  
)


# ============================================================
# 16. 整理Training混淆矩阵用于画图
# ============================================================

make_cm_plot_data <- function(
    cm_table
) {
  
  
  result <-
    bind_rows(
      
      cm_table %>%
        transmute(
          
          Model,
          
          Cell =
            "TN",
          
          Value =
            TN,
          
          Row =
            "Actual No",
          
          Column =
            "Predicted No"
          
        ),
      
      cm_table %>%
        transmute(
          
          Model,
          
          Cell =
            "FP",
          
          Value =
            FP,
          
          Row =
            "Actual No",
          
          Column =
            "Predicted Yes"
          
        ),
      
      cm_table %>%
        transmute(
          
          Model,
          
          Cell =
            "FN",
          
          Value =
            FN,
          
          Row =
            "Actual Yes",
          
          Column =
            "Predicted No"
          
        ),
      
      cm_table %>%
        transmute(
          
          Model,
          
          Cell =
            "TP",
          
          Value =
            TP,
          
          Row =
            "Actual Yes",
          
          Column =
            "Predicted Yes"
          
        )
      
    )
  
  
  return(
    result
  )
  
}


# ============================================================
# 17. Training绘图数据
# ============================================================

plot_train_data <-
  make_cm_plot_data(
    cm_training
  )


# ============================================================
# 18. Validation绘图数据
# ============================================================

plot_valid_data <-
  make_cm_plot_data(
    cm_validation
  )


# ============================================================
# 19. 混淆矩阵绘图函数
# ============================================================

plot_confusion_matrix <- function(
    
  plot_data,
  
  cm_table,
  
  title_text
  
) {
  
  
  # ----------------------------------------------------------
  # 模型factor
  # ----------------------------------------------------------
  
  plot_data$Model <-
    factor(
      
      plot_data$Model,
      
      levels =
        model_order
      
    )
  
  
  # ----------------------------------------------------------
  # Row顺序
  # ----------------------------------------------------------
  
  plot_data$Row <-
    factor(
      
      plot_data$Row,
      
      levels =
        c(
          "Actual Yes",
          "Actual No"
        )
      
    )
  
  
  # ----------------------------------------------------------
  # Column顺序
  # ----------------------------------------------------------
  
  plot_data$Column <-
    factor(
      
      plot_data$Column,
      
      levels =
        c(
          "Predicted No",
          "Predicted Yes"
        )
      
    )
  
  
  # ----------------------------------------------------------
  # 画图
  # ----------------------------------------------------------
  
  p <-
    
    ggplot(
      
      plot_data,
      
      aes(
        
        x =
          Column,
        
        y =
          Row,
        
        fill =
          Model
        
      )
      
    ) +
    
    
    # --------------------------------------------------------
  # 方格
  # --------------------------------------------------------
  
  geom_tile(
    
    color =
      "white",
    
    linewidth =
      0.8
    
  ) +
    
    
    # --------------------------------------------------------
  # 数字
  # --------------------------------------------------------
  
  geom_text(
    
    aes(
      
      label =
        paste0(
          
          Cell,
          
          "\n",
          
          Value
          
        )
      
    ),
    
    size =
      4.0,
    
    fontface =
      "bold"
    
  ) +
    
    
    # --------------------------------------------------------
  # 每个模型单独一个panel
  # --------------------------------------------------------
  
  facet_wrap(
    
    ~ Model,
    
    ncol =
      4
    
  ) +
    
    
    # --------------------------------------------------------
  # 使用模型颜色
  # --------------------------------------------------------
  
  scale_fill_manual(
    
    values =
      model_colors
    
  ) +
    
    
    # --------------------------------------------------------
  # X轴
  # --------------------------------------------------------
  
  scale_x_discrete(
    
    drop =
      FALSE
    
  ) +
    
    
    # --------------------------------------------------------
  # Y轴
  # --------------------------------------------------------
  
  scale_y_discrete(
    
    drop =
      FALSE
    
  ) +
    
    
    # --------------------------------------------------------
  # 标题
  # --------------------------------------------------------
  
  labs(
    
    title =
      title_text,
    
    x =
      NULL,
    
    y =
      NULL
    
  ) +
    
    
    # --------------------------------------------------------
  # 经典主题
  # --------------------------------------------------------
  
  theme_classic(
    
    base_size =
      12
    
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
      
      strip.background =
        element_rect(
          
          color =
            "black",
          
          fill =
            "white",
          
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
      
      axis.text.x =
        element_text(
          
          color =
            "black",
          
          size =
            9,
          
          angle =
            0
          
        ),
      
      axis.text.y =
        element_text(
          
          color =
            "black",
          
          size =
            9
          
        ),
      
      axis.ticks =
        element_blank(),
      
      legend.position =
        "none",
      
      panel.spacing =
        unit(
          1,
          "cm"
        )
      
    )
  
  
  return(
    p
  )
  
}


# ============================================================
# 20. Training图
# ============================================================

p_cm_training <-
  plot_confusion_matrix(
    
    plot_data =
      plot_train_data,
    
    cm_table =
      cm_training,
    
    title_text =
      "Training cohort"
    
  )


# ============================================================
# 21. Validation图
# ============================================================

p_cm_validation <-
  plot_confusion_matrix(
    
    plot_data =
      plot_valid_data,
    
    cm_table =
      cm_validation,
    
    title_text =
      "Internal validation cohort"
    
  )


# ============================================================
# 22. 显示Training
# ============================================================

print(
  p_cm_training
)


# ============================================================
# 23. 显示Validation
# ============================================================

print(
  p_cm_validation
)


# ============================================================
# 24. 保存Training TIFF
# ============================================================

ggsave(
  
  "STAS_8models_ConfusionMatrix_Training.tiff",
  
  p_cm_training,
  
  width =
    10,
  
  height =
    7.5,
  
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
  
  "STAS_8models_ConfusionMatrix_Validation.tiff",
  
  p_cm_validation,
  
  width =
    10,
  
  height =
    7.5,
  
  units =
    "in",
  
  dpi =
    600,
  
  compression =
    "lzw"
  
)


# ============================================================
# 26. 保存Training PDF
# ============================================================

ggsave(
  
  "STAS_8models_ConfusionMatrix_Training.pdf",
  
  p_cm_training,
  
  width =
    10,
  
  height =
    7.5,
  
  units =
    "in"
  
)


# ============================================================
# 27. 保存Validation PDF
# ============================================================

ggsave(
  
  "STAS_8models_ConfusionMatrix_Validation.pdf",
  
  p_cm_validation,
  
  width =
    10,
  
  height =
    7.5,
  
  units =
    "in"
  
)


# ============================================================
# 28. 最终性能汇总
# ============================================================

cat("\n\n")
cat("============================================================\n")
cat("TRAINING PERFORMANCE\n")
cat("============================================================\n")

print(
  
  cm_training %>%
    
    select(
      
      Model,
      
      TN,
      
      FP,
      
      FN,
      
      TP,
      
      Accuracy,
      
      Sensitivity,
      
      Specificity,
      
      PPV,
      
      NPV,
      
      F1
      
    )
  
)


cat("\n\n")
cat("============================================================\n")
cat("INTERNAL VALIDATION PERFORMANCE\n")
cat("============================================================\n")

print(
  
  cm_validation %>%
    
    select(
      
      Model,
      
      TN,
      
      FP,
      
      FN,
      
      TP,
      
      Accuracy,
      
      Sensitivity,
      
      Specificity,
      
      PPV,
      
      NPV,
      
      F1
      
    )
  
)


# ============================================================
# 29. 最终提示
# ============================================================

cat("\n\n")
cat("============================================================\n")
cat("CONFUSION MATRIX ANALYSIS COMPLETED\n")
cat("============================================================\n")

cat("\nThreshold = 0.50\n")

cat("\nTraining:\n")
cat(
  "8 models × 1 confusion matrix\n"
)

cat("\nValidation:\n")
cat(
  "8 models × 1 confusion matrix\n"
)

cat("\nSaved:\n")

cat(
  "STAS_8models_ConfusionMatrix_Training.tiff\n"
)

cat(
  "STAS_8models_ConfusionMatrix_Validation.tiff\n"
)

cat(
  "STAS_8models_ConfusionMatrix_Training.pdf\n"
)

cat(
  "STAS_8models_ConfusionMatrix_Validation.pdf\n"
)

cat(
  "STAS_8models_ConfusionMatrix_All.csv\n"
)

cat("\n============================================================\n")