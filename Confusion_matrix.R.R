# ============================================================
# STAS 8-model confusion matrix
#
# Training:
#   8 models in ONE figure
#
# Internal validation:
#   8 models in ONE figure
#
# Total:
#   2 figures
#
# Cutoff = 0.5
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
# 2. 检查对象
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
      "当前环境缺少：",
      paste(
        missing_objects,
        collapse = ", "
      )
    )
  )
}


# ============================================================
# 3. 检查模型概率
# ============================================================

if (
  !all(
    model_order %in%
    names(training_prob)
  )
) {
  
  stop(
    "training_prob 中缺少部分模型。"
  )
}


if (
  !all(
    model_order %in%
    names(validation_prob)
  )
) {
  
  stop(
    "validation_prob 中缺少部分模型。"
  )
}


# ============================================================
# 4. STAS转换函数
# ============================================================

convert_stas <- function(x) {
  
  if (
    is.factor(x)
  ) {
    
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
            "Positive",
            "positive",
            "STAS+"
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


# ============================================================
# 5. Outcome
# ============================================================

y_train <-
  convert_stas(
    train_data$STAS
  )


y_valid <-
  convert_stas(
    valid_data$STAS
  )


# ============================================================
# 6. cutoff
# ============================================================

cutoff <- 0.5


# ============================================================
# 7. 检查病例
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "Training STAS\n"
)

cat(
  "====================================\n"
)

print(
  table(
    y_train,
    useNA =
      "ifany"
  )
)


cat(
  "\n====================================\n"
)

cat(
  "Internal validation STAS\n"
)

cat(
  "====================================\n"
)

print(
  table(
    y_valid,
    useNA =
      "ifany"
  )
)


# ============================================================
# 8. 混淆矩阵计算函数
# ============================================================

calculate_cm <- function(
    y,
    prob,
    model_name,
    dataset_name,
    cutoff = 0.5
) {
  
  
  # ----------------------------------------------------------
  # 去除NA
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
  # probability限制
  # ----------------------------------------------------------
  
  prob <-
    pmin(
      pmax(
        prob,
        0
      ),
      1
    )
  
  
  # ----------------------------------------------------------
  # 分类
  # ----------------------------------------------------------
  
  pred <-
    ifelse(
      prob >= cutoff,
      1,
      0
    )
  
  
  # ----------------------------------------------------------
  # TP
  # ----------------------------------------------------------
  
  TP <-
    sum(
      pred == 1 &
        y == 1
    )
  
  
  # ----------------------------------------------------------
  # TN
  # ----------------------------------------------------------
  
  TN <-
    sum(
      pred == 0 &
        y == 0
    )
  
  
  # ----------------------------------------------------------
  # FP
  # ----------------------------------------------------------
  
  FP <-
    sum(
      pred == 1 &
        y == 0
    )
  
  
  # ----------------------------------------------------------
  # FN
  # ----------------------------------------------------------
  
  FN <-
    sum(
      pred == 0 &
        y == 1
    )
  
  
  # ----------------------------------------------------------
  # Accuracy
  # ----------------------------------------------------------
  
  Accuracy <-
    (
      TP +
        TN
    ) /
    (
      TP +
        TN +
        FP +
        FN
    )
  
  
  # ----------------------------------------------------------
  # Sensitivity
  # ----------------------------------------------------------
  
  Sensitivity <-
    ifelse(
      TP + FN > 0,
      TP /
        (
          TP +
            FN
        ),
      NA
    )
  
  
  # ----------------------------------------------------------
  # Specificity
  # ----------------------------------------------------------
  
  Specificity <-
    ifelse(
      TN + FP > 0,
      TN /
        (
          TN +
            FP
        ),
      NA
    )
  
  
  # ----------------------------------------------------------
  # PPV
  # ----------------------------------------------------------
  
  PPV <-
    ifelse(
      TP + FP > 0,
      TP /
        (
          TP +
            FP
        ),
      NA
    )
  
  
  # ----------------------------------------------------------
  # NPV
  # ----------------------------------------------------------
  
  NPV <-
    ifelse(
      TN + FN > 0,
      TN /
        (
          TN +
            FN
        ),
      NA
    )
  
  
  # ----------------------------------------------------------
  # F1
  # ----------------------------------------------------------
  
  F1 <-
    ifelse(
      2 * TP +
        FP +
        FN > 0,
      
      2 * TP /
        (
          2 * TP +
            FP +
            FN
        ),
      
      NA
    )
  
  
  # ----------------------------------------------------------
  # 返回
  # ----------------------------------------------------------
  
  data.frame(
    
    Dataset =
      dataset_name,
    
    Model =
      model_name,
    
    TP =
      TP,
    
    TN =
      TN,
    
    FP =
      FP,
    
    FN =
      FN,
    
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
    
    N =
      length(y)
  )
}


# ============================================================
# 9. Training混淆矩阵
# ============================================================

cm_train_list <- list()


for (
  m in model_order
) {
  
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
      
      cutoff =
        cutoff
    )
}


cm_training <-
  bind_rows(
    cm_train_list
  )


# ============================================================
# 10. Validation混淆矩阵
# ============================================================

cm_valid_list <- list()


for (
  m in model_order
) {
  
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
      
      cutoff =
        cutoff
    )
}


cm_validation <-
  bind_rows(
    cm_valid_list
  )


# ============================================================
# 11. 打印Training
# ============================================================

cat(
  "\n\n============================================\n"
)

cat(
  "TRAINING\n"
)

cat(
  "============================================\n"
)

print(
  cm_training[
    ,
    c(
      "Model",
      "TP",
      "TN",
      "FP",
      "FN",
      "Accuracy",
      "Sensitivity",
      "Specificity",
      "PPV",
      "NPV",
      "F1"
    )
  ]
)


# ============================================================
# 12. 打印Validation
# ============================================================

cat(
  "\n\n============================================\n"
)

cat(
  "INTERNAL VALIDATION\n"
)

cat(
  "============================================\n"
)

print(
  cm_validation[
    ,
    c(
      "Model",
      "TP",
      "TN",
      "FP",
      "FN",
      "Accuracy",
      "Sensitivity",
      "Specificity",
      "PPV",
      "NPV",
      "F1"
    )
  ]
)


# ============================================================
# 13. 创建绘图数据
# ============================================================

make_plot_data <- function(
    cm_df
) {
  
  
  result <- data.frame()
  
  
  for (
    i in seq_len(
      nrow(cm_df)
    )
  ) {
    
    row <-
      cm_df[i, ]
    
    
    temp <-
      data.frame(
        
        Model =
          row$Model,
        
        Actual =
          c(
            "No STAS",
            "No STAS",
            "STAS",
            "STAS"
          ),
        
        Predicted =
          c(
            "No STAS",
            "STAS",
            "No STAS",
            "STAS"
          ),
        
        Count =
          c(
            row$TN,
            row$FP,
            row$FN,
            row$TP
          )
      )
    
    
    result <-
      rbind(
        result,
        temp
      )
  }
  
  
  result$Model <-
    factor(
      result$Model,
      levels =
        model_order
    )
  
  
  result$Actual <-
    factor(
      result$Actual,
      levels =
        c(
          "No STAS",
          "STAS"
        )
    )
  
  
  result$Predicted <-
    factor(
      result$Predicted,
      levels =
        c(
          "No STAS",
          "STAS"
        )
    )
  
  
  return(
    result
  )
}


plot_train <-
  make_plot_data(
    cm_training
  )


plot_valid <-
  make_plot_data(
    cm_validation
  )


# ============================================================
# 14. Training 8模型图
# ============================================================

p_training_cm <-
  
  ggplot(
    
    plot_train,
    
    aes(
      
      x =
        Predicted,
      
      y =
        Actual,
      
      fill =
        Count
      
    )
    
  ) +
  
  
  geom_tile(
    
    color =
      "white",
    
    linewidth =
      0.9
    
  ) +
  
  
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
  
  
  facet_wrap(
    
    ~ Model,
    
    nrow =
      2,
    
    ncol =
      4
    
  ) +
  
  
  scale_fill_gradient(
    
    low =
      "white",
    
    high =
      "#3C5488"
    
  ) +
  
  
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
  
  
  labs(
    
    title =
      "Confusion matrices — Training cohort",
    
    x =
      "Predicted",
    
    y =
      "Observed",
    
    fill =
      "Count"
    
  ) +
  
  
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
# 15. Validation 8模型图
# ============================================================

p_validation_cm <-
  
  ggplot(
    
    plot_valid,
    
    aes(
      
      x =
        Predicted,
      
      y =
        Actual,
      
      fill =
        Count
      
    )
    
  ) +
  
  
  geom_tile(
    
    color =
      "white",
    
    linewidth =
      0.9
    
  ) +
  
  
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
  
  
  facet_wrap(
    
    ~ Model,
    
    nrow =
      2,
    
    ncol =
      4
    
  ) +
  
  
  scale_fill_gradient(
    
    low =
      "white",
    
    high =
      "#3C5488"
    
  ) +
  
  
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
  
  
  labs(
    
    title =
      "Confusion matrices — Internal validation cohort",
    
    x =
      "Predicted",
    
    y =
      "Observed",
    
    fill =
      "Count"
    
  ) +
  
  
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
# 16. 显示
# ============================================================

print(
  p_training_cm
)

print(
  p_validation_cm
)


# ============================================================
# 17. 保存Training
# ============================================================

ggsave(
  
  "STAS_8models_ConfusionMatrix_Training.tiff",
  
  p_training_cm,
  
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


ggsave(
  
  "STAS_8models_ConfusionMatrix_Training.pdf",
  
  p_training_cm,
  
  width =
    12,
  
  height =
    7,
  
  units =
    "in"
)


# ============================================================
# 18. 保存Validation
# ============================================================

ggsave(
  
  "STAS_8models_ConfusionMatrix_Validation.tiff",
  
  p_validation_cm,
  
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


ggsave(
  
  "STAS_8models_ConfusionMatrix_Validation.pdf",
  
  p_validation_cm,
  
  width =
    12,
  
  height =
    7,
  
  units =
    "in"
)


# ============================================================
# 19. 保存统计结果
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


saveRDS(
  
  cm_training,
  
  "STAS_8models_ConfusionMatrix_Training.rds"
)


saveRDS(
  
  cm_validation,
  
  "STAS_8models_ConfusionMatrix_Validation.rds"
)


# ============================================================
# 20. 完成
# ============================================================

cat(
  "\n\n============================================\n"
)

cat(
  "DONE\n"
)

cat(
  "============================================\n"
)

cat(
  "\nTraining figure:\n",
  "STAS_8models_ConfusionMatrix_Training.tiff\n"
)

cat(
  "\nValidation figure:\n",
  "STAS_8models_ConfusionMatrix_Validation.tiff\n"
)

cat(
  "\nCutoff =",
  cutoff,
  "\n"
)