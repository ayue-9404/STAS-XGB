# ============================================================
# STAS 8 Models
# Training + Validation
# Sensitivity / Specificity / PPV / NPV / Accuracy / F1 / MCC
# FINAL VERSION
# ============================================================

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
# 2. 获取训练集预测类别
# ============================================================

train_class <- list()

for (m in model_order) {
  
  if (m %in% c(
    "GLM",
    "DT",
    "RF",
    "SVM",
    "XGB",
    "NN"
  )) {
    
    train_class[[m]] <- predict(
      get(m),
      newdata = train_scaled,
      type = "raw"
    )
    
  } else {
    
    train_class[[m]] <- predict(
      get(m),
      newdata = train,
      type = "raw"
    )
    
  }
  
}


# ============================================================
# 3. 获取验证集预测类别
# ============================================================

validation_class <- list()

for (m in model_order) {
  
  if (m %in% c(
    "GLM",
    "DT",
    "RF",
    "SVM",
    "XGB",
    "NN"
  )) {
    
    validation_class[[m]] <- predict(
      get(m),
      newdata = test_scaled,
      type = "raw"
    )
    
  } else {
    
    validation_class[[m]] <- predict(
      get(m),
      newdata = test,
      type = "raw"
    )
    
  }
  
}


# ============================================================
# 4. 指标计算函数
# ============================================================

calculate_metrics <- function(actual, predicted) {
  
  # ----------------------------------------
  # 强制 No / Yes 顺序
  # Yes = positive
  # ----------------------------------------
  
  actual <- factor(
    actual,
    levels = c("No", "Yes")
  )
  
  predicted <- factor(
    predicted,
    levels = c("No", "Yes")
  )
  
  
  # ----------------------------------------
  # 混淆矩阵
  # ----------------------------------------
  
  cm <- table(
    Actual = actual,
    Predicted = predicted
  )
  
  
  # ----------------------------------------
  # 提取 TP / TN / FP / FN
  # ----------------------------------------
  
  TN <- cm["No", "No"]
  FP <- cm["No", "Yes"]
  FN <- cm["Yes", "No"]
  TP <- cm["Yes", "Yes"]
  
  
  # ----------------------------------------
  # Sensitivity
  # ----------------------------------------
  
  Sensitivity <- ifelse(
    (TP + FN) == 0,
    NA,
    TP / (TP + FN)
  )
  
  
  # ----------------------------------------
  # Specificity
  # ----------------------------------------
  
  Specificity <- ifelse(
    (TN + FP) == 0,
    NA,
    TN / (TN + FP)
  )
  
  
  # ----------------------------------------
  # PPV
  # ----------------------------------------
  
  PPV <- ifelse(
    (TP + FP) == 0,
    NA,
    TP / (TP + FP)
  )
  
  
  # ----------------------------------------
  # NPV
  # ----------------------------------------
  
  NPV <- ifelse(
    (TN + FN) == 0,
    NA,
    TN / (TN + FN)
  )
  
  
  # ----------------------------------------
  # Accuracy
  # ----------------------------------------
  
  Accuracy <- (
    TP + TN
  ) / (
    TP + TN + FP + FN
  )
  
  
  # ----------------------------------------
  # F1-score
  # ----------------------------------------
  
  F1 <- ifelse(
    (2 * TP + FP + FN) == 0,
    NA,
    2 * TP / (
      2 * TP + FP + FN
    )
  )
  
  
  # ----------------------------------------
  # MCC
  # ----------------------------------------
  
  denominator <- sqrt(
    (TP + FP) *
      (TP + FN) *
      (TN + FP) *
      (TN + FN)
  )
  
  
  MCC <- ifelse(
    denominator == 0,
    NA,
    (
      TP * TN - FP * FN
    ) / denominator
  )
  
  
  # ----------------------------------------
  # 返回
  # ----------------------------------------
  
  data.frame(
    Sensitivity = Sensitivity,
    Specificity = Specificity,
    PPV = PPV,
    NPV = NPV,
    Accuracy = Accuracy,
    F1 = F1,
    MCC = MCC
  )
}


# ============================================================
# 5. 计算训练集指标
# ============================================================

train_metrics_list <- list()

for (m in model_order) {
  
  temp <- calculate_metrics(
    actual = train$STAS,
    predicted = train_class[[m]]
  )
  
  temp$Model <- m
  temp$Dataset <- "Training"
  
  train_metrics_list[[m]] <- temp
  
}


train_metrics <- bind_rows(
  train_metrics_list
)


# ============================================================
# 6. 计算验证集指标
# ============================================================

validation_metrics_list <- list()

for (m in model_order) {
  
  temp <- calculate_metrics(
    actual = test$STAS,
    predicted = validation_class[[m]]
  )
  
  temp$Model <- m
  temp$Dataset <- "Validation"
  
  validation_metrics_list[[m]] <- temp
  
}


validation_metrics <- bind_rows(
  validation_metrics_list
)


# ============================================================
# 7. 调整列顺序
# ============================================================

train_metrics <- train_metrics %>%
  select(
    Model,
    Dataset,
    Sensitivity,
    Specificity,
    PPV,
    NPV,
    Accuracy,
    F1,
    MCC
  )


validation_metrics <- validation_metrics %>%
  select(
    Model,
    Dataset,
    Sensitivity,
    Specificity,
    PPV,
    NPV,
    Accuracy,
    F1,
    MCC
  )


# ============================================================
# 8. 保留3位小数
# ============================================================

train_metrics_display <- train_metrics

train_metrics_display[
  ,
  3:9
] <- round(
  train_metrics_display[
    ,
    3:9
  ],
  3
)


validation_metrics_display <- validation_metrics

validation_metrics_display[
  ,
  3:9
] <- round(
  validation_metrics_display[
    ,
    3:9
  ],
  3
)


# ============================================================
# 9. 打印训练集结果
# ============================================================

cat("\n")
cat("============================================================\n")
cat("TRAINING COHORT\n")
cat("============================================================\n")

print(
  train_metrics_display,
  row.names = FALSE
)


# ============================================================
# 10. 打印验证集结果
# ============================================================

cat("\n")
cat("============================================================\n")
cat("VALIDATION COHORT\n")
cat("============================================================\n")

print(
  validation_metrics_display,
  row.names = FALSE
)


# ============================================================
# 11. 合并训练集 + 验证集
# ============================================================

all_metrics <- bind_rows(
  train_metrics,
  validation_metrics
)


all_metrics_display <- all_metrics

all_metrics_display[
  ,
  3:9
] <- round(
  all_metrics_display[
    ,
    3:9
  ],
  3
)


# ============================================================
# 12. 打印完整结果
# ============================================================

cat("\n")
cat("============================================================\n")
cat("ALL RESULTS\n")
cat("============================================================\n")

print(
  all_metrics_display,
  row.names = FALSE
)


# ============================================================
# 13. 保存训练集指标
# ============================================================

write.csv(
  train_metrics,
  "STAS_8models_ClassificationMetrics_Training.csv",
  row.names = FALSE
)


# ============================================================
# 14. 保存验证集指标
# ============================================================

write.csv(
  validation_metrics,
  "STAS_8models_ClassificationMetrics_Validation.csv",
  row.names = FALSE
)


# ============================================================
# 15. 保存全部指标
# ============================================================

write.csv(
  all_metrics,
  "STAS_8models_ClassificationMetrics_Training_Validation.csv",
  row.names = FALSE
)


# ============================================================
# 16. 生成适合论文的格式
# ============================================================

train_table <- train_metrics %>%
  mutate(
    Sensitivity = sprintf(
      "%.3f",
      Sensitivity
    ),
    Specificity = sprintf(
      "%.3f",
      Specificity
    ),
    PPV = sprintf(
      "%.3f",
      PPV
    ),
    NPV = sprintf(
      "%.3f",
      NPV
    ),
    Accuracy = sprintf(
      "%.3f",
      Accuracy
    ),
    F1 = sprintf(
      "%.3f",
      F1
    ),
    MCC = sprintf(
      "%.3f",
      MCC
    )
  )


validation_table <- validation_metrics %>%
  mutate(
    Sensitivity = sprintf(
      "%.3f",
      Sensitivity
    ),
    Specificity = sprintf(
      "%.3f",
      Specificity
    ),
    PPV = sprintf(
      "%.3f",
      PPV
    ),
    NPV = sprintf(
      "%.3f",
      NPV
    ),
    Accuracy = sprintf(
      "%.3f",
      Accuracy
    ),
    F1 = sprintf(
      "%.3f",
      F1
    ),
    MCC = sprintf(
      "%.3f",
      MCC
    )
  )


# ============================================================
# 17. 保存论文格式表格
# ============================================================

write.csv(
  train_table,
  "STAS_8models_Training_Table_FINAL.csv",
  row.names = FALSE
)

write.csv(
  validation_table,
  "STAS_8models_Validation_Table_FINAL.csv",
  row.names = FALSE
)


# ============================================================
# 18. 完成提示
# ============================================================

cat("\n")
cat("============================================================\n")
cat("ALL METRICS CALCULATED SUCCESSFULLY\n")
cat("============================================================\n")

cat("\nTraining:\n")
cat("STAS_8models_ClassificationMetrics_Training.csv\n")

cat("\nValidation:\n")
cat("STAS_8models_ClassificationMetrics_Validation.csv\n")

cat("\nCombined:\n")
cat("STAS_8models_ClassificationMetrics_Training_Validation.csv\n")

cat("\n============================================================\n")