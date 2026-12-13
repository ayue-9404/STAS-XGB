# ============================================================
# STAS XGBoost
# 10-fold Stratified Cross-validation Internal Validation
# Final 7 predictors
#
# GDF15 + CEA + Progrp + CAR + Peak1 + Peak3 + Peak9
# ============================================================


# ============================================================
# 0. 加载包
# ============================================================

library(readxl)
library(xgboost)
library(pROC)
library(ggplot2)
library(rmda)

set.seed(123)


# ============================================================
# 1. 读取训练集
# ============================================================

df <- read_excel("训练集.xlsx")

# 清洗列名
names(df) <- make.names(names(df))

cat("当前数据列名：\n")
print(names(df))


# ============================================================
# 2. 最终7个预测变量
# ============================================================

features <- c(
  "GDF15",
  "CEA",
  "Progrp",
  "CAR",
  "Peak1",
  "Peak3",
  "Peak9"
)


# ============================================================
# 3. 检查变量是否存在
# ============================================================

required_vars <- c(
  "STAS",
  features
)

missing_vars <- setdiff(
  required_vars,
  names(df)
)

if (length(missing_vars) > 0) {
  
  stop(
    paste0(
      "以下变量在训练集.xlsx中不存在：\n",
      paste(
        missing_vars,
        collapse = ", "
      )
    )
  )
}


# ============================================================
# 4. 转换为数值
# ============================================================

df[, features] <- lapply(
  df[, features],
  function(x) {
    as.numeric(
      as.character(x)
    )
  }
)

df$STAS <- as.numeric(
  as.character(df$STAS)
)


# ============================================================
# 5. 只保留最终模型变量
# ============================================================

df_model <- df[
  ,
  required_vars
]


# ============================================================
# 6. 删除缺失值
# ============================================================

df_model <- df_model[
  complete.cases(df_model),
]


cat("\n")
cat("============================================\n")
cat("Data information\n")
cat("============================================\n")

cat(
  "Complete cases N =",
  nrow(df_model),
  "\n"
)

cat(
  "STAS = 0:",
  sum(df_model$STAS == 0),
  "\n"
)

cat(
  "STAS = 1:",
  sum(df_model$STAS == 1),
  "\n\n"
)


# ============================================================
# 7. 构建 X 和 y
# ============================================================

X <- as.matrix(
  df_model[, features]
)

storage.mode(X) <- "numeric"

y <- df_model$STAS


# ============================================================
# 8. 检查STAS
# ============================================================

if (!all(
  sort(unique(y)) == c(0, 1)
)) {
  
  stop(
    "STAS必须同时包含0和1。"
  )
}


# ============================================================
# 9. 10-fold分层交叉验证
# ============================================================

set.seed(123)

K <- 10

fold_id <- rep(
  NA_integer_,
  length(y)
)


# STAS=0和STAS=1分别分配到10折
for (class_value in c(0, 1)) {
  
  idx_class <- which(
    y == class_value
  )
  
  idx_class <- sample(
    idx_class
  )
  
  fold_class <- rep(
    1:K,
    length.out = length(idx_class)
  )
  
  fold_id[
    idx_class
  ] <- fold_class
}


# 检查每折病例数
cat("============================================\n")
cat("10-fold distribution\n")
cat("============================================\n")

print(
  table(
    Fold = fold_id,
    STAS = y
  )
)

cat("\n")


# ============================================================
# 10. OOF预测概率
# ============================================================

oof_pred <- rep(
  NA_real_,
  length(y)
)


# 每折AUC
fold_auc <- rep(
  NA_real_,
  K
)


# ============================================================
# 11. XGBoost参数
# ============================================================

# 这里先使用统一的XGBoost参数
# 如果你之前有真正的bestTune，
# 后面可以把这里替换成你的bestTune。

xgb_params <- list(
  
  objective = "binary:logistic",
  
  eval_metric = "auc",
  
  max_depth = 3,
  
  eta = 0.05,
  
  gamma = 0,
  
  min_child_weight = 1,
  
  subsample = 0.8,
  
  colsample_bytree = 0.8
)

nrounds_final <- 100


# ============================================================
# 12. 开始10-fold
# ============================================================

for (k in 1:K) {
  
  cat(
    "Running fold",
    k,
    "/",
    K,
    "...\n"
  )
  
  
  # ----------------------------------------------------------
  # 训练集
  # ----------------------------------------------------------
  
  train_idx <- which(
    fold_id != k
  )
  
  
  # ----------------------------------------------------------
  # 验证集
  # ----------------------------------------------------------
  
  valid_idx <- which(
    fold_id == k
  )
  
  
  # ----------------------------------------------------------
  # DMatrix
  # ----------------------------------------------------------
  
  dtrain <- xgb.DMatrix(
    
    data = X[
      train_idx,
      ,
      drop = FALSE
    ],
    
    label = y[
      train_idx
    ]
  )
  
  
  dvalid <- xgb.DMatrix(
    
    data = X[
      valid_idx,
      ,
      drop = FALSE
    ]
  )
  
  
  # ----------------------------------------------------------
  # XGBoost
  # ----------------------------------------------------------
  
  model_cv <- xgb.train(
    
    params = xgb_params,
    
    data = dtrain,
    
    nrounds = nrounds_final,
    
    verbose = 0
  )
  
  
  # ----------------------------------------------------------
  # 验证集预测概率
  # ----------------------------------------------------------
  
  pred_valid <- predict(
    
    model_cv,
    
    dvalid
  )
  
  
  # ----------------------------------------------------------
  # 保存OOF概率
  # ----------------------------------------------------------
  
  oof_pred[
    valid_idx
  ] <- pred_valid
  
  
  # ----------------------------------------------------------
  # 当前fold AUC
  # ----------------------------------------------------------
  
  roc_fold <- roc(
    
    y[
      valid_idx
    ],
    
    pred_valid,
    
    quiet = TRUE
  )
  
  
  fold_auc[k] <- as.numeric(
    auc(
      roc_fold
    )
  )
}


# ============================================================
# 13. 检查OOF预测
# ============================================================

cat("\n")
cat("============================================\n")
cat("OOF prediction completed\n")
cat("============================================\n")

cat(
  "OOF predictions:",
  sum(!is.na(oof_pred)),
  "/",
  length(oof_pred),
  "\n\n"
)


# ============================================================
# 14. 每折AUC
# ============================================================

fold_results <- data.frame(
  
  Fold = 1:K,
  
  AUC = fold_auc
)


cat("============================================\n")
cat("AUC of each fold\n")
cat("============================================\n")

print(
  fold_results
)

cat("\n")


cat(
  "Mean fold AUC =",
  round(
    mean(
      fold_auc,
      na.rm = TRUE
    ),
    3
  ),
  "\n"
)

cat(
  "SD fold AUC =",
  round(
    sd(
      fold_auc,
      na.rm = TRUE
    ),
    3
  ),
  "\n\n"
)


# ============================================================
# 15. 总体OOF ROC
# ============================================================

roc_oof <- roc(
  
  y,
  
  oof_pred,
  
  quiet = TRUE
)


# AUC
auc_oof <- as.numeric(
  auc(
    roc_oof
  )
)


# 95% CI
set.seed(123)

ci_oof <- ci.auc(
  
  roc_oof,
  
  method = "bootstrap",
  
  boot.n = 1000
)


# ============================================================
# 16. 输出总体OOF AUC
# ============================================================

cat("============================================\n")
cat("10-fold OOF performance\n")
cat("============================================\n")

cat(
  "OOF AUC =",
  round(
    auc_oof,
    3
  ),
  "\n"
)

cat(
  "95% CI =",
  round(
    ci_oof[1],
    3
  ),
  "-",
  round(
    ci_oof[3],
    3
  ),
  "\n\n"
)


# ============================================================
# 17. Brier score
# ============================================================

brier_oof <- mean(
  
  (
    y -
      oof_pred
  )^2
)


cat(
  "Brier score =",
  round(
    brier_oof,
    3
  ),
  "\n\n"
)


# ============================================================
# 18. 保存OOF预测概率
# ============================================================

oof_result <- data.frame(
  
  STAS = y,
  
  OOF_Predicted_Probability = oof_pred,
  
  Fold = fold_id
)


write.csv(
  
  oof_result,
  
  "STAS_XGBoost_10Fold_OOF_Prediction_7Variables.csv",
  
  row.names = FALSE
)


# ============================================================
# 19. ROC数据
# ============================================================

roc_plot_data <- data.frame(
  
  FPR = 1 -
    roc_oof$specificities,
  
  TPR = roc_oof$sensitivities
)


# ============================================================
# 20. ROC图
# ============================================================

p_roc <- ggplot(
  
  roc_plot_data,
  
  aes(
    x = FPR,
    y = TPR
  )
) +
  
  geom_line(
    color = "#D7191C",
    linewidth = 1.4
  ) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) +
  
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(
      0,
      1,
      0.1
    ),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(
      0,
      1,
      0.1
    ),
    expand = c(0, 0)
  ) +
  
  labs(
    title = "10-fold Cross-validation ROC",
    subtitle = "STAS XGBoost Internal Validation",
    x = "False Positive Rate",
    y = "True Positive Rate"
  ) +
  
  annotate(
    "text",
    x = 0.62,
    y = 0.18,
    label = paste0(
      "AUC = ",
      round(
        auc_oof,
        3
      ),
      "\n95% CI: ",
      round(
        ci_oof[1],
        3
      ),
      "–",
      round(
        ci_oof[3],
        3
      )
    ),
    size = 5
  ) +
  
  theme_classic(
    base_size = 14
  ) +
  
  theme(
    
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.8
    ),
    
    axis.line = element_blank(),
    
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      hjust = 0.5
    )
  )


print(p_roc)


# ============================================================
# 21. 保存ROC
# ============================================================

ggsave(
  
  "STAS_XGBoost_10Fold_Internal_ROC_7Variables.tiff",
  
  p_roc,
  
  width = 7,
  height = 6,
  units = "in",
  dpi = 600,
  compression = "lzw"
)


# ============================================================
# 22. Calibration data
# ============================================================

cal_data <- data.frame(
  
  STAS = y,
  
  pred = oof_pred
)


# ============================================================
# 23. 十分位分组
# ============================================================

rank_pred <- rank(
  
  cal_data$pred,
  
  ties.method = "first"
)


cal_data$group <- cut(
  
  rank_pred,
  
  breaks = quantile(
    rank_pred,
    probs = seq(
      0,
      1,
      0.1
    )
  ),
  
  include.lowest = TRUE,
  
  labels = FALSE
)


# ============================================================
# 24. 每组预测概率 / 实际概率
# ============================================================

calibration <- aggregate(
  
  cbind(
    pred,
    STAS
  ) ~ group,
  
  data = cal_data,
  
  FUN = mean
)


names(calibration) <- c(
  "Group",
  "Predicted",
  "Observed"
)


# ============================================================
# 25. Calibration intercept / slope
# ============================================================

eps <- 1e-6

pred_clip <- pmin(
  pmax(
    oof_pred,
    eps
  ),
  1 - eps
)

logit_pred <- qlogis(
  pred_clip
)


cal_intercept_model <- glm(
  
  y ~ offset(logit_pred),
  
  family = binomial()
)


cal_intercept <- coef(
  cal_intercept_model
)[1]


cal_slope_model <- glm(
  
  y ~ logit_pred,
  
  family = binomial()
)


cal_slope <- coef(
  cal_slope_model
)[2]


# ============================================================
# 26. 输出Calibration
# ============================================================

cat("============================================\n")
cat("Calibration\n")
cat("============================================\n")

cat(
  "Calibration intercept =",
  round(
    cal_intercept,
    3
  ),
  "\n"
)

cat(
  "Calibration slope =",
  round(
    cal_slope,
    3
  ),
  "\n"
)

cat(
  "Brier score =",
  round(
    brier_oof,
    3
  ),
  "\n\n"
)


# ============================================================
# 27. Calibration plot
# ============================================================

ideal <- data.frame(
  
  Predicted = c(
    0,
    1
  ),
  
  Observed = c(
    0,
    1
  )
)


p_cal <- ggplot() +
  
  geom_line(
    data = ideal,
    aes(
      x = Predicted,
      y = Observed
    ),
    color = "black",
    linewidth = 1
  ) +
  
  geom_line(
    data = calibration,
    aes(
      x = Predicted,
      y = Observed
    ),
    color = "#D7191C",
    linewidth = 1.3
  ) +
  
  geom_point(
    data = calibration,
    aes(
      x = Predicted,
      y = Observed
    ),
    color = "#D7191C",
    size = 3
  ) +
  
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(
      0,
      1,
      0.1
    ),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(
      0,
      1,
      0.1
    ),
    expand = c(0, 0
    )
  ) +
  
  labs(
    title = "Calibration Curve",
    subtitle = "STAS XGBoost 10-fold Internal Validation",
    x = "Predicted Probability",
    y = "Observed Probability"
  ) +
  
  annotate(
    "text",
    x = 0.70,
    y = 0.20,
    label = paste0(
      "Brier = ",
      round(
        brier_oof,
        3
      ),
      "\nSlope = ",
      round(
        cal_slope,
        3
      )
    ),
    size = 4.5
  ) +
  
  theme_classic(
    base_size = 14
  ) +
  
  theme(
    
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.8
    ),
    
    axis.line = element_blank(),
    
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      hjust = 0.5
    )
  )


print(p_cal)


# ============================================================
# 28. 保存Calibration
# ============================================================

ggsave(
  
  "STAS_XGBoost_10Fold_Internal_Calibration_7Variables.tiff",
  
  p_cal,
  
  width = 7,
  height = 6,
  units = "in",
  dpi = 600,
  compression = "lzw"
)


# ============================================================
# 29. DCA
# ============================================================

df_dca_cv <- data.frame(
  
  STAS = y,
  
  pred = oof_pred
)


dca_cv <- decision_curve(
  
  STAS ~ pred,
  
  data = df_dca_cv,
  
  family = binomial(
    link = "logit"
  ),
  
  thresholds = seq(
    0.01,
    0.80,
    by = 0.01
  ),
  
  confidence.intervals = 0.95,
  
  study.design = "cohort"
)


# ============================================================
# 30. DCA图
# ============================================================

plot_decision_curve(
  
  dca_cv,
  
  curve.names = "XGBoost",
  
  xlab = "Threshold Probability",
  
  ylab = "Net Benefit",
  
  legend.position = "topright",
  
  standardize = FALSE
)


# ============================================================
# 31. 保存DCA
# ============================================================

tiff(
  
  "STAS_XGBoost_10Fold_Internal_DCA_7Variables.tiff",
  
  width = 7,
  height = 6,
  units = "in",
  res = 600
)


plot_decision_curve(
  
  dca_cv,
  
  curve.names = "XGBoost",
  
  xlab = "Threshold Probability",
  
  ylab = "Net Benefit",
  
  legend.position = "topright",
  
  standardize = FALSE
)


dev.off()


# ============================================================
# 32. 汇总结果
# ============================================================

cv_summary <- data.frame(
  
  Mean_Fold_AUC = mean(
    fold_auc,
    na.rm = TRUE
  ),
  
  SD_Fold_AUC = sd(
    fold_auc,
    na.rm = TRUE
  ),
  
  OOF_AUC = auc_oof,
  
  OOF_AUC_CI_Lower = ci_oof[1],
  
  OOF_AUC_CI_Upper = ci_oof[3],
  
  Brier_Score = brier_oof,
  
  Calibration_Intercept = cal_intercept,
  
  Calibration_Slope = cal_slope
)


write.csv(
  
  cv_summary,
  
  "STAS_XGBoost_10Fold_Internal_Validation_7Variables.csv",
  
  row.names = FALSE
)


write.csv(
  
  fold_results,
  
  "STAS_XGBoost_10Fold_Fold_AUC_7Variables.csv",
  
  row.names = FALSE
)


# ============================================================
# 33. 最终输出
# ============================================================

cat("\n")
cat("================================================\n")
cat("STAS XGBoost 10-fold validation completed\n")
cat("================================================\n")

cat(
  "Predictors:\n",
  paste(
    features,
    collapse = " + "
  ),
  "\n\n"
)

cat(
  "Mean fold AUC = ",
  round(
    mean(
      fold_auc,
      na.rm = TRUE
    ),
    3
  ),
  "\n"
)

cat(
  "OOF AUC = ",
  round(
    auc_oof,
    3
  ),
  "\n"
)

cat(
  "95% CI = ",
  round(
    ci_oof[1],
    3
  ),
  " - ",
  round(
    ci_oof[3],
    3
  ),
  "\n"
)

cat(
  "Brier = ",
  round(
    brier_oof,
    3
  ),
  "\n"
)

cat(
  "Calibration slope = ",
  round(
    cal_slope,
    3
  ),
  "\n\n"
)

cat("所有结果已经保存。\n")