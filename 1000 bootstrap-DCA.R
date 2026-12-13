# ============================================================
# STAS XGBoost + OOB prediction + DCA
# ============================================================

# ================================
# 0. 加载包
# ================================

library(readxl)
library(xgboost)
library(rmda)

set.seed(123)


# ================================
# 1. 读取训练集
# ================================

df <- read_excel("训练集.xlsx")

# 清洗列名
names(df) <- make.names(names(df))


# ================================
# 2. STAS最终变量
# ================================

features <- c(
  "CEA",
  "Progrp",
  "CAR",
  "Peak1",
  "Peak3",
  "Peak9"
)


# ================================
# 3. 检查变量
# ================================

required_vars <- c(
  "STAS",
  features
)

missing_vars <- setdiff(
  required_vars,
  names(df)
)

if(length(missing_vars) > 0){
  
  stop(
    paste0(
      "缺少以下变量：",
      paste(
        missing_vars,
        collapse = ", "
      )
    )
  )
}


# ================================
# 4. 转换为数值型
# ================================

df[, features] <- lapply(
  df[, features],
  function(x){
    as.numeric(
      as.character(x)
    )
  }
)

df$STAS <- as.numeric(
  as.character(df$STAS)
)


# ================================
# 5. 删除缺失
# ================================

df_model <- df[
  complete.cases(
    df[, required_vars]
  ),
  required_vars
]


# ================================
# 6. 构建 X / y
# ================================

X <- as.matrix(
  df_model[, features]
)

storage.mode(X) <- "numeric"

y <- df_model$STAS


# ================================
# 7. 检查STAS
# ================================

cat("STAS distribution:\n")

print(
  table(y)
)

cat(
  "\nTraining sample size:",
  length(y),
  "\n"
)


if(length(unique(y)) != 2){
  
  stop(
    "STAS必须同时包含0和1"
  )
}


# ============================================================
# 8. OOB Bootstrap预测概率
# ============================================================

set.seed(123)

n_boot <- 1000

pred_sum <- rep(
  0,
  nrow(X)
)

pred_count <- rep(
  0,
  nrow(X)
)


cat("\n")
cat("============================================\n")
cat("Generating OOB predictions\n")
cat("Bootstrap =", n_boot, "\n")
cat("============================================\n")


for(i in 1:n_boot){
  
  
  # ----------------------------------------------------------
  # Bootstrap sample
  # ----------------------------------------------------------
  
  idx <- sample(
    1:nrow(X),
    replace = TRUE
  )
  
  
  # ----------------------------------------------------------
  # OOB sample
  # ----------------------------------------------------------
  
  oob_idx <- setdiff(
    1:nrow(X),
    unique(idx)
  )
  
  
  # OOB太少则跳过
  if(length(oob_idx) < 10){
    next
  }
  
  
  # ----------------------------------------------------------
  # 构建XGBoost
  # ----------------------------------------------------------
  
  dtrain <- xgb.DMatrix(
    
    data = X[idx, , drop = FALSE],
    
    label = y[idx]
  )
  
  
  # ----------------------------------------------------------
  # XGBoost
  # ----------------------------------------------------------
  
  model <- xgb.train(
    
    params = list(
      
      objective = "binary:logistic",
      
      eval_metric = "auc",
      
      max_depth = 3,
      
      eta = 0.05,
      
      subsample = 0.8,
      
      colsample_bytree = 0.8
    ),
    
    data = dtrain,
    
    nrounds = 100,
    
    verbose = 0
  )
  
  
  # ----------------------------------------------------------
  # OOB预测
  # ----------------------------------------------------------
  
  pred <- predict(
    
    model,
    
    xgb.DMatrix(
      X[oob_idx, , drop = FALSE]
    )
  )
  
  
  # ----------------------------------------------------------
  # 累加预测概率
  # ----------------------------------------------------------
  
  pred_sum[oob_idx] <-
    pred_sum[oob_idx] +
    pred
  
  
  pred_count[oob_idx] <-
    pred_count[oob_idx] +
    1
  
  
  # ----------------------------------------------------------
  # 显示进度
  # ----------------------------------------------------------
  
  if(i %% 100 == 0){
    
    cat(
      "Completed:",
      i,
      "/",
      n_boot,
      "\n"
    )
  }
}


# ============================================================
# 9. 计算每个患者的平均OOB预测概率
# ============================================================

pred_oob <- rep(
  NA_real_,
  nrow(X)
)


valid <- pred_count > 0


pred_oob[valid] <-
  
  pred_sum[valid] /
  
  pred_count[valid]


cat("\n")
cat("============================================\n")
cat("OOB prediction completed\n")
cat("============================================\n")


cat(
  "Patients with OOB prediction:",
  sum(valid),
  "/",
  nrow(X),
  "\n"
)


cat(
  "Prediction coverage:",
  round(
    mean(valid) * 100,
    2
  ),
  "%\n\n"
)


# ============================================================
# 10. 构建DCA数据
# ============================================================

df_dca <- data.frame(
  
  STAS = y,
  
  pred = pred_oob
)


# 删除没有OOB预测的患者
df_dca <- na.omit(
  df_dca
)


# ============================================================
# 11. 检查预测概率
# ============================================================

cat("Prediction probability summary:\n")

print(
  summary(
    df_dca$pred
  )
)

cat("\n")


# ============================================================
# 12. rmda要求 outcome 为0/1
# ============================================================

df_dca$STAS <- as.numeric(
  df_dca$STAS
)


# ============================================================
# 13. DCA
# ============================================================

cat("============================================\n")
cat("Running Decision Curve Analysis\n")
cat("============================================\n")


dca_model <- decision_curve(
  
  STAS ~ pred,
  
  data = df_dca,
  
  family = binomial(
    link = "logit"
  ),
  
  thresholds = seq(
    0,
    1,
    by = 0.01
  ),
  
  confidence.intervals = 0.95,
  
  study.design = "cohort",
  
  population.prevalence = mean(
    df_dca$STAS
  )
)


# ============================================================
# 14. 绘制DCA
# ============================================================

plot_decision_curve(
  
  dca_model,
  
  curve.names = "XGBoost",
  
  xlab = "Threshold Probability",
  
  ylab = "Net Benefit",
  
  legend.position = "topright",
  
  standardize = FALSE,
  
  cost.benefit.axis = FALSE
)


# ============================================================
# 15. 保存DCA图
# ============================================================

tiff(
  
  "STAS_XGBoost_OOB_DCA.tiff",
  
  width = 7,
  
  height = 6,
  
  units = "in",
  
  res = 600
  
)

plot_decision_curve(
  
  dca_model,
  
  curve.names = "XGBoost",
  
  xlab = "Threshold Probability",
  
  ylab = "Net Benefit",
  
  legend.position = "topright",
  
  standardize = FALSE,
  
  cost.benefit.axis = FALSE
)

dev.off()


# ============================================================
# 16. 保存OOB预测概率
# ============================================================

oob_probability <- data.frame(
  
  STAS = y,
  
  OOB_Predicted_Probability = pred_oob,
  
  OOB_Number = pred_count
)


write.csv(
  
  oob_probability,
  
  "STAS_XGBoost_OOB_Predicted_Probability.csv",
  
  row.names = FALSE
)


# ============================================================
# 17. 保存DCA对象
# ============================================================

saveRDS(
  
  dca_model,
  
  "STAS_XGBoost_OOB_DCA.rds"
)


# ============================================================
# 18. 完成
# ============================================================

cat("\n")
cat("============================================\n")
cat("STAS OOB DCA completed!\n")
cat("============================================\n")

cat(
  "OOB prediction:",
  "STAS_XGBoost_OOB_Predicted_Probability.csv\n"
)

cat(
  "DCA figure:",
  "STAS_XGBoost_OOB_DCA.tiff\n"
)

cat(
  "DCA object:",
  "STAS_XGBoost_OOB_DCA.rds\n"
)