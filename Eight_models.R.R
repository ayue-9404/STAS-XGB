# ============================================================
# STAS 8-model machine learning pipeline
# 10-fold cross-validation × 3 repeats
# Outcome: STAS
# ============================================================


# ============================================================
# 0. 清空环境（如果不想清空，可删除这一行）
# ============================================================

rm(list = ls())


# ============================================================
# 1. 加载R包
# ============================================================

library(caret)
library(pROC)
library(randomForest)
library(rpart)
library(e1071)
library(kernlab)
library(xgboost)
library(nnet)
library(adabag)
library(dplyr)


# ============================================================
# 2. 设置随机种子
# ============================================================

set.seed(123)


# ============================================================
# 3. 读取数据
# ============================================================

dat <- read.csv(
  "机器学习.csv",
  stringsAsFactors = FALSE
)


# ============================================================
# 4. 数据检查
# ============================================================

cat("===== 数据维度 =====\n")
print(dim(dat))

cat("\n===== 数据结构 =====\n")
str(dat)

cat("\n===== STAS分布 =====\n")
print(table(dat$STAS))


# ============================================================
# 5. 设置STAS为二分类factor
# ============================================================

dat$STAS <- factor(
  dat$STAS,
  levels = c(0, 1),
  labels = c("No", "Yes")
)

cat("\n===== STAS重新编码后 =====\n")
print(table(dat$STAS))


# ============================================================
# 6. 确定预测变量
# ============================================================

# 去掉ID和STAS
predictor_vars <- setdiff(
  names(dat),
  c("ID", "STAS")
)

cat("\n===== 预测变量 =====\n")
print(predictor_vars)


# ============================================================
# 7. 建立训练集 / 验证集
# ============================================================

# ------------------------------------------------------------
# 如果你已经有固定的 train / test 数据划分，
# 建议使用你原来的划分。
#
# 下面使用分层抽样，例如 70% training / 30% test。
# 如果你的原始研究已经确定了 train/test，请不要重新划分。
# ------------------------------------------------------------

set.seed(123)

train_index <- createDataPartition(
  dat$STAS,
  p = 0.70,
  list = FALSE
)

train <- dat[train_index, ]
test  <- dat[-train_index, ]


cat("\n===== Training set =====\n")
print(dim(train))
print(table(train$STAS))

cat("\n===== Validation/Test set =====\n")
print(dim(test))
print(table(test$STAS))


# ============================================================
# 8. 建立统一的交叉验证控制参数
# ============================================================

ctrl <- trainControl(
  method = "repeatedcv",
  number = 10,
  repeats = 3,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final",
  verboseIter = FALSE
)


# ============================================================
# 9. GLM
# ============================================================

set.seed(123)

GLM <- train(
  STAS ~ . - ID,
  data = train,
  method = "glm",
  family = binomial,
  metric = "ROC",
  trControl = ctrl
)

cat("\n================ GLM ================\n")
print(GLM)


# ============================================================
# 10. Decision Tree
# ============================================================

set.seed(123)

DT <- train(
  STAS ~ . - ID,
  data = train,
  method = "rpart",
  metric = "ROC",
  trControl = ctrl,
  tuneLength = 3
)

cat("\n================ DT ================\n")
print(DT)
print(DT$bestTune)


# ============================================================
# 11. Random Forest
# ============================================================

set.seed(123)

RF <- train(
  STAS ~ . - ID,
  data = train,
  method = "rf",
  metric = "ROC",
  trControl = ctrl,
  tuneGrid = expand.grid(
    mtry = c(2, 4, 7)
  ),
  ntree = 500,
  importance = TRUE
)

cat("\n================ RF ================\n")
print(RF)
print(RF$bestTune)


# ============================================================
# 12. SVM radial basis function
# ============================================================

set.seed(123)

# 你之前的sigma固定为：
# 0.385567
#
# C搜索：
# 0.25, 0.50, 1

SVM <- train(
  STAS ~ . - ID,
  data = train,
  method = "svmRadial",
  metric = "ROC",
  trControl = ctrl,
  tuneGrid = expand.grid(
    sigma = 0.385567,
    C = c(0.25, 0.50, 1.00)
  )
)

cat("\n================ SVM ================\n")
print(SVM)
print(SVM$bestTune)


# ============================================================
# 13. XGBoost
# ============================================================

set.seed(123)

XGB_grid <- expand.grid(
  nrounds = c(50, 100, 150),
  max_depth = c(1, 2, 3),
  eta = c(0.1, 0.3),
  gamma = c(0, 0.1),
  colsample_bytree = c(0.6, 0.8),
  min_child_weight = c(1, 3),
  subsample = c(0.75, 1.0)
)

XGB <- train(
  STAS ~ . - ID,
  data = train,
  method = "xgbTree",
  metric = "ROC",
  trControl = ctrl,
  tuneGrid = XGB_grid,
  verbose = FALSE
)

cat("\n================ XGB ================\n")
print(XGB)
print(XGB$bestTune)


# ============================================================
# 14. Neural Network
# ============================================================

set.seed(123)

NN_grid <- expand.grid(
  size = c(1, 3, 5, 7, 9),
  decay = c(
    0,
    0.0001,
    0.001,
    0.01,
    0.1
  )
)

NN <- train(
  STAS ~ . - ID,
  data = train,
  method = "nnet",
  metric = "ROC",
  trControl = ctrl,
  tuneGrid = NN_grid,
  trace = FALSE,
  maxit = 500
)

cat("\n================ NN ================\n")
print(NN)
print(NN$bestTune)


# ============================================================
# 15. KNN
# ============================================================

set.seed(123)

KNN <- train(
  STAS ~ . - ID,
  data = train,
  method = "knn",
  metric = "ROC",
  trControl = ctrl,
  tuneGrid = expand.grid(
    k = c(
      5, 7, 9, 11, 13,
      15, 17, 19, 21, 23
    )
  )
)

cat("\n================ KNN ================\n")
print(KNN)
print(KNN$bestTune)


# ============================================================
# 16. AdaBoost.M1
# ============================================================

set.seed(123)

ADA_grid <- expand.grid(
  mfinal = c(50, 100, 150),
  maxdepth = c(1, 2),
  coeflearn = "Breiman"
)

ADA <- train(
  STAS ~ . - ID,
  data = train,
  method = "AdaBoost.M1",
  metric = "ROC",
  trControl = ctrl,
  tuneGrid = ADA_grid
)

cat("\n================ ADA ================\n")
print(ADA)
print(ADA$bestTune)


# ============================================================
# 17. 汇总8个模型
# ============================================================

models <- list(
  GLM = GLM,
  DT  = DT,
  RF  = RF,
  SVM = SVM,
  XGB = XGB,
  NN  = NN,
  KNN = KNN,
  ADA = ADA
)


# ============================================================
# 18. 提取CV AUROC
# ============================================================

CV_AUROC <- data.frame(
  Model = names(models),
  CV_AUROC = NA_real_
)

for (i in seq_along(models)) {
  
  model <- models[[i]]
  
  best_row <- model$results
  
  # 找到最优参数对应的ROC
  if (!is.null(model$bestTune)) {
    
    for (j in names(model$bestTune)) {
      
      best_row <- best_row[
        best_row[[j]] == model$bestTune[[j]],
        ,
        drop = FALSE
      ]
    }
  }
  
  CV_AUROC$CV_AUROC[i] <- best_row$ROC[1]
}


# ============================================================
# 19. 输出最终8模型CV结果
# ============================================================

CV_AUROC <- CV_AUROC[
  order(-CV_AUROC$CV_AUROC),
]

cat("\n\n")
cat("====================================================\n")
cat("8-MODEL CV AUROC\n")
cat("====================================================\n")

print(CV_AUROC)


# ============================================================
# 20. 输出最优参数
# ============================================================

cat("\n\n")
cat("====================================================\n")
cat("OPTIMAL HYPERPARAMETERS\n")
cat("====================================================\n")

for (model_name in names(models)) {
  
  cat("\n----------------------------------------\n")
  cat(model_name, "\n")
  cat("----------------------------------------\n")
  
  if (!is.null(models[[model_name]]$bestTune)) {
    print(models[[model_name]]$bestTune)
  } else {
    cat("No tuning parameter\n")
  }
}


# ============================================================
# 21. 保存8个模型
# ============================================================

saveRDS(
  GLM,
  "STAS_GLM_final.rds"
)

saveRDS(
  DT,
  "STAS_DT_final.rds"
)

saveRDS(
  RF,
  "STAS_RF_final.rds"
)

saveRDS(
  SVM,
  "STAS_SVM_final.rds"
)

saveRDS(
  XGB,
  "STAS_XGB_final.rds"
)

saveRDS(
  NN,
  "STAS_NN_final.rds"
)

saveRDS(
  KNN,
  "STAS_KNN_final.rds"
)

saveRDS(
  ADA,
  "STAS_ADA_final.rds"
)


# ============================================================
# 22. 保存CV结果
# ============================================================

saveRDS(
  CV_AUROC,
  "STAS_8models_CV_AUROC.rds"
)

write.csv(
  CV_AUROC,
  "STAS_8models_CV_AUROC.csv",
  row.names = FALSE
)


# ============================================================
# 23. 保存整个分析环境
# ============================================================

save(
  train,
  test,
  ctrl,
  GLM,
  DT,
  RF,
  SVM,
  XGB,
  NN,
  KNN,
  ADA,
  CV_AUROC,
  file = "STAS_8models_complete_analysis.RData"
)


# ============================================================
# 24. 最终提示
# ============================================================

cat("\n\n")
cat("====================================================\n")
cat("STAS 8-MODEL ANALYSIS COMPLETED\n")
cat("====================================================\n")

cat("\nSaved files:\n")
cat("1. STAS_GLM_final.rds\n")
cat("2. STAS_DT_final.rds\n")
cat("3. STAS_RF_final.rds\n")
cat("4. STAS_SVM_final.rds\n")
cat("5. STAS_XGB_final.rds\n")
cat("6. STAS_NN_final.rds\n")
cat("7. STAS_KNN_final.rds\n")
cat("8. STAS_ADA_final.rds\n")
cat("9. STAS_8models_CV_AUROC.rds\n")
cat("10. STAS_8models_CV_AUROC.csv\n")
cat("11. STAS_8models_complete_analysis.RData\n")