# ============================================================
# STAS XGBoost
# 1000-times Bootstrap Optimism Correction
#
# Final 7 predictors:
# GDF15 + CEA + Progrp + CAR + Peak1 + Peak3 + Peak9
# ============================================================


# ============================================================
# 0. 加载包
# ============================================================

library(readxl)
library(xgboost)
library(pROC)
library(ggplot2)

set.seed(123)


# ============================================================
# 1. 读取训练集
# ============================================================

df <- read_excel("训练集.xlsx")

names(df) <- make.names(names(df))


# ============================================================
# 2. 最终7个变量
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
# 3. 检查变量
# ============================================================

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


# ============================================================
# 4. 转换数据类型
# ============================================================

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


# ============================================================
# 5. 完整病例
# ============================================================

df_model <- df[
  ,
  required_vars
]

df_model <- df_model[
  complete.cases(df_model),
]


# ============================================================
# 6. X / y
# ============================================================

X <- as.matrix(
  df_model[, features]
)

storage.mode(X) <- "numeric"

y <- df_model$STAS


# ============================================================
# 7. 检查STAS
# ============================================================

cat("============================================\n")
cat("Data information\n")
cat("============================================\n")

cat(
  "N =",
  length(y),
  "\n"
)

cat(
  "STAS negative =",
  sum(y == 0),
  "\n"
)

cat(
  "STAS positive =",
  sum(y == 1),
  "\n\n"
)


if(length(unique(y)) != 2){
  stop("STAS必须同时包含0和1。")
}


# ============================================================
# 8. XGBoost参数
# ============================================================

# 这里必须和你的最终模型保持一致。
#
# 如果你的真正bestTune不是下面这些参数，
# 请把这里替换成你的bestTune。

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
# 9. 先计算原始Training AUC
# ============================================================

dtrain_all <- xgb.DMatrix(
  data = X,
  label = y
)


model_original <- xgb.train(
  
  params = xgb_params,
  
  data = dtrain_all,
  
  nrounds = nrounds_final,
  
  verbose = 0
)


pred_original <- predict(
  
  model_original,
  
  dtrain_all
)


roc_original <- roc(
  
  y,
  
  pred_original,
  
  quiet = TRUE
)


auc_original <- as.numeric(
  auc(
    roc_original
  )
)


cat("============================================\n")
cat("Original Training AUC\n")
cat("============================================\n")

cat(
  "Training AUC =",
  round(
    auc_original,
    3
  ),
  "\n\n"
)


# ============================================================
# 10. Bootstrap设置
# ============================================================

n_boot <- 1000

bootstrap_apparent <- rep(
  NA_real_,
  n_boot
)

bootstrap_test <- rep(
  NA_real_,
  n_boot
)

bootstrap_optimism <- rep(
  NA_real_,
  n_boot
)


# ============================================================
# 11. 1000次Bootstrap
# ============================================================

set.seed(123)

for(i in 1:n_boot){
  
  
  if(i %% 50 == 0){
    
    cat(
      "Bootstrap",
      i,
      "/",
      n_boot,
      "\n"
    )
  }
  
  
  # ----------------------------------------------------------
  # Bootstrap抽样
  # ----------------------------------------------------------
  
  boot_idx <- sample(
    1:nrow(X),
    size = nrow(X),
    replace = TRUE
  )
  
  
  # ----------------------------------------------------------
  # Bootstrap数据
  # ----------------------------------------------------------
  
  X_boot <- X[
    boot_idx,
    ,
    drop = FALSE
  ]
  
  y_boot <- y[
    boot_idx
  ]
  
  
  # ----------------------------------------------------------
  # 检查Bootstrap是否同时包含0和1
  # ----------------------------------------------------------
  
  if(length(unique(y_boot)) < 2){
    next
  }
  
  
  # ----------------------------------------------------------
  # Bootstrap模型
  # ----------------------------------------------------------
  
  dtrain_boot <- xgb.DMatrix(
    
    data = X_boot,
    
    label = y_boot
  )
  
  
  model_boot <- xgb.train(
    
    params = xgb_params,
    
    data = dtrain_boot,
    
    nrounds = nrounds_final,
    
    verbose = 0
  )
  
  
  # ----------------------------------------------------------
  # ① Bootstrap apparent performance
  # ----------------------------------------------------------
  
  pred_boot <- predict(
    
    model_boot,
    
    dtrain_boot
  )
  
  
  roc_boot <- roc(
    
    y_boot,
    
    pred_boot,
    
    quiet = TRUE
  )
  
  
  auc_boot_apparent <- as.numeric(
    auc(
      roc_boot
    )
  )
  
  
  # ----------------------------------------------------------
  # ② 在原始训练集测试
  # ----------------------------------------------------------
  
  pred_test <- predict(
    
    model_boot,
    
    xgb.DMatrix(
      X,
      label = y
    )
  )
  
  
  roc_test <- roc(
    
    y,
    
    pred_test,
    
    quiet = TRUE
  )
  
  
  auc_boot_test <- as.numeric(
    auc(
      roc_test
    )
  )
  
  
  # ----------------------------------------------------------
  # ③ Optimism
  # ----------------------------------------------------------
  
  optimism <- (
    auc_boot_apparent -
      auc_boot_test
  )
  
  
  # ----------------------------------------------------------
  # 保存
  # ----------------------------------------------------------
  
  bootstrap_apparent[i] <-
    auc_boot_apparent
  
  bootstrap_test[i] <-
    auc_boot_test
  
  bootstrap_optimism[i] <-
    optimism
}


# ============================================================
# 12. 删除NA
# ============================================================

valid_boot <- complete.cases(
  
  bootstrap_apparent,
  
  bootstrap_test,
  
  bootstrap_optimism
)


bootstrap_apparent_clean <-
  bootstrap_apparent[
    valid_boot
  ]

bootstrap_test_clean <-
  bootstrap_test[
    valid_boot
  ]

bootstrap_optimism_clean <-
  bootstrap_optimism[
    valid_boot
  ]


# ============================================================
# 13. 平均Optimism
# ============================================================

mean_optimism <- mean(
  
  bootstrap_optimism_clean,
  
  na.rm = TRUE
)


# ============================================================
# 14. Optimism-corrected AUC
# ============================================================

auc_corrected <- (
  auc_original -
    mean_optimism
)


# ============================================================
# 15. Bootstrap corrected AUC CI
# ============================================================

# 每次Bootstrap对应的校正AUC

corrected_bootstrap_auc <-
  bootstrap_apparent_clean -
  bootstrap_optimism_clean


ci_corrected <- quantile(
  
  corrected_bootstrap_auc,
  
  probs = c(
    0.025,
    0.975
  ),
  
  na.rm = TRUE
)


# ============================================================
# 16. 输出结果
# ============================================================

cat("\n")
cat("============================================\n")
cat("1000-times Bootstrap Results\n")
cat("============================================\n")

cat(
  "Original Training AUC =",
  round(
    auc_original,
    3
  ),
  "\n"
)

cat(
  "Mean Bootstrap Optimism =",
  round(
    mean_optimism,
    3
  ),
  "\n"
)

cat(
  "Optimism-corrected AUC =",
  round(
    auc_corrected,
    3
  ),
  "\n"
)

cat(
  "95% CI =",
  round(
    ci_corrected[1],
    3
  ),
  "-",
  round(
    ci_corrected[2],
    3
  ),
  "\n\n"
)


# ============================================================
# 17. Bootstrap结果数据框
# ============================================================

bootstrap_results <- data.frame(
  
  Bootstrap = 1:length(
    bootstrap_apparent_clean
  ),
  
  Apparent_AUC =
    bootstrap_apparent_clean,
  
  Test_AUC =
    bootstrap_test_clean,
  
  Optimism =
    bootstrap_optimism_clean,
  
  Corrected_AUC =
    corrected_bootstrap_auc
)


# ============================================================
# 18. 保存Bootstrap结果
# ============================================================

write.csv(
  
  bootstrap_results,
  
  "STAS_XGBoost_1000_Bootstrap_Optimism.csv",
  
  row.names = FALSE
)


# ============================================================
# 19. Bootstrap corrected AUC density plot
# SCI style
# ============================================================


library(ggplot2)


# ------------------------------------------------------------
# density dataframe
# ------------------------------------------------------------

density_df <- data.frame(
  Corrected_AUC =
    corrected_bootstrap_auc
)



# ------------------------------------------------------------
# calculate density range
# ------------------------------------------------------------

dens <- density(
  density_df$Corrected_AUC,
  na.rm = TRUE
)


y_max <- max(
  dens$y
)



# ------------------------------------------------------------
# AUC label
# ------------------------------------------------------------

auc_label <-
  paste0(
    "Optimism-corrected AUC = ",
    round(
      auc_corrected,
      3
    ),
    "\n95% CI: ",
    round(
      ci_corrected[1],
      3
    ),
    "–",
    round(
      ci_corrected[2],
      3
    )
  )



# ------------------------------------------------------------
# x axis range
# ------------------------------------------------------------

x_min <-
  floor(
    min(
      density_df$Corrected_AUC,
      na.rm = TRUE
    )*20
  )/20


x_max <-
  ceiling(
    max(
      density_df$Corrected_AUC,
      na.rm = TRUE
    )*20
  )/20



# ============================================================
# plot
# ============================================================


p_boot_density <-
  
  ggplot(
    density_df,
    aes(
      x =
        Corrected_AUC
    )
  )+
  
  
  geom_density(
    fill =
      "#377EB8",
    alpha =
      0.45,
    linewidth =
      1.2
  )+
  
  
  # corrected AUC
  
  geom_vline(
    xintercept =
      auc_corrected,
    color =
      "#D7191C",
    linewidth =
      1.3,
    linetype =
      "dashed"
  )+
  
  
  # CI lower
  
  geom_vline(
    xintercept =
      ci_corrected[1],
    color =
      "black",
    linewidth =
      0.8,
    linetype =
      "dotted"
  )+
  
  
  # CI upper
  
  geom_vline(
    xintercept =
      ci_corrected[2],
    color =
      "black",
    linewidth =
      0.8,
    linetype =
      "dotted"
  )+
  
  
  
  # text annotation
  
  annotate(
    "label",
    x =
      auc_corrected,
    y =
      y_max*0.85,
    label =
      auc_label,
    size =
      4,
    label.size =
      0.3,
    fill =
      "white"
  )+
  
  
  
  scale_x_continuous(
    limits =
      c(
        x_min,
        x_max
      ),
    breaks =
      seq(
        x_min,
        x_max,
        0.05
      ),
    expand =
      c(
        0,
        0
      )
  )+
  
  
  
  labs(
    title =
      "1000-times Bootstrap AUC Distribution",
    subtitle =
      "Optimism-corrected performance of STAS XGBoost model",
    x =
      "Optimism-corrected AUC",
    y =
      "Density"
  )+
  
  
  
  theme_classic(
    base_size =
      14
  )+
  
  
  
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
    
    
    plot.subtitle =
      element_text(
        hjust =
          0.5,
        size =
          12
      ),
    
    
    axis.title =
      element_text(
        face =
          "bold"
      ),
    
    
    axis.text =
      element_text(
        color =
          "black"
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
      element_blank()
    
  )



print(
  p_boot_density
)



# ============================================================
# 保存
# ============================================================


ggsave(
  "STAS_XGBoost_Bootstrap_Corrected_AUC_density.tiff",
  p_boot_density,
  width =
    7,
  height =
    6,
  units =
    "in",
  dpi =
    600,
  compression =
    "lzw"
)



ggsave(
  "STAS_XGBoost_Bootstrap_Corrected_AUC_density.pdf",
  p_boot_density,
  width =
    7,
  height =
    6,
  units =
    "in"
)



# ============================================================
# 保存density数据
# ============================================================

write.csv(
  density_df,
  "STAS_XGBoost_Bootstrap_Corrected_AUC_density_data.csv",
  row.names =
    FALSE
)



cat(
  "\n============================================\n"
)

cat(
  "Bootstrap corrected AUC density completed\n"
)

cat(
  "AUC = ",
  round(
    auc_corrected,
    3
  ),
  "\n"
)

cat(
  "95% CI = ",
  round(
    ci_corrected[1],
    3
  ),
  "-",
  round(
    ci_corrected[2],
    3
  ),
  "\n"
)

cat(
  "============================================\n"
)