# ============================================================
# STAS XGBoost
# Optimism-corrected Bootstrap ROC
# 1000 Bootstrap
#
# Predictors:
# GDF15 + CEA + Progrp + CAR + Peak1 + Peak3 + Peak9
# ============================================================


library(readxl)
library(xgboost)
library(pROC)


set.seed(123)



# ============================================================
# 1. 数据
# ============================================================


df <- read_excel(
  "训练集.xlsx"
)


names(df) <- make.names(
  names(df)
)


features <- c(
  "GDF15",
  "CEA",
  "Progrp",
  "CAR",
  "Peak1",
  "Peak3",
  "Peak9"
)



df[,features] <-
  lapply(
    df[,features],
    function(x)
      as.numeric(as.character(x))
  )



df$STAS <-
  as.numeric(
    as.character(df$STAS)
  )



df <-
  df[
    complete.cases(
      df[,c("STAS",features)]
    ),
  ]



X <-
  as.matrix(
    df[,features]
  )



storage.mode(X) <- "numeric"


y <- df$STAS



# ============================================================
# 2. 原始模型
# ============================================================


params <- list(
  
  objective =
    "binary:logistic",
  
  eval_metric =
    "auc",
  
  max_depth =
    3,
  
  eta =
    0.05,
  
  gamma =
    0,
  
  min_child_weight =
    1,
  
  subsample =
    0.8,
  
  colsample_bytree =
    0.8
)



nrounds <- 100



# ============================================================
# 3. Original model AUC
# ============================================================


dtrain <-
  xgb.DMatrix(
    data=X,
    label=y
  )



final_model <-
  xgb.train(
    params=params,
    data=dtrain,
    nrounds=nrounds,
    verbose=0
  )



original_probability <-
  predict(
    final_model,
    dtrain
  )



original_auc <-
  as.numeric(
    auc(
      roc(
        y,
        original_probability,
        quiet=TRUE
      )
    )
  )



cat(
  "Original training AUC:",
  round(original_auc,3),
  "\n"
)




# ============================================================
# 4. Bootstrap参数
# ============================================================


n_boot <- 1000



fpr_grid <-
  seq(
    0,
    1,
    length.out=101
  )



tpr_list <-
  vector(
    "list",
    n_boot
  )



auc_boot_test <-
  rep(
    NA,
    n_boot
  )


auc_boot_apparent <-
  rep(
    NA,
    n_boot
  )


optimism <-
  rep(
    NA,
    n_boot
  )



# ============================================================
# 5. Bootstrap循环
# ============================================================


for(i in 1:n_boot){
  
  
  cat(
    "Bootstrap:",
    i,
    "\n"
  )
  
  
  boot_id <-
    sample(
      1:nrow(X),
      nrow(X),
      replace=TRUE
    )
  
  
  X_boot <-
    X[
      boot_id,
      ,
      drop=FALSE
    ]
  
  
  y_boot <-
    y[
      boot_id
    ]
  
  
  # 防止单一类别
  
  if(
    length(unique(y_boot))<2
  ){
    next
  }
  
  
  
  dboot <-
    xgb.DMatrix(
      data=X_boot,
      label=y_boot
    )
  
  
  
  model_boot <-
    xgb.train(
      params=params,
      data=dboot,
      nrounds=nrounds,
      verbose=0
    )
  
  
  
  # ---------------------------------
  # bootstrap内部AUC
  # ---------------------------------
  
  pred_boot <-
    predict(
      model_boot,
      dboot
    )
  
  
  auc_app <-
    as.numeric(
      auc(
        roc(
          y_boot,
          pred_boot,
          quiet=TRUE
        )
      )
    )
  
  
  
  
  # ---------------------------------
  # 原始数据预测
  # ---------------------------------
  
  
  pred_test <-
    predict(
      model_boot,
      dtrain
    )
  
  
  auc_test <-
    as.numeric(
      auc(
        roc(
          y,
          pred_test,
          quiet=TRUE
        )
      )
    )
  
  
  
  auc_boot_apparent[i] <-
    auc_app
  
  
  auc_boot_test[i] <-
    auc_test
  
  
  optimism[i] <-
    auc_app - auc_test
  
  
  
  # ---------------------------------
  # ROC曲线
  # 使用原始数据预测
  # ---------------------------------
  
  
  roc_test <-
    roc(
      y,
      pred_test,
      quiet=TRUE
    )
  
  
  fpr <-
    1 -
    roc_test$specificities
  
  
  tpr <-
    roc_test$sensitivities
  
  
  keep <-
    !duplicated(fpr)
  
  
  fpr <- fpr[keep]
  tpr <- tpr[keep]
  
  
  ord <-
    order(fpr)
  
  
  fpr <- fpr[ord]
  tpr <- tpr[ord]
  
  
  fpr <-
    c(
      0,
      fpr,
      1
    )
  
  
  tpr <-
    c(
      0,
      tpr,
      1
    )
  
  
  keep <-
    !duplicated(fpr)
  
  
  tpr_list[[i]] <-
    approx(
      fpr[keep],
      tpr[keep],
      xout=fpr_grid,
      rule=2
    )$y
  
  
}
# ============================================================
# 第2部分
# STAS XGBoost
# Bootstrap corrected AUC + ROC + AUC density
#
# Bootstrap:
# 训练bootstrap样本
# ↓
# 预测original dataset
# ↓
# 计算AUC
#
# ============================================================


library(ggplot2)
library(pROC)
library(dplyr)



set.seed(123)



# ============================================================
# 1. Bootstrap循环
# ============================================================


for(i in 1:n_boot){
  
  
  cat(
    "Bootstrap:",
    i,
    "/",
    n_boot,
    "\n"
  )
  
  
  # ----------------------------------------------------------
  # Bootstrap抽样
  # ----------------------------------------------------------
  
  boot_index <- sample(
    1:nrow(X),
    size=nrow(X),
    replace=TRUE
  )
  
  
  X_boot <- X[
    boot_index,
    ,
    drop=FALSE
  ]
  
  
  y_boot <- y[
    boot_index
  ]
  
  
  # 避免单类别
  
  if(
    length(unique(y_boot)) < 2
  ){
    next
  }
  
  
  
  # ----------------------------------------------------------
  # Bootstrap训练
  # ----------------------------------------------------------
  
  
  d_boot <- xgb.DMatrix(
    data=X_boot,
    label=y_boot
  )
  
  
  model_boot <- xgb.train(
    
    params=xgb_params,
    
    data=d_boot,
    
    nrounds=nrounds_final,
    
    verbose=0
  )
  
  
  
  
  # ----------------------------------------------------------
  # 在原始数据预测
  # ----------------------------------------------------------
  
  
  pred_original <- predict(
    model_boot,
    d_original
  )
  
  
  
  # ----------------------------------------------------------
  # ROC
  # ----------------------------------------------------------
  
  
  roc_boot <- roc(
    
    response=y,
    
    predictor=pred_original,
    
    quiet=TRUE,
    
    direction="<"
    
  )
  
  
  
  auc_boot[i] <-
    
    as.numeric(
      
      auc(
        roc_boot
      )
      
    )
  
  
  
  # ----------------------------------------------------------
  # ROC插值
  # ----------------------------------------------------------
  
  
  fpr <- 
    1 -
    roc_boot$specificities
  
  
  tpr <-
    roc_boot$sensitivities
  
  
  
  keep <-
    !duplicated(
      fpr
    )
  
  
  fpr <-
    fpr[keep]
  
  
  tpr <-
    tpr[keep]
  
  
  
  ord <-
    order(
      fpr
    )
  
  
  fpr <-
    fpr[ord]
  
  
  tpr <-
    tpr[ord]
  
  
  
  fpr <-
    c(
      0,
      fpr,
      1
    )
  
  
  tpr <-
    c(
      0,
      tpr,
      1
    )
  
  
  
  keep <-
    !duplicated(
      fpr
    )
  
  
  fpr <-
    fpr[keep]
  
  
  tpr <-
    tpr[keep]
  
  
  
  tpr_interp <-
    
    approx(
      x=fpr,
      y=tpr,
      xout=fpr_grid,
      rule=2
    )$y
  
  
  
  tpr_list[[i]] <-
    tpr_interp
  
}



# ============================================================
# 2. 清理bootstrap结果
# ============================================================


auc_boot_clean <-
  
  auc_boot[
    !is.na(
      auc_boot
    )
  ]


tpr_matrix <-
  
  do.call(
    rbind,
    tpr_list[
      !sapply(
        tpr_list,
        is.null
      )
    ]
  )



# ============================================================
# 3. AUC统计
# ============================================================


bootstrap_mean_auc <-
  
  mean(
    auc_boot_clean
  )



bootstrap_ci_auc <-
  
  quantile(
    auc_boot_clean,
    probs=c(
      0.025,
      0.975
    )
  )



# 原始模型AUC

original_auc <-
  
  as.numeric(
    auc(
      final_roc
    )
  )



# ============================================================
# 4. optimism correction
#
# corrected AUC =
# original AUC - optimism
#
# ============================================================


optimism <-
  
  mean(
    auc_boot_clean -
      original_auc
  )



corrected_auc <-
  
  original_auc -
  optimism



cat(
  "\n====================================\n"
)

cat(
  "Original AUC:",
  round(
    original_auc,
    3
  ),
  "\n"
)

cat(
  "Bootstrap mean AUC:",
  round(
    bootstrap_mean_auc,
    3
  ),
  "\n"
)

cat(
  "Optimism:",
  round(
    optimism,
    3
  ),
  "\n"
)

cat(
  "Corrected AUC:",
  round(
    corrected_auc,
    3
  ),
  "\n"
)

cat(
  "95% CI:",
  round(
    bootstrap_ci_auc[1],
    3
  ),
  "-",
  round(
    bootstrap_ci_auc[2],
    3
  ),
  "\n"
)

cat(
  "====================================\n"
)



# ============================================================
# 5. 平均ROC
# ============================================================


mean_tpr <-
  
  colMeans(
    tpr_matrix,
    na.rm=TRUE
  )



roc_auc_mean <-
  
  sum(
    diff(fpr_grid) *
      (
        head(
          mean_tpr,
          -1
        )
        +
          tail(
            mean_tpr,
            -1
          )
      )/2
  )



roc_df <-
  
  data.frame(
    FPR=fpr_grid,
    Sensitivity=mean_tpr
  )



# ============================================================
# 6. 保存ROC数据
# ============================================================


write.csv(
  
  roc_df,
  
  "STAS_XGB_Bootstrap_mean_ROC.csv",
  
  row.names=FALSE
)


write.csv(
  
  data.frame(
    Bootstrap_AUC=
      auc_boot_clean
  ),
  
  "STAS_XGB_Bootstrap_AUC_distribution.csv",
  
  row.names=FALSE
)



write.csv(
  
  data.frame(
    
    Original_AUC=
      original_auc,
    
    Bootstrap_mean_AUC=
      bootstrap_mean_auc,
    
    Optimism=
      optimism,
    
    Corrected_AUC=
      corrected_auc,
    
    CI_lower=
      bootstrap_ci_auc[1],
    
    CI_upper=
      bootstrap_ci_auc[2]
    
  ),
  
  "STAS_XGB_Bootstrap_corrected_AUC.csv",
  
  row.names=FALSE
)



# ============================================================
# 7. Bootstrap AUC density plot
# ============================================================


density_df <-
  
  data.frame(
    AUC=
      auc_boot_clean
  )



p_density <-
  
  ggplot(
    density_df,
    aes(
      x=AUC
    )
  )+
  
  
  geom_density(
    linewidth=1.2
  )+
  
  
  geom_vline(
    xintercept=
      corrected_auc,
    linetype="dashed",
    linewidth=1
  )+
  
  
  annotate(
    "text",
    x=corrected_auc,
    y=
      max(
        density(
          auc_boot_clean
        )$y
      )*0.85,
    label=
      paste0(
        "Corrected AUC = ",
        round(
          corrected_auc,
          3
        )
      ),
    hjust=-0.05,
    size=5
  )+
  
  
  annotate(
    "text",
    x=mean(
      bootstrap_ci_auc
    ),
    y=
      max(
        density(
          auc_boot_clean
        )$y
      )*0.65,
    label=
      paste0(
        "95% CI: ",
        round(
          bootstrap_ci_auc[1],
          3
        ),
        "–",
        round(
          bootstrap_ci_auc[2],
          3
        )
      ),
    size=4.5
  )+
  
  
  labs(
    title=
      "Bootstrap AUC distribution",
    x=
      "AUROC",
    y=
      "Density"
  )+
  
  
  theme_classic(
    base_size=14
  )+
  
  
  theme(
    plot.title=
      element_text(
        hjust=0.5,
        face="bold"
      ),
    
    panel.border=
      element_rect(
        color="black",
        fill=NA,
        linewidth=0.8
      ),
    
    axis.line=
      element_blank()
  )



print(
  p_density
)



# ============================================================
# 保存density
# ============================================================


ggsave(
  "STAS_XGB_Bootstrap_AUC_density.tiff",
  p_density,
  width=7,
  height=6,
  dpi=600,
  compression="lzw"
)


ggsave(
  "STAS_XGB_Bootstrap_AUC_density.pdf",
  p_density,
  width=7,
  height=6
)



# ============================================================
# 8. ROC plot
# ============================================================


p_roc <-
  
  ggplot(
    roc_df,
    aes(
      x=FPR,
      y=Sensitivity
    )
  )+
  
  
  geom_line(
    linewidth=1.5
  )+
  
  
  geom_abline(
    slope=1,
    intercept=0,
    linetype="dashed",
    linewidth=0.8
  )+
  
  
  annotate(
    "text",
    x=0.55,
    y=0.15,
    label=
      paste0(
        "Corrected AUC = ",
        round(
          corrected_auc,
          3
        ),
        "\n95% CI ",
        round(
          bootstrap_ci_auc[1],
          3
        ),
        "–",
        round(
          bootstrap_ci_auc[2],
          3
        )
      ),
    size=5
  )+
  
  
  scale_x_continuous(
    limits=c(0,1),
    breaks=seq(0,1,0.2)
  )+
  
  
  scale_y_continuous(
    limits=c(0,1),
    breaks=seq(0,1,0.2)
  )+
  
  
  coord_equal()+
  
  
  labs(
    title=
      "1000-times Bootstrap ROC curve",
    x=
      "1 - Specificity",
    y=
      "Sensitivity"
  )+
  
  
  theme_classic(
    base_size=14
  )+
  
  
  theme(
    
    plot.title=
      element_text(
        hjust=0.5,
        face="bold"
      ),
    
    panel.border=
      element_rect(
        color="black",
        fill=NA,
        linewidth=0.8
      ),
    
    axis.line=
      element_blank()
  )



print(
  p_roc
)



# ============================================================
# 保存ROC
# ============================================================


ggsave(
  "STAS_XGB_Bootstrap_ROC.tiff",
  p_roc,
  width=7,
  height=7,
  dpi=600,
  compression="lzw"
)


ggsave(
  "STAS_XGB_Bootstrap_ROC.pdf",
  p_roc,
  width=7,
  height=7
)



cat(
  "\nBootstrap corrected analysis completed\n"
)