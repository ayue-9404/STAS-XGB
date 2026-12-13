# ============================================================
# STAS 8-model calibration curves
# Training + Internal Validation
#
# 使用已有对象：
# train_data
# valid_data
# training_prob
# validation_prob
#
# 不重新训练
# 不重新随机划分
# ============================================================


# ============================================================
# 0. 加载R包
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)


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
# 2. 模型颜色
# ============================================================

cal_colors <- c(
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
# 3. 检查对象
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
      "\n当前环境缺少：\n",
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
# 4. Outcome转换函数
# ============================================================

convert_outcome <- function(x) {
  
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

y_train <- convert_outcome(
  train_data$STAS
)


y_valid <- convert_outcome(
  valid_data$STAS
)


# ============================================================
# 6. 检查结局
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
  "Validation STAS\n"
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
# 7. 检查概率列
# ============================================================

if (
  !all(
    model_order %in%
    names(training_prob)
  )
) {
  
  stop(
    "training_prob缺少部分模型。"
  )
}


if (
  !all(
    model_order %in%
    names(validation_prob)
  )
) {
  
  stop(
    "validation_prob缺少部分模型。"
  )
}


# ============================================================
# 8. 校准数据计算函数
#
# 使用10个等频分组
#
# 每组：
# Mean predicted probability
# Observed probability
# ============================================================

make_calibration_data <- function(
    y,
    prob,
    model_name,
    dataset_name,
    groups = 10
) {
  
  
  keep <- complete.cases(
    y,
    prob
  )
  
  
  y <- y[keep]
  prob <- prob[keep]
  
  
  # ----------------------------------------------------------
  # 限制概率范围
  # ----------------------------------------------------------
  
  prob[
    prob < 0
  ] <- 0
  
  
  prob[
    prob > 1
  ] <- 1
  
  
  # ----------------------------------------------------------
  # 创建分组
  # ----------------------------------------------------------
  
  quantile_breaks <-
    unique(
      quantile(
        prob,
        probs =
          seq(
            0,
            1,
            length.out =
              groups + 1
          ),
        na.rm =
          TRUE
      )
    )
  
  
  # 如果重复值太多
  if (
    length(quantile_breaks) < 3
  ) {
    
    # 使用固定概率区间
    
    quantile_breaks <-
      seq(
        0,
        1,
        length.out =
          groups + 1
      )
  }
  
  
  group_id <-
    cut(
      prob,
      breaks =
        quantile_breaks,
      include.lowest =
        TRUE,
      labels =
        FALSE
    )
  
  
  temp <-
    data.frame(
      y =
        y,
      prob =
        prob,
      group =
        group_id
    )
  
  
  # ----------------------------------------------------------
  # 每组计算
  # ----------------------------------------------------------
  
  cal_df <-
    temp %>%
    group_by(
      group
    ) %>%
    summarise(
      Predicted =
        mean(
          prob,
          na.rm =
            TRUE
        ),
      Observed =
        mean(
          y,
          na.rm =
            TRUE
        ),
      N =
        n(),
      .groups =
        "drop"
    ) %>%
    mutate(
      Model =
        model_name,
      Dataset =
        dataset_name
    )
  
  
  return(
    cal_df
  )
}


# ============================================================
# 9. Training calibration
# 5 groups
# ============================================================

cal_train_list <- list()


for (m in model_order) {
  
  cat(
    "Training calibration:",
    m,
    "\n"
  )
  
  
  cal_train_list[[m]] <-
    make_calibration_data(
      y =
        y_train,
      
      prob =
        training_prob[[m]],
      
      model_name =
        m,
      
      dataset_name =
        "Training",
      
      groups =
        5
    )
}


cal_train <-
  bind_rows(
    cal_train_list
  )

# ============================================================
# 10. Validation calibration
# 5 groups
# ============================================================

cal_valid_list <- list()


for (m in model_order) {
  
  cat(
    "Validation calibration:",
    m,
    "\n"
  )
  
  
  cal_valid_list[[m]] <-
    make_calibration_data(
      
      y =
        y_valid,
      
      prob =
        validation_prob[[m]],
      
      model_name =
        m,
      
      dataset_name =
        "Internal validation",
      
      groups =
        5
    )
}


cal_validation <-
  bind_rows(
    cal_valid_list
  )

# ============================================================
# 11. 合并
# ============================================================

cal_all <-
  bind_rows(
    cal_train,
    cal_validation
  )


# ============================================================
# 12. 检查校准数据
# ============================================================

cat(
  "\n====================================\n"
)

cat(
  "Calibration data\n"
)

cat(
  "====================================\n"
)

print(
  head(
    cal_all
  )
)


# ============================================================
# 13. Calibration intercept + slope
#
# Logistic calibration model:
#
# logit(observed) =
# intercept + slope * logit(predicted)
# ============================================================

calculate_calibration_statistics <- function(
    y,
    prob,
    model_name,
    dataset_name
) {
  
  
  keep <- complete.cases(
    y,
    prob
  )
  
  
  y <- y[keep]
  prob <- prob[keep]
  
  
  # 防止logit出现Inf
  
  prob_clip <-
    pmin(
      pmax(
        prob,
        0.000001
      ),
      0.999999
    )
  
  
  logit_prob <-
    qlogis(
      prob_clip
    )
  
  
  # ----------------------------------------------------------
  # Calibration slope
  # ----------------------------------------------------------
  
  slope_model <-
    glm(
      y ~ logit_prob,
      family =
        binomial
    )
  
  
  slope <-
    coef(
      slope_model
    )[2]
  
  
  # ----------------------------------------------------------
  # Calibration intercept
  # ----------------------------------------------------------
  
  intercept_model <-
    glm(
      y ~ offset(logit_prob),
      family =
        binomial
    )
  
  
  intercept <-
    coef(
      intercept_model
    )[1]
  
  
  # ----------------------------------------------------------
  # Brier score
  # ----------------------------------------------------------
  
  brier <-
    mean(
      (
        y -
          prob
      )^2
    )
  
  
  data.frame(
    Dataset =
      dataset_name,
    Model =
      model_name,
    Calibration_intercept =
      intercept,
    Calibration_slope =
      slope,
    Brier =
      brier
  )
}


# ============================================================
# 14. Training statistics
# ============================================================

stat_train_list <- list()


for (
  m in model_order
) {
  
  stat_train_list[[m]] <-
    calculate_calibration_statistics(
      y =
        y_train,
      prob =
        training_prob[[m]],
      model_name =
        m,
      dataset_name =
        "Training"
    )
}


calibration_statistics_training <-
  bind_rows(
    stat_train_list
  )


# ============================================================
# 15. Validation statistics
# ============================================================

stat_valid_list <- list()


for (
  m in model_order
) {
  
  stat_valid_list[[m]] <-
    calculate_calibration_statistics(
      y =
        y_valid,
      prob =
        validation_prob[[m]],
      model_name =
        m,
      dataset_name =
        "Internal validation"
    )
}


calibration_statistics_validation <-
  bind_rows(
    stat_valid_list
  )


# ============================================================
# 16. 合并statistics
# ============================================================

calibration_statistics <-
  bind_rows(
    calibration_statistics_training,
    calibration_statistics_validation
  )


# ============================================================
# 17. 输出统计结果
# ============================================================

cat(
  "\n============================================\n"
)

cat(
  "Calibration statistics\n"
)

cat(
  "============================================\n"
)

print(
  calibration_statistics
)


# ============================================================
# 18. Calibration plot function
# Same style as External
# ============================================================


plot_calibration <- function(
    cal_df,
    title_text
) {
  
  
  cal_df$Model <-
    factor(
      cal_df$Model,
      levels =
        model_order
    )
  
  
  p <-
    ggplot(
      cal_df,
      aes(
        x =
          Predicted,
        y =
          Observed,
        color =
          Model,
        group =
          Model
      )
    ) +
    
    
    # ideal calibration
    
    geom_abline(
      slope =
        1,
      intercept =
        0,
      color =
        "black",
      linetype =
        "dashed",
      linewidth =
        0.90
    ) +
    
    
    # other models
    
    geom_line(
      data =
        cal_df %>%
        filter(
          as.character(Model) != "XGB"
        ),
      linewidth =
        1.05
    ) +
    
    
    # XGB
    
    geom_line(
      data =
        cal_df %>%
        filter(
          as.character(Model) == "XGB"
        ),
      linewidth =
        2.20
    ) +
    
    
    # other points
    
    geom_point(
      data =
        cal_df %>%
        filter(
          as.character(Model) != "XGB"
        ),
      size =
        2.5
    ) +
    
    
    # XGB points
    
    geom_point(
      data =
        cal_df %>%
        filter(
          as.character(Model) == "XGB"
        ),
      size =
        3.3
    ) +
    
    
    scale_color_manual(
      values =
        cal_colors,
      breaks =
        model_order,
      drop =
        FALSE
    ) +
    
    
    scale_x_continuous(
      limits =
        c(
          0,
          1
        ),
      breaks =
        seq(
          0,
          1,
          0.2
        ),
      expand =
        c(
          0,
          0
        )
    ) +
    
    
    scale_y_continuous(
      limits =
        c(
          0,
          1
        ),
      breaks =
        seq(
          0,
          1,
          0.2
        ),
      expand =
        c(
          0,
          0
        )
    ) +
    
    
    labs(
      title =
        title_text,
      x =
        "Predicted probability",
      y =
        "Observed probability",
      color =
        NULL
    ) +
    
    
    theme_classic(
      base_size =
        13
    ) +
    
    
    theme(
      
      panel.border =
        element_rect(
          color =
            "black",
          fill =
            NA,
          linewidth =
            0.85
        ),
      
      axis.line =
        element_blank(),
      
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
            10
        ),
      
      legend.position =
        "right",
      
      legend.background =
        element_rect(
          fill =
            "white",
          color =
            "black",
          linewidth =
            0.4
        ),
      
      legend.key =
        element_blank(),
      
      legend.text =
        element_text(
          size =
            8.5
        ),
      
      plot.margin =
        margin(
          10,
          10,
          10,
          10
        )
    )
  
  
  return(p)
}

# ============================================================
# 19. Training calibration plot
# ============================================================

p_cal_training <-
  plot_calibration(
    cal_train,
    "Training cohort"
  )


# ============================================================
# 20. Validation calibration plot
# ============================================================

p_cal_validation <-
  plot_calibration(
    cal_validation,
    "Internal validation cohort"
  )


# ============================================================
# 21. 显示Training
# ============================================================

print(
  p_cal_training
)


# ============================================================
# 22. 显示Validation
# ============================================================

print(
  p_cal_validation
)


# ============================================================
# 23. 保存Training TIFF
# ============================================================

ggsave(
  "STAS_8models_Calibration_Training.tiff",
  p_cal_training,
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
# 24. 保存Validation TIFF
# ============================================================

ggsave(
  "STAS_8models_Calibration_Validation.tiff",
  p_cal_validation,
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
# 25. 保存Training PDF
# ============================================================

ggsave(
  "STAS_8models_Calibration_Training.pdf",
  p_cal_training,
  width =
    8,
  height =
    7,
  units =
    "in"
)


# ============================================================
# 26. 保存Validation PDF
# ============================================================

ggsave(
  "STAS_8models_Calibration_Validation.pdf",
  p_cal_validation,
  width =
    8,
  height =
    7,
  units =
    "in"
)


# ============================================================
# 27. 保存校准数据
# ============================================================

write.csv(
  cal_train,
  "STAS_8models_Calibration_training_data.csv",
  row.names =
    FALSE
)


write.csv(
  cal_validation,
  "STAS_8models_Calibration_validation_data.csv",
  row.names =
    FALSE
)


write.csv(
  cal_all,
  "STAS_8models_Calibration_all_data.csv",
  row.names =
    FALSE
)


# ============================================================
# 28. 保存统计结果
# ============================================================

write.csv(
  calibration_statistics,
  "STAS_8models_Calibration_statistics.csv",
  row.names =
    FALSE
)


saveRDS(
  cal_train,
  "STAS_8models_Calibration_training_data.rds"
)


saveRDS(
  cal_validation,
  "STAS_8models_Calibration_validation_data.rds"
)


saveRDS(
  cal_all,
  "STAS_8models_Calibration_all_data.rds"
)


saveRDS(
  calibration_statistics,
  "STAS_8models_Calibration_statistics.rds"
)


# ============================================================
# 29. 最终输出
# ============================================================

cat(
  "\n\n============================================\n"
)

cat(
  "CALIBRATION ANALYSIS COMPLETED\n"
)

cat(
  "============================================\n\n"
)


cat(
  "Training plot:\n"
)

cat(
  "STAS_8models_Calibration_Training.tiff\n"
)

cat(
  "STAS_8models_Calibration_Training.pdf\n\n"
)


cat(
  "Validation plot:\n"
)

cat(
  "STAS_8models_Calibration_Validation.tiff\n"
)

cat(
  "STAS_8models_Calibration_Validation.pdf\n\n"
)


cat(
  "Calibration statistics:\n"
)

cat(
  "STAS_8models_Calibration_statistics.csv\n"
)

cat(
  "\n============================================\n"
)