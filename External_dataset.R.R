# ============================================================
# STAS 8模型
# 外部验证 ROC
#
# 外部文件：外部.xlsx / 外部.csv
# 模型：
# GLM / DT / RF / SVM / XGB / NN / KNN / ADA
#
# 输出：
# 1. 外部验证预测概率
# 2. 8个模型 ROC
# 3. AUROC + 95% CI
# 4. ROC RDS
# 5. ROC CSV
# 6. 概率 CSV
# 7. TIFF
# 8. PDF
# ============================================================


# ============================================================
# 0. 加载包
# ============================================================

library(caret)
library(pROC)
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
# 2. 检查8个模型
# ============================================================

model_files <- c(
  GLM = "STAS_GLM_final.rds",
  DT  = "STAS_DT_final.rds",
  RF  = "STAS_RF_final.rds",
  SVM = "STAS_SVM_final.rds",
  XGB = "STAS_XGB_final.rds",
  NN  = "STAS_NN_final.rds",
  KNN = "STAS_KNN_final.rds",
  ADA = "STAS_ADA_final.rds"
)


missing_model_files <- model_files[
  !file.exists(model_files)
]


if (length(missing_model_files) > 0) {
  
  cat("\n以下模型文件不存在：\n")
  
  print(missing_model_files)
  
  stop(
    "\n请确认8个 *.rds 模型文件都在当前工作目录。"
  )
}


# ============================================================
# 3. 读取8个模型
# ============================================================

models <- lapply(
  model_files,
  readRDS
)


# ============================================================
# 4. 检查模型
# ============================================================

cat("\n====================================\n")
cat("模型检查\n")
cat("====================================\n")

for (m in model_order) {
  
  cat("\n------------------------------------\n")
  cat("MODEL:", m, "\n")
  cat("------------------------------------\n")
  
  print(
    models[[m]]$method
  )
  
  if (!is.null(models[[m]]$bestTune)) {
    
    print(
      models[[m]]$bestTune
    )
    
  } else {
    
    cat("No tuning parameter\n")
    
  }
}


# ============================================================
# 5. 读取外部验证数据
#
# 如果是Excel：
# external <- readxl::read_excel("外部.xlsx")
#
# 如果是CSV：
# external <- read.csv("外部.csv")
# ============================================================

library(readxl)

external <- read_excel(
  "外部.xlsx"
)

external <- as.data.frame(external)


# ============================================================
# 6. 数据检查
# ============================================================

cat("\n====================================\n")
cat("外部验证数据\n")
cat("====================================\n")

cat("数据维度：\n")
print(dim(external))

cat("\n变量：\n")
print(names(external))


# ============================================================
# 7. STAS转成和训练数据一致的factor
# ============================================================

if (is.numeric(external$STAS)) {
  
  external$STAS <- factor(
    external$STAS,
    levels = c(0, 1),
    labels = c("No", "Yes")
  )
  
} else {
  
  external$STAS <- factor(
    external$STAS,
    levels = c("No", "Yes")
  )
  
}


cat("\n====================================\n")
cat("外部STAS分布\n")
cat("====================================\n")

print(
  table(
    external$STAS,
    useNA = "ifany"
  )
)


# ============================================================
# 8. 自动处理 ID
#
# 你的外部数据没有ID。
#
# 如果模型公式需要ID，则自动增加一个ID。
# 不会改变模型真正的预测变量。
# ============================================================

if (!"ID" %in% names(external)) {
  
  external$ID <- seq_len(
    nrow(external)
  )
  
  cat(
    "\n外部数据没有ID，已自动创建ID。\n"
  )
  
} else {
  
  cat(
    "\n外部数据已经存在ID。\n"
  )
  
}


# ============================================================
# 9. 检查所有模型需要的变量
# ============================================================

cat("\n====================================\n")
cat("检查模型变量\n")
cat("====================================\n")


for (m in model_order) {
  
  model <- models[[m]]
  
  vars <- all.vars(
    formula(model)
  )
  
  vars <- setdiff(
    vars,
    "STAS"
  )
  
  cat("\n", m, "需要的变量：\n")
  
  print(vars)
  
  missing_vars <- setdiff(
    vars,
    names(external)
  )
  
  if (length(missing_vars) > 0) {
    
    cat(
      "\n缺少变量：\n"
    )
    
    print(
      missing_vars
    )
    
    stop(
      paste0(
        "\n模型 ",
        m,
        " 在外部数据中缺少变量。"
      )
    )
  }
}


# ============================================================
# 10. 检查外部变量类型
# ============================================================

cat("\n====================================\n")
cat("检查变量类型\n")
cat("====================================\n")


# 除STAS和ID之外全部转为numeric
predictor_names <- setdiff(
  names(external),
  c("STAS", "ID")
)


for (v in predictor_names) {
  
  if (!is.numeric(external[[v]])) {
    
    cat(
      "\n变量 ",
      v,
      " 不是numeric，尝试转换。\n"
    )
    
    external[[v]] <- as.numeric(
      as.character(
        external[[v]]
      )
    )
  }
}


# ============================================================
# 11. 检查NA
# ============================================================

cat("\n====================================\n")
cat("NA检查\n")
cat("====================================\n")

na_count <- colSums(
  is.na(external)
)

print(
  na_count[
    na_count > 0
  ]
)


# 如果有NA，预测前直接报出
if (any(is.na(external))) {
  
  cat(
    "\n警告：外部数据存在NA。\n"
  )
  
  cat(
    "请确认模型训练时使用的缺失值处理方式。\n"
  )
}


# ============================================================
# 12. 建立预测概率数据框
# ============================================================

external_prob <- data.frame(
  STAS = external$STAS
)


# ============================================================
# 13. 逐个模型预测
# ============================================================

cat("\n\n====================================\n")
cat("开始外部验证预测\n")
cat("====================================\n")


for (m in model_order) {
  
  cat(
    "\n正在预测：",
    m,
    "\n"
  )
  
  model <- models[[m]]
  
  
  # ----------------------------------------------------------
  # predict probability
  # ----------------------------------------------------------
  
  pred <- predict(
    model,
    newdata = external,
    type = "prob"
  )
  
  
  # ----------------------------------------------------------
  # 检查概率列
  # ----------------------------------------------------------
  
  cat(
    "概率列：",
    paste(
      names(pred),
      collapse = ", "
    ),
    "\n"
  )
  
  
  # ----------------------------------------------------------
  # 自动寻找阳性类别 Yes
  # ----------------------------------------------------------
  
  if ("Yes" %in% names(pred)) {
    
    prob <- pred$Yes
    
  } else if ("1" %in% names(pred)) {
    
    prob <- pred[["1"]]
    
  } else {
    
    stop(
      paste0(
        "\n模型 ",
        m,
        " 没有找到阳性类别概率列。\n",
        "实际概率列为：",
        paste(
          names(pred),
          collapse = ", "
        )
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # 保存
  # ----------------------------------------------------------
  
  external_prob[[m]] <- as.numeric(
    prob
  )
  
  
  cat(
    "预测成功：",
    length(prob),
    "例\n"
  )
  
}


# ============================================================
# 14. 检查预测概率
# ============================================================

cat("\n====================================\n")
cat("预测概率检查\n")
cat("====================================\n")

print(
  dim(external_prob)
)

print(
  names(external_prob)
)


# ============================================================
# 15. 检查每个模型概率
# ============================================================

for (m in model_order) {
  
  cat("\n", m, "\n")
  
  cat(
    "min = ",
    min(
      external_prob[[m]],
      na.rm = TRUE
    ),
    "\n"
  )
  
  cat(
    "max = ",
    max(
      external_prob[[m]],
      na.rm = TRUE
    ),
    "\n"
  )
  
  cat(
    "mean = ",
    mean(
      external_prob[[m]],
      na.rm = TRUE
    ),
    "\n"
  )
  
  cat(
    "NA = ",
    sum(
      is.na(
        external_prob[[m]]
      )
    ),
    "\n"
  )
}


# ============================================================
# 16. 保存外部预测概率
# ============================================================

write.csv(
  external_prob,
  "STAS_8models_external_probability.csv",
  row.names = FALSE
)


saveRDS(
  external_prob,
  "STAS_8models_external_probability.rds"
)


# ============================================================
# 17. 计算8个模型外部ROC
# ============================================================

roc_external <- list()

external_auc <- data.frame(
  Model = model_order,
  AUROC = NA_real_,
  CI_lower = NA_real_,
  CI_upper = NA_real_
)


for (m in model_order) {
  
  cat(
    "\n正在计算ROC：",
    m,
    "\n"
  )
  
  
  roc_obj <- roc(
    response = external_prob$STAS,
    predictor = external_prob[[m]],
    levels = c("No", "Yes"),
    direction = "<",
    ci = TRUE,
    quiet = TRUE
  )
  
  
  roc_external[[m]] <- roc_obj
  
  
  ci_value <- ci.auc(
    roc_obj
  )
  
  
  external_auc[
    external_auc$Model == m,
    "AUROC"
  ] <- as.numeric(
    auc(roc_obj)
  )
  
  
  external_auc[
    external_auc$Model == m,
    "CI_lower"
  ] <- ci_value[1]
  
  
  external_auc[
    external_auc$Model == m,
    "CI_upper"
  ] <- ci_value[3]
  
}


# ============================================================
# 18. 输出AUROC
# ============================================================

cat("\n\n====================================\n")
cat("EXTERNAL VALIDATION AUROC\n")
cat("====================================\n")

print(
  external_auc
)


# ============================================================
# 19. 保存ROC和AUROC
# ============================================================

saveRDS(
  roc_external,
  "STAS_8models_ROC_external.rds"
)


write.csv(
  external_auc,
  "STAS_8models_AUROC_external.csv",
  row.names = FALSE
)


# ============================================================
# 20. ROC颜色
# ============================================================

roc_colors <- c(
  
  GLM = "#E64B35",
  
  DT = "#4DBBD5",
  
  RF = "#00A087",
  
  SVM = "#3C5488",
  
  XGB = "#7E57C2",
  
  NN = "#F39B7F",
  
  KNN = "#8491B4",
  
  ADA = "#91D1C2"
  
)


# ============================================================
# 21. ROC线宽
# ============================================================

roc_width <- c(
  
  GLM = 0.9,
  
  DT = 0.9,
  
  RF = 0.9,
  
  SVM = 0.9,
  
  XGB = 1.6,
  
  NN = 0.9,
  
  KNN = 0.9,
  
  ADA = 0.9
  
)


# ============================================================
# 22. 构建ROC坐标
# ============================================================

roc_df <- data.frame()


for (m in model_order) {
  
  roc_obj <- roc_external[[m]]
  
  temp <- data.frame(
    
    Model = m,
    
    FPR = 1 - roc_obj$specificities,
    
    TPR = roc_obj$sensitivities
    
  )
  
  roc_df <- rbind(
    roc_df,
    temp
  )
}


# ============================================================
# 23. ROC标签
# ============================================================

external_auc <- external_auc %>%
  
  mutate(
    
    label = paste0(
      
      Model,
      
      "  AUROC = ",
      
      sprintf(
        "%.3f",
        AUROC
      ),
      
      " (",
      
      sprintf(
        "%.3f",
        CI_lower
      ),
      
      "–",
      
      sprintf(
        "%.3f",
        CI_upper
      ),
      
      ")"
      
    )
    
  )


legend_external <- external_auc$label

names(
  legend_external
) <- external_auc$Model


# ============================================================
# 24. 外部验证ROC图
# ============================================================

p_external <- ggplot() +
  
  geom_line(
    
    data = roc_df,
    
    aes(
      
      x = FPR,
      
      y = TPR,
      
      color = Model,
      
      linewidth = Model
      
    ),
    
    lineend = "round"
    
  ) +
  
  geom_abline(
    
    slope = 1,
    
    intercept = 0,
    
    linetype = "dashed",
    
    color = "grey55",
    
    linewidth = 0.5
    
  ) +
  
  scale_color_manual(
    
    values = roc_colors,
    
    breaks = model_order,
    
    labels = legend_external
    
  ) +
  
  scale_linewidth_manual(
    
    values = roc_width,
    
    guide = "none"
    
  ) +
  
  scale_x_continuous(
    
    limits = c(0, 1),
    
    breaks = seq(
      0,
      1,
      0.2
    ),
    
    expand = c(
      0,
      0
    )
    
  ) +
  
  scale_y_continuous(
    
    limits = c(0, 1),
    
    breaks = seq(
      0,
      1,
      0.2
    ),
    
    expand = c(
      0,
      0
    )
    
  ) +
  
  labs(
    
    title = "External validation cohort",
    
    x = "1 - Specificity",
    
    y = "Sensitivity",
    
    color = NULL
    
  ) +
  
  coord_equal() +
  
  theme_classic(
    base_size = 13
  ) +
  
  theme(
    
    plot.title = element_text(
      
      hjust = 0.5,
      
      face = "bold",
      
      size = 15
      
    ),
    
    axis.title = element_text(
      
      face = "bold",
      
      size = 13
      
    ),
    
    axis.text = element_text(
      
      color = "black",
      
      size = 11
      
    ),
    
    panel.border = element_rect(
      
      color = "black",
      
      fill = NA,
      
      linewidth = 0.8
      
    ),
    
    axis.line = element_blank(),
    
    legend.position = c(
      0.68,
      0.27
    ),
    
    legend.background = element_blank(),
    
    legend.key = element_blank(),
    
    legend.text = element_text(
      size = 8.5
    ),
    
    legend.spacing.y = unit(
      0.08,
      "cm"
    )
    
  )


# ============================================================
# 25. 显示
# ============================================================

print(
  p_external
)


# ============================================================
# 26. 保存TIFF
# ============================================================

ggsave(
  
  "STAS_8models_ROC_External.tiff",
  
  p_external,
  
  width = 7.5,
  
  height = 7.5,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
  
)


# ============================================================
# 27. 保存PDF
# ============================================================

ggsave(
  
  "STAS_8models_ROC_External.pdf",
  
  p_external,
  
  width = 7.5,
  
  height = 7.5,
  
  units = "in"
  
)


# ============================================================
# 28. 保存ROC坐标
# ============================================================

write.csv(
  
  roc_df,
  
  "STAS_8models_ROC_External_coordinates.csv",
  
  row.names = FALSE
  
)


# ============================================================
# 29. 最终汇总
# ============================================================

cat("\n\n")
cat("====================================================\n")
cat("EXTERNAL VALIDATION COMPLETED\n")
cat("====================================================\n")

cat("\n外部验证数据：")
cat(nrow(external), "例\n")

cat("\nSTAS分布：\n")

print(
  table(
    external$STAS
  )
)

cat("\n\nAUROC：\n")

print(
  external_auc[
    ,
    c(
      "Model",
      "AUROC",
      "CI_lower",
      "CI_upper"
    )
  ]
)

cat("\n\n已保存：\n")

cat(
  "1. STAS_8models_external_probability.csv\n"
)

cat(
  "2. STAS_8models_external_probability.rds\n"
)

cat(
  "3. STAS_8models_ROC_external.rds\n"
)

cat(
  "4. STAS_8models_AUROC_external.csv\n"
)

cat(
  "5. STAS_8models_ROC_External.tiff\n"
)

cat(
  "6. STAS_8models_ROC_External.pdf\n"
)

cat(
  "7. STAS_8models_ROC_External_coordinates.csv\n"
)

cat("\n====================================\n")
cat("全部完成\n")
cat("====================================\n")