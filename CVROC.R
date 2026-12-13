# ============================================================
# STAS 8 models
# CV-ROC Boxplot
#
# 10-fold cross-validation × 3 repeats
# 每个模型 = 30个CV AUROC
#
# 箱体：30次CV AUC分布
# 白色菱形：Mean AUC
# 黑色误差线：Mean AUC 95% CI
# ============================================================


# ============================================================
# 1. 加载包
# ============================================================

library(caret)
library(ggplot2)
library(dplyr)


# ============================================================
# 2. 模型名称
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
# 3. 读取已经重新训练好的模型
# ============================================================

models <- list(
  
  GLM = readRDS(
    "STAS_GLM_final.rds"
  ),
  
  DT = readRDS(
    "STAS_DT_final.rds"
  ),
  
  RF = readRDS(
    "STAS_RF_final.rds"
  ),
  
  SVM = readRDS(
    "STAS_SVM_final.rds"
  ),
  
  XGB = readRDS(
    "STAS_XGB_final.rds"
  ),
  
  NN = readRDS(
    "STAS_NN_final.rds"
  ),
  
  KNN = readRDS(
    "STAS_KNN_final.rds"
  ),
  
  ADA = readRDS(
    "STAS_ADA_final.rds"
  )
  
)


# ============================================================
# 4. 检查resample
# ============================================================

cat("\n====================================\n")
cat("CHECK RESAMPLE\n")
cat("====================================\n")


for (m in model_order) {
  
  cat("\n--------------------------------\n")
  
  cat(
    "MODEL:",
    m,
    "\n"
  )
  
  model <- models[[m]]
  
  if (is.null(model$resample)) {
    
    cat(
      "❌ 没有 resample\n"
    )
    
  } else {
    
    cat(
      "CV次数 =",
      nrow(model$resample),
      "\n"
    )
    
    print(
      names(model$resample)
    )
    
  }
  
}


# ============================================================
# 5. 提取CV AUC
# ============================================================

cv_list <- list()


for (m in model_order) {
  
  model <- models[[m]]
  
  res <- model$resample
  
  
  # ----------------------------------------------------------
  # 检查
  # ----------------------------------------------------------
  
  if (is.null(res)) {
    
    stop(
      paste0(
        "\n模型 ",
        m,
        " 没有 resample 数据。\n",
        "这个模型需要重新训练并设置 savePredictions = 'final'。"
      )
    )
    
  }
  
  
  # ----------------------------------------------------------
  # caret twoClassSummary的AUC列通常叫 ROC
  # ----------------------------------------------------------
  
  if ("ROC" %in% names(res)) {
    
    auc_values <- res$ROC
    
  } else if ("AUC" %in% names(res)) {
    
    auc_values <- res$AUC
    
  } else {
    
    stop(
      paste0(
        "\n模型 ",
        m,
        " 中没有 ROC/AUC 列。\n",
        "实际列名：",
        paste(
          names(res),
          collapse = ", "
        )
      )
    )
    
  }
  
  
  # ----------------------------------------------------------
  # 建立数据
  # ----------------------------------------------------------
  
  cv_list[[m]] <- data.frame(
    
    Model = m,
    
    Resample = res$Resample,
    
    AUC = as.numeric(
      auc_values
    )
    
  )
  
}


# ============================================================
# 6. 合并
# ============================================================

cv_auc <- bind_rows(
  cv_list
)


cv_auc$Model <- factor(
  cv_auc$Model,
  levels = model_order
)


# ============================================================
# 7. 检查每个模型是不是30次
# ============================================================

cat("\n====================================\n")
cat("NUMBER OF CV RESAMPLES\n")
cat("====================================\n")

print(
  table(
    cv_auc$Model
  )
)


# ============================================================
# 8. 如果不是30次，给出警告
# ============================================================

cv_n <- table(
  cv_auc$Model
)


if (
  !all(
    cv_n == 30
  )
) {
  
  warning(
    "注意：并非所有模型都有30次CV结果。请检查是否真正使用了10-fold × 3 repeats。"
  )
  
}


# ============================================================
# 9. CV AUC汇总
# ============================================================

cv_summary <- cv_auc %>%
  
  group_by(Model) %>%
  
  summarise(
    
    N =
      n(),
    
    Mean_AUC =
      mean(
        AUC,
        na.rm = TRUE
      ),
    
    SD =
      sd(
        AUC,
        na.rm = TRUE
      ),
    
    SE =
      SD /
      sqrt(N),
    
    CI_lower =
      Mean_AUC -
      1.96 *
      SE,
    
    CI_upper =
      Mean_AUC +
      1.96 *
      SE,
    
    Median =
      median(
        AUC,
        na.rm = TRUE
      ),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    CI_lower =
      pmax(
        0,
        CI_lower
      ),
    
    CI_upper =
      pmin(
        1,
        CI_upper
      )
    
  )


# ============================================================
# 10. 输出结果
# ============================================================

cat("\n====================================\n")
cat("CV AUROC SUMMARY\n")
cat("====================================\n")

print(
  cv_summary
)


# ============================================================
# 11. 配色
# ============================================================

roc_colors <- c(
  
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
# 12. 绘制CV ROC箱式图
# ============================================================

p_cvROC <- ggplot(
  
  cv_auc,
  
  aes(
    
    x = Model,
    
    y = AUC,
    
    fill = Model
    
  )
  
) +
  
  # ----------------------------------------------------------
# 箱式图
# ----------------------------------------------------------

geom_boxplot(
  
  width = 0.60,
  
  linewidth = 0.7,
  
  outlier.shape = NA,
  
  alpha = 0.75
  
) +
  
  
  # ----------------------------------------------------------
# 30次CV的实际AUC散点
# ----------------------------------------------------------

geom_jitter(
  
  width = 0.08,
  
  height = 0,
  
  size = 1.5,
  
  alpha = 0.55
  
) +
  
  
  # ----------------------------------------------------------
# 平均AUC
# 白色菱形
# ----------------------------------------------------------

stat_summary(
  
  fun = mean,
  
  geom = "point",
  
  shape = 23,
  
  size = 3.3,
  
  fill = "white",
  
  color = "black"
  
) +
  
  
  # ----------------------------------------------------------
# Mean AUC的95% CI
# ----------------------------------------------------------

geom_errorbar(
  
  data = cv_summary,
  
  aes(
    
    x = Model,
    
    ymin = CI_lower,
    
    ymax = CI_upper
    
  ),
  
  inherit.aes = FALSE,
  
  width = 0.16,
  
  linewidth = 0.8,
  
  color = "black"
  
) +
  
  
  # ----------------------------------------------------------
# AUC = 0.5
# ----------------------------------------------------------

geom_hline(
  
  yintercept = 0.5,
  
  linetype = "dashed",
  
  linewidth = 0.5,
  
  color = "grey50"
  
) +
  
  
  # ----------------------------------------------------------
# 颜色
# ----------------------------------------------------------

scale_fill_manual(
  
  values = roc_colors
  
) +
  
  
  # ----------------------------------------------------------
# Y轴
# ----------------------------------------------------------

scale_y_continuous(
  
  limits = c(
    0.5,
    1
  ),
  
  breaks = seq(
    0.5,
    1,
    0.1
  ),
  
  expand = c(
    0,
    0
  )
  
) +
  
  
  # ----------------------------------------------------------
# 标签
# ----------------------------------------------------------

labs(
  
  title =
    "Cross-validation AUROC",
  
  subtitle =
    "10-fold cross-validation × 3 repeats",
  
  x = NULL,
  
  y = "AUROC"
  
) +
  
  
  # ----------------------------------------------------------
# SCI风格
# ----------------------------------------------------------

theme_classic(
  
  base_size = 13
  
) +
  
  theme(
    
    plot.title =
      element_text(
        
        hjust = 0.5,
        
        face = "bold",
        
        size = 16
        
      ),
    
    plot.subtitle =
      element_text(
        
        hjust = 0.5,
        
        size = 11
        
      ),
    
    axis.title =
      element_text(
        
        face = "bold",
        
        size = 13
        
      ),
    
    axis.text =
      element_text(
        
        color = "black",
        
        size = 11
        
      ),
    
    axis.text.x =
      element_text(
        
        face = "bold"
        
      ),
    
    panel.border =
      element_rect(
        
        color = "black",
        
        fill = NA,
        
        linewidth = 0.8
        
      ),
    
    axis.line =
      element_blank(),
    
    legend.position =
      "none"
    
  )


# ============================================================
# 13. 显示
# ============================================================

print(
  p_cvROC
)


# ============================================================
# 14. 保存原始CV数据
# ============================================================

write.csv(
  
  cv_auc,
  
  "STAS_CVROC_each_resample.csv",
  
  row.names = FALSE
  
)


# ============================================================
# 15. 保存CV汇总
# ============================================================

write.csv(
  
  cv_summary,
  
  "STAS_CVROC_summary.csv",
  
  row.names = FALSE
  
)


# ============================================================
# 16. 保存TIFF
# ============================================================

ggsave(
  
  "STAS_CVROC_boxplot.tiff",
  
  p_cvROC,
  
  width = 9,
  
  height = 7,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
  
)


# ============================================================
# 17. 保存PDF
# ============================================================

ggsave(
  
  "STAS_CVROC_boxplot.pdf",
  
  p_cvROC,
  
  width = 9,
  
  height = 7,
  
  units = "in"
  
)


# ============================================================
# 18. 保存RDS
# ============================================================

saveRDS(
  
  cv_auc,
  
  "STAS_CVROC_each_resample.rds"
  
)

saveRDS(
  
  cv_summary,
  
  "STAS_CVROC_summary.rds"
  
)


# ============================================================
# 19. 完成
# ============================================================

cat("\n")
cat("====================================\n")
cat("CV ROC completed!\n")
cat("====================================\n")

cat("\n每个模型CV次数：\n")

print(
  table(
    cv_auc$Model
  )
)

cat("\n结果文件：\n")

cat(
  "STAS_CVROC_each_resample.csv\n"
)

cat(
  "STAS_CVROC_summary.csv\n"
)

cat(
  "STAS_CVROC_boxplot.tiff\n"
)

cat(
  "STAS_CVROC_boxplot.pdf\n"
)