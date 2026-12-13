# ============================================================
# 0. 清空环境
# ============================================================

rm(list = ls())
gc()


# ============================================================
# 1. 加载 R 包
# ============================================================

packages <- c(
  "pROC",
  "ggplot2",
  "dplyr",
  "tidyr"
)

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(pROC)
library(ggplot2)
library(dplyr)
library(tidyr)


# ============================================================
# 2. 读取 CSV
# ============================================================

dat <- read.csv(
  "模型概率.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE,
  fileEncoding = "UTF-8-BOM"
)

cat("\n================ 数据结构 ================\n")
str(dat)

cat("\n================ 前6行 ================\n")
print(head(dat))


# ============================================================
# 3. 检查变量名称
# ============================================================

cat("\n================ 列名 ================\n")
print(colnames(dat))


# ============================================================
# 4. 指定结局变量和模型变量
# ============================================================

outcome <- "STAS"

models <- c(
  "Routine biomarker model",
  "Adding GDF15 model",
  "Incorporation of N-glycan features",
  "The final serum-integrated model",
  "CT-based model"
)


# ============================================================
# 5. 检查变量是否存在
# ============================================================

missing_cols <- setdiff(
  c(outcome, models),
  colnames(dat)
)

if (length(missing_cols) > 0) {
  
  cat("\n错误：以下变量在 CSV 中不存在：\n")
  
  print(missing_cols)
  
  stop(
    "\n请检查 CSV 的列名是否与代码中的列名完全一致。"
  )
}


# ============================================================
# 6. 检查 STAS
# ============================================================

cat("\n================ STAS 分布 ================\n")

print(table(dat[[outcome]], useNA = "ifany"))


# ------------------------------------------------------------
# STAS 转换为数值型
# ------------------------------------------------------------

dat[[outcome]] <- as.numeric(
  as.character(dat[[outcome]])
)


# ============================================================
# 7. 检查 STAS 是否同时存在 0 和 1
# ============================================================

if (!all(c(0, 1) %in% unique(dat[[outcome]]))) {
  
  stop(
    "\n错误：STAS 必须同时包含 0 和 1，才能进行 ROC/AUC 分析。"
  )
  
}

cat("\nSTAS = 0:", sum(dat[[outcome]] == 0), "\n")
cat("STAS = 1:", sum(dat[[outcome]] == 1), "\n")


# ============================================================
# 8. 检查模型概率是否为数值型
# ============================================================

for (m in models) {
  
  dat[[m]] <- as.numeric(
    as.character(dat[[m]])
  )
  
}


# ============================================================
# 9. 检查缺失值
# ============================================================

cat("\n================ 缺失值检查 ================\n")

missing_table <- sapply(
  dat[, c(outcome, models)],
  function(x) sum(is.na(x))
)

print(missing_table)


# ============================================================
# 10. 删除分析变量中的缺失值
# ============================================================

analysis_dat <- dat[
  complete.cases(
    dat[, c(outcome, models)]
  ),
]

cat(
  "\n完整病例数量:",
  nrow(analysis_dat),
  "\n"
)

cat(
  "STAS=0:",
  sum(analysis_dat[[outcome]] == 0),
  "\n"
)

cat(
  "STAS=1:",
  sum(analysis_dat[[outcome]] == 1),
  "\n"
)


# ============================================================
# 11. 再次检查 STAS
# ============================================================

if (!all(c(0, 1) %in% unique(analysis_dat[[outcome]]))) {
  
  stop(
    "\n删除缺失值后，STAS 不再同时包含 0 和 1。"
  )
  
}


# ============================================================
# 12. 创建 ROC 对象
# ============================================================

roc_list <- list()

for (m in models) {
  
  roc_list[[m]] <- roc(
    response = analysis_dat[[outcome]],
    predictor = analysis_dat[[m]],
    direction = "<",
    ci = TRUE,
    quiet = TRUE
  )
  
}


# ============================================================
# 13. 计算 AUC + 95% CI
# ============================================================

auc_results <- data.frame()

for (m in models) {
  
  roc_obj <- roc_list[[m]]
  
  auc_value <- as.numeric(
    auc(roc_obj)
  )
  
  ci_value <- as.numeric(
    ci.auc(roc_obj)
  )
  
  auc_results <- rbind(
    auc_results,
    data.frame(
      Model = m,
      AUC = auc_value,
      CI_low = ci_value[1],
      CI_high = ci_value[3]
    )
  )
  
}


# ============================================================
# 14. 格式化 AUC结果
# ============================================================

auc_results <- auc_results %>%
  
  mutate(
    AUC_CI = sprintf(
      "%.3f (%.3f–%.3f)",
      AUC,
      CI_low,
      CI_high
    )
  )


cat("\n================ AUC RESULTS ================\n")

print(auc_results)


# ============================================================
# 15. 保存 AUC结果
# ============================================================

write.csv(
  auc_results,
  "AUC_results.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ============================================================
# 16. ROC曲线
# ============================================================

roc_plot_data <- data.frame()

for (m in models) {
  
  roc_obj <- roc_list[[m]]
  
  tmp <- data.frame(
    FPR = 1 - roc_obj$specificities,
    TPR = roc_obj$sensitivities,
    Model = m
  )
  
  roc_plot_data <- rbind(
    roc_plot_data,
    tmp
  )
  
}


# ============================================================
# 17. 简化模型名称
# ============================================================

short_names <- c(
  "Routine biomarkers",
  "+ GDF15",
  "+ N-glycan",
  "Final serum-integrated",
  "CT-based"
)

names(short_names) <- models


roc_plot_data$Model_short <- short_names[
  roc_plot_data$Model
]


# ============================================================
# 18. ROC图
# ============================================================

auc_labels <- paste0(
  short_names,
  ": AUC = ",
  sprintf("%.3f", auc_results$AUC)
)

p_roc <- ggplot(
  roc_plot_data,
  aes(
    x = FPR,
    y = TPR,
    color = Model_short
  )
) +
  
  geom_line(
    linewidth = 1.1
  ) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  
  coord_equal() +
  
  labs(
    title = "ROC curves for STAS prediction",
    x = "1 − Specificity",
    y = "Sensitivity",
    color = NULL
  ) +
  
  theme_classic(
    base_size = 13
  ) +
  
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    
    legend.position = "right",
    
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.8
    )
  )


print(p_roc)


# ============================================================
# 19. 保存 ROC
# ============================================================

ggsave(
  "ROC_5_models.pdf",
  p_roc,
  width = 8,
  height = 7,
  device = cairo_pdf
)

ggsave(
  "ROC_5_models.png",
  p_roc,
  width = 8,
  height = 7,
  dpi = 600
)


# ============================================================
# 20. DeLong 两两比较
# ============================================================

n_models <- length(models)

p_matrix <- matrix(
  NA_real_,
  nrow = n_models,
  ncol = n_models
)

rownames(p_matrix) <- models
colnames(p_matrix) <- models


for (i in 1:n_models) {
  
  for (j in 1:n_models) {
    
    # 自身比较
    if (i == j) {
      
      p_matrix[i, j] <- NA
      
    } else {
      
      test_result <- roc.test(
        roc_list[[models[i]]],
        roc_list[[models[j]]],
        method = "delong",
        paired = TRUE
      )
      
      p_matrix[i, j] <- test_result$p.value
      
    }
    
  }
  
}


# ============================================================
# 21. 输出 DeLong P值矩阵
# ============================================================

cat("\n================ DeLong P VALUE MATRIX ================\n")

print(
  round(p_matrix, 4)
)


# ============================================================
# 22. 保存原始 P值矩阵
# ============================================================

write.csv(
  p_matrix,
  "DeLong_P_value_matrix.csv",
  row.names = TRUE,
  fileEncoding = "UTF-8"
)


# ============================================================
# 23. P值格式化
# ============================================================

p_display <- matrix(
  "",
  nrow = n_models,
  ncol = n_models
)

rownames(p_display) <- models
colnames(p_display) <- models


for (i in 1:n_models) {
  
  for (j in 1:n_models) {
    
    if (i == j) {
      
      p_display[i, j] <- "—"
      
    } else {
      
      p <- p_matrix[i, j]
      
      if (is.na(p)) {
        
        p_display[i, j] <- ""
        
      } else if (p < 0.001) {
        
        p_display[i, j] <- "<0.001"
        
      } else {
        
        p_display[i, j] <- sprintf(
          "%.3f",
          p
        )
        
      }
      
    }
    
  }
  
}


# ============================================================
# 24. 建立热图数据
# ============================================================

heatmap_data <- expand.grid(
  Model1 = models,
  Model2 = models,
  stringsAsFactors = FALSE
)


heatmap_data$P <- mapply(
  function(x, y) {
    p_matrix[x, y]
  },
  heatmap_data$Model1,
  heatmap_data$Model2
)


heatmap_data$P_display <- mapply(
  function(x, y) {
    p_display[x, y]
  },
  heatmap_data$Model1,
  heatmap_data$Model2
)


# ============================================================
# 25. -log10(P)
# ============================================================

heatmap_data$neglog10P <- ifelse(
  is.na(heatmap_data$P),
  NA,
  -log10(
    pmax(
      heatmap_data$P,
      1e-300
    )
  )
)


# ============================================================
# 26. 模型名称
# ============================================================

heatmap_data$Model1 <- factor(
  heatmap_data$Model1,
  levels = models,
  labels = short_names
)


heatmap_data$Model2 <- factor(
  heatmap_data$Model2,
  levels = rev(models),
  labels = rev(short_names)
)


# ============================================================
# 27. 绘制 DeLong P值热图
# ============================================================

p_heatmap <- ggplot(
  heatmap_data,
  aes(
    x = Model1,
    y = Model2,
    fill = neglog10P
  )
) +
  
  geom_tile(
    color = "white",
    linewidth = 0.8
  ) +
  
  geom_text(
    aes(
      label = P_display
    ),
    size = 4
  ) +
  
  scale_fill_gradient(
    low = "white",
    high = "#B2182B",
    na.value = "grey90",
    name = expression(-log[10](P))
  ) +
  
  labs(
    title = "Pairwise comparison of AUCs",
    x = NULL,
    y = NULL
  ) +
  
  theme_classic(
    base_size = 13
  ) +
  
  theme(
    
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 15
    ),
    
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 10
    ),
    
    axis.text.y = element_text(
      size = 10
    ),
    
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.8
    ),
    
    legend.title = element_text(
      size = 10
    ),
    
    legend.text = element_text(
      size = 9
    )
  )


print(p_heatmap)


# ============================================================
# 28. 保存热图
# ============================================================

ggsave(
  "AUC_DeLong_heatmap.pdf",
  p_heatmap,
  width = 8,
  height = 7,
  device = cairo_pdf
)


ggsave(
  "AUC_DeLong_heatmap.png",
  p_heatmap,
  width = 8,
  height = 7,
  dpi = 600
)


# ============================================================
# 29. 建立两两比较结果表
# ============================================================

pairwise_results <- data.frame()

for (i in 1:(n_models - 1)) {
  
  for (j in (i + 1):n_models) {
    
    p <- p_matrix[i, j]
    
    pairwise_results <- rbind(
      pairwise_results,
      data.frame(
        Model_1 = models[i],
        Model_2 = models[j],
        AUC_1 = auc_results$AUC[i],
        AUC_2 = auc_results$AUC[j],
        AUC_difference =
          auc_results$AUC[i] -
          auc_results$AUC[j],
        P_value = p
      )
    )
    
  }
  
}


# ============================================================
# 30. FDR校正
# ============================================================

pairwise_results$P_FDR <- p.adjust(
  pairwise_results$P_value,
  method = "BH"
)


# ============================================================
# 31. Bonferroni校正
# ============================================================

pairwise_results$P_Bonferroni <- p.adjust(
  pairwise_results$P_value,
  method = "bonferroni"
)


# ============================================================
# 32. 显著性标记
# ============================================================

pairwise_results$Significance <- case_when(
  
  pairwise_results$P_value < 0.001 ~ "***",
  
  pairwise_results$P_value < 0.01 ~ "**",
  
  pairwise_results$P_value < 0.05 ~ "*",
  
  TRUE ~ "NS"
  
)


# ============================================================
# 33. 输出两两比较结果
# ============================================================

cat("\n================ PAIRWISE DELONG RESULTS ================\n")

print(pairwise_results)


# ============================================================
# 34. 保存两两比较结果
# ============================================================

write.csv(
  pairwise_results,
  "DeLong_pairwise_results.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ============================================================
# 35. 最终结果汇总
# ============================================================

cat("\n\n============================================================\n")
cat("                   FINAL RESULTS\n")
cat("============================================================\n\n")

cat("STAS distribution:\n")
print(table(analysis_dat$STAS))

cat("\nAUC results:\n")
print(
  auc_results[
    ,
    c(
      "Model",
      "AUC",
      "CI_low",
      "CI_high",
      "AUC_CI"
    )
  ]
)

cat("\nDeLong pairwise comparison:\n")
print(pairwise_results)

cat("\n============================================================\n")
cat("分析完成！\n")
cat("============================================================\n")

cat("\n输出文件：\n")
cat("1. AUC_results.csv\n")
cat("2. DeLong_P_value_matrix.csv\n")
cat("3. DeLong_pairwise_results.csv\n")
cat("4. ROC_5_models.pdf\n")
cat("5. ROC_5_models.png\n")
cat("6. AUC_DeLong_heatmap.pdf\n")
cat("7. AUC_DeLong_heatmap.png\n")