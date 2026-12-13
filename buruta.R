# ============================================================
# STAS预测：Boruta特征筛选完整代码
# ============================================================

# ============================================================
# 0. 安装并加载需要的R包
# ============================================================

# 第一次使用时取消下面两行注释运行
# install.packages("Boruta")
# install.packages(c("ggplot2", "dplyr", "tidyr", "ggridges"))

library(Boruta)
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggridges)


# ============================================================
# 1. 读取CSV数据
# ============================================================

data <- read.csv(
  "训练验证.csv",
  header = TRUE,
  stringsAsFactors = FALSE,
  check.names = FALSE
)


# ============================================================
# 2. 查看数据基本情况
# ============================================================

cat("\n==============================\n")
cat("数据维度\n")
cat("==============================\n")

print(dim(data))

cat("\n==============================\n")
cat("变量名称\n")
cat("==============================\n")

print(names(data))

cat("\n==============================\n")
cat("前6行数据\n")
cat("==============================\n")

print(head(data))


# ============================================================
# 3. 删除ID
# ============================================================

data_boruta <- data %>%
  select(
    -ID
  )


# ============================================================
# 4. 检查STAS
# ============================================================

cat("\n==============================\n")
cat("STAS分布\n")
cat("==============================\n")

print(table(data_boruta$STAS))

print(prop.table(table(data_boruta$STAS)))


# ============================================================
# 5. STAS设置为二分类因子
# ============================================================

data_boruta$STAS <- factor(
  data_boruta$STAS,
  levels = c(0, 1),
  labels = c("No", "Yes")
)


# ============================================================
# 6. 检查变量类型
# ============================================================

cat("\n==============================\n")
cat("变量类型\n")
cat("==============================\n")

print(
  sapply(
    data_boruta,
    class
  )
)


# ============================================================
# 7. 检查缺失值
# ============================================================

cat("\n==============================\n")
cat("缺失值数量\n")
cat("==============================\n")

missing_count <- sapply(
  data_boruta,
  function(x) sum(is.na(x))
)

print(
  missing_count[
    missing_count > 0
  ]
)


# ============================================================
# 8. 删除缺失值
# ============================================================

data_boruta <- na.omit(
  data_boruta
)

cat(
  "\n删除缺失值后样本量：",
  nrow(data_boruta),
  "\n"
)


# ============================================================
# 9. 检查是否存在零方差变量
# ============================================================

predictor_names <- setdiff(
  names(data_boruta),
  "STAS"
)

zero_variance <- predictor_names[
  sapply(
    data_boruta[predictor_names],
    function(x) {
      length(unique(x)) <= 1
    }
  )
]

cat("\n==============================\n")
cat("零方差变量\n")
cat("==============================\n")

print(zero_variance)


# 如果存在零方差变量，将其删除
if (length(zero_variance) > 0) {
  
  data_boruta <- data_boruta %>%
    select(
      -all_of(zero_variance)
    )
}


# ============================================================
# 10. 再次确认预测变量
# ============================================================

predictor_names <- setdiff(
  names(data_boruta),
  "STAS"
)

cat("\n==============================\n")
cat("最终进入Boruta的候选变量\n")
cat("==============================\n")

print(predictor_names)

cat(
  "\n候选变量数量：",
  length(predictor_names),
  "\n"
)


# ============================================================
# 11. Boruta特征筛选
# ============================================================

set.seed(1234)

boruta_result <- Boruta(
  STAS ~ .,
  data = data_boruta,
  
  # 最大迭代次数
  maxRuns = 1000,
  
  # 更严格的显著性水平
  pValue = 0.01,
  
  # 多重比较校正
  mcAdj = TRUE,
  
  # 不显示每一次迭代
  doTrace = 0
)


# ============================================================
# 12. 查看Boruta完整结果
# ============================================================

cat("\n==============================\n")
cat("Boruta结果\n")
cat("==============================\n")

print(boruta_result)


# ============================================================
# 13. 获取变量重要性
# ============================================================

boruta_stats <- attStats(
  boruta_result
)

boruta_stats$Feature <- rownames(
  boruta_stats
)


# ============================================================
# 14. 按平均重要性排序
# ============================================================

boruta_stats <- boruta_stats %>%
  arrange(
    desc(meanImp)
  )


# ============================================================
# 15. 查看所有变量结果
# ============================================================

cat("\n==============================\n")
cat("所有变量Boruta结果\n")
cat("==============================\n")

print(
  boruta_stats
)


# ============================================================
# 16. 查看Confirmed / Tentative / Rejected数量
# ============================================================

cat("\n==============================\n")
cat("Boruta分类统计\n")
cat("==============================\n")

print(
  table(
    boruta_stats$decision
  )
)


# ============================================================
# 17. 提取Confirmed变量
# ============================================================

confirmed_features <- boruta_stats %>%
  filter(
    decision == "Confirmed"
  ) %>%
  arrange(
    desc(meanImp)
  ) %>%
  pull(
    Feature
  )


cat("\n==============================\n")
cat("Confirmed变量\n")
cat("==============================\n")

print(
  confirmed_features
)

cat(
  "\nConfirmed变量数量：",
  length(confirmed_features),
  "\n"
)


# ============================================================
# 18. 提取Confirmed + Tentative变量
# ============================================================

selected_features <- boruta_stats %>%
  filter(
    decision %in% c(
      "Confirmed",
      "Tentative"
    )
  ) %>%
  arrange(
    desc(meanImp)
  ) %>%
  pull(
    Feature
  )


cat("\n==============================\n")
cat("Confirmed + Tentative变量\n")
cat("==============================\n")

print(
  selected_features
)


# ============================================================
# 19. 保存Boruta结果表
# ============================================================

write.csv(
  boruta_stats,
  "Boruta_Feature_Importance.csv",
  row.names = FALSE
)


# ============================================================
# 20. 保存Confirmed变量
# ============================================================

confirmed_table <- boruta_stats %>%
  filter(
    decision == "Confirmed"
  )

write.csv(
  confirmed_table,
  "Boruta_Confirmed_Features.csv",
  row.names = FALSE
)


# ============================================================
# 21. 查看Boruta默认重要性图
# ============================================================

pdf(
  "Boruta_Default_Plot.pdf",
  width = 9,
  height = 7
)

plot(
  boruta_result,
  las = 2,
  cex.axis = 0.8
)

dev.off()


# ============================================================
# 22. 获取Boruta每次迭代的重要性
# ============================================================

imp <- as.data.frame(
  boruta_result$ImpHistory
)


# ============================================================
# 23. 获取所有Boruta变量
# ============================================================

all_features <- boruta_stats$Feature


# 只保留实际存在于Importance History中的变量
available_features <- intersect(
  all_features,
  colnames(imp)
)

imp <- imp[
  ,
  available_features,
  drop = FALSE
]


# ============================================================
# 24. 转成长格式
# ============================================================

imp_long <- imp %>%
  mutate(
    Iteration = row_number()
  ) %>%
  pivot_longer(
    cols = -Iteration,
    names_to = "Feature",
    values_to = "Importance"
  )


# ============================================================
# 25. 删除NA / NaN / Inf
# ============================================================

imp_long <- imp_long %>%
  filter(
    !is.na(Importance),
    is.finite(Importance)
  )


# ============================================================
# 26. 检查有效迭代次数
# ============================================================

valid_count <- imp_long %>%
  group_by(Feature) %>%
  summarise(
    N = n(),
    .groups = "drop"
  )

cat("\n==============================\n")
cat("每个变量有效Importance数量\n")
cat("==============================\n")

print(valid_count)


# ============================================================
# 27. 删除有效数据少于10次的变量
# ============================================================

valid_features <- valid_count %>%
  filter(
    N >= 10
  ) %>%
  pull(Feature)


imp_long <- imp_long %>%
  filter(
    Feature %in% valid_features
  )


# ============================================================
# 28. 按Boruta meanImp排序
# ============================================================

feature_order <- boruta_stats %>%
  filter(
    Feature %in% valid_features
  ) %>%
  arrange(
    meanImp
  ) %>%
  pull(
    Feature
  )


# ============================================================
# 29. 建立Boruta真实三分类
# ============================================================

group_df <- boruta_stats %>%
  
  filter(
    Feature %in% valid_features
  ) %>%
  
  select(
    Feature,
    decision
  ) %>%
  
  mutate(
    
    Group = case_when(
      
      decision == "Rejected" ~ "Rejected",
      
      decision == "Tentative" ~ "Tentative",
      
      decision == "Confirmed" ~ "Confirmed",
      
      TRUE ~ NA_character_
      
    )
    
  )


# ============================================================
# 30. 合并Boruta分类
# ============================================================

imp_long <- imp_long %>%
  
  left_join(
    group_df,
    by = "Feature"
  )


# ============================================================
# 31. 设置变量顺序
# ============================================================

imp_long$Feature <- factor(
  imp_long$Feature,
  levels = feature_order
)


# ============================================================
# 32. 设置分组顺序
# ============================================================

imp_long$Group <- factor(
  
  imp_long$Group,
  
  levels = c(
    "Rejected",
    "Tentative",
    "Confirmed"
  )
  
)


# ============================================================
# 33. 绘制Boruta三分类蓝色山脊图
# ============================================================

p <- ggplot(
  
  imp_long,
  
  aes(
    x = Importance,
    y = Feature,
    fill = Group
  )
  
) +
  
  geom_density_ridges(
    
    scale = 1.8,
    
    rel_min_height = 0.01,
    
    alpha = 0.90,
    
    color = "white",
    
    linewidth = 0.25,
    
    na.rm = TRUE
    
  ) +
  
  # ==========================================================
# 三种Boruta结果对应三种蓝色
# ==========================================================

scale_fill_manual(
  
  values = c(
    
    "Rejected" = "#DCEAF7",
    
    "Tentative" = "#6BAED6",
    
    "Confirmed" = "#08519C"
    
  )
  
) +
  
  labs(
    
    title = "Boruta Feature Importance",
    
    x = "Importance",
    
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
    
    axis.text.y = element_text(
      size = 9,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 10,
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 11
    ),
    
    # 保留图例
    legend.position = "right",
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = 10
    ),
    
    panel.grid = element_blank(),
    
    axis.line = element_line(
      linewidth = 0.5
    )
    
  )


# ============================================================
# 34. 显示
# ============================================================

print(p)


# ============================================================
# 35. 保存PDF
# ============================================================

ggsave(
  "Boruta_Ridgeline_ThreeGroups.pdf",
  p,
  width = 10,
  height = 9,
  units = "in"
)


# ============================================================
# 36. 保存600 dpi PNG
# ============================================================

ggsave(
  "Boruta_Ridgeline_ThreeGroups.png",
  p,
  width = 10,
  height = 9,
  units = "in",
  dpi = 600
)