# ============================================================
# Missing data assessment based on mice
# Figure A: Missing rate of all variables
# Figure B: Missing pattern heatmap of variables with missingness
# ============================================================


# ==========================
# 1. 加载包
# ==========================

packages <- c(
  "mice",
  "ggplot2",
  "dplyr",
  "tidyr"
)

for(p in packages){
  if(!require(p, character.only = TRUE)){
    install.packages(p)
    library(p, character.only = TRUE)
  }
}



# ==========================
# 2. 读取未插补数据
# ==========================

dat <- read.csv(
  "未插补.csv",
  check.names = FALSE
)


# 去除ID
dat_analysis <- dat %>%
  select(-ID)



# ==========================
# Figure A
# 全部变量缺失率柱状图
# ==========================


missing_rate <- data.frame(
  Variable = names(dat_analysis),
  Missing_number = sapply(
    dat_analysis,
    function(x) sum(is.na(x))
  ),
  Missing_rate = sapply(
    dat_analysis,
    function(x) mean(is.na(x))*100
  )
)


missing_rate$Missing_rate <- round(
  missing_rate$Missing_rate,
  2
)


# 按缺失率排序
missing_rate$Variable <- factor(
  missing_rate$Variable,
  levels = missing_rate$Variable[
    order(missing_rate$Missing_rate)
  ]
)



pA <- ggplot(
  missing_rate,
  aes(
    x = Variable,
    y = Missing_rate
  )
)+
  geom_col(
    fill = "#4DBBD5",
    width = 0.75
  )+
  coord_flip()+
  labs(
    x = NULL,
    y = "Missing rate (%)",
    title = "Missing Rate Across Variables"
  )+
  theme_classic(
    base_size = 13
  )+
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 15
    ),
    axis.text.y = element_text(
      size = 10
    )
  )


pA


ggsave(
  "Figure_A_Missing_rate.pdf",
  pA,
  width = 8,
  height = 9
)



# ==========================
# Figure B
# 仅展示存在缺失的变量
# ==========================


# 提取有缺失的变量
miss_vars <- missing_rate %>%
  filter(Missing_rate > 0) %>%
  pull(Variable) %>%
  as.character()



# 缺失矩阵
miss_matrix <- is.na(
  dat_analysis[, miss_vars]
)



# 转成长格式
miss_df <- as.data.frame(miss_matrix) %>%
  mutate(
    Patient = 1:nrow(.)
  ) %>%
  pivot_longer(
    cols = -Patient,
    names_to = "Variable",
    values_to = "Missing"
  )



# 保持缺失率排序顺序
miss_df$Variable <- factor(
  miss_df$Variable,
  levels = miss_vars
)



# 绘制热图

pB <- ggplot(
  miss_df,
  aes(
    x = Variable,
    y = Patient,
    fill = Missing
  )
)+
  geom_tile(
    color = NA
  )+
  scale_fill_manual(
    values = c(
      "FALSE" = "#4DBBD5",
      "TRUE" = "#E64B35"
    ),
    labels = c(
      "Observed",
      "Missing"
    )
  )+
  labs(
    x = NULL,
    y = "Patients",
    fill = NULL,
    title = "Missing Data Pattern"
  )+
  theme_classic(
    base_size = 13
  )+
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 10
    ),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 15
    ),
    legend.position = "bottom"
  )


pB



ggsave(
  "Figure_B_Missing_pattern_heatmap.pdf",
  pB,
  width = 8,
  height = 8
)



# ==========================
# 输出缺失率表
# ==========================

write.csv(
  missing_rate,
  "Missing_rate_summary.csv",
  row.names = FALSE
)