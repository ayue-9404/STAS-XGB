# =========================
# 1. 加载包
# =========================

packages <- c(
  "ggplot2",
  "dplyr",
  "VIM"
)

for(p in packages){
  if(!require(p, character.only = TRUE)){
    install.packages(p)
    library(p, character.only = TRUE)
  }
}


# =========================
# 2. 读取未插补数据
# =========================

dat <- read.csv(
  "未插补.csv",
  check.names = FALSE
)


# 查看数据
str(dat)


# =========================
# 3. 计算缺失率
# =========================

missing_rate <- data.frame(
  变量名 = names(dat),
  缺失数 = sapply(dat, function(x) sum(is.na(x))),
  缺失率 = sapply(dat, function(x) mean(is.na(x)) * 100)
)


# 保留两位小数
missing_rate$`缺失率(%)` <- round(
  missing_rate$缺失率,
  2
)


# 查看
missing_rate


# =========================
# 4. 缺失率柱状图
# =========================

p1 <- missing_rate %>%
  ggplot(
    aes(
      x = reorder(变量名, `缺失率(%)`),
      y = `缺失率(%)`
    )
  ) +
  geom_col(
    fill = "#4DBBD5",
    width = 0.7
  ) +
  coord_flip() +
  labs(
    x = NULL,
    y = "Missing Rate (%)",
    title = "Proportion of Missing Data Across Variables"
  ) +
  theme_minimal(
    base_size = 13
  ) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 15
    ),
    axis.text.y = element_text(size = 11),
    axis.text.x = element_text(size = 11),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )


p1


# 保存
ggsave(
  "Missing_rate_barplot.pdf",
  p1,
  width = 8,
  height = 6
)



# =========================
# 5. 缺失模式图
# =========================

# 只选择存在缺失的变量
vars_miss <- missing_rate %>%
  filter(`缺失率(%)` > 0) %>%
  pull(变量名)


# 如果存在缺失变量才画
if(length(vars_miss) > 0){
  
  pdf(
    "Missing_pattern_aggr.pdf",
    width = 9,
    height = 7
  )
  
  aggr(
    dat[, vars_miss],
    col = c("skyblue", "red"),
    numbers = TRUE,
    sortVars = TRUE,
    labels = vars_miss,
    cex.axis = 0.8,
    gap = 3,
    ylab = c(
      "Missing data pattern",
      "Frequency"
    )
  )
  
  dev.off()
  
}