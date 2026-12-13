# =========================================
# 1. 加载包
# =========================================

library(UpSetR)
library(readxl)


# =========================================
# 2. 读取数据
# =========================================

dat <- read_excel("韦恩.xlsx")

dat <- as.data.frame(dat)



# =========================================
# 3. 清洗函数
# =========================================

clean_col <- function(x){
  
  x <- as.character(x)
  x <- trimws(x)
  x <- x[!is.na(x)]
  x <- x[x != ""]
  
  unique(x)
}



# =========================================
# 4. 提取三个特征选择方法
# =========================================

LASSO <- clean_col(dat$LASSO)

Boruta <- clean_col(dat$Boruta)

RFE <- clean_col(dat$RFE)



# =========================================
# 5. 构建所有变量集合
# =========================================

all_vars <- unique(
  c(
    LASSO,
    Boruta,
    RFE
  )
)



# =========================================
# 6. 构建UpSet矩阵
# =========================================

upset_data <- data.frame(
  row.names = all_vars
)


upset_data$LASSO <- as.numeric(
  all_vars %in% LASSO
)

upset_data$Boruta <- as.numeric(
  all_vars %in% Boruta
)

upset_data$RFE <- as.numeric(
  all_vars %in% RFE
)



# 查看数据

print(upset_data)



# =========================================
# 7. 三种方法共同特征
# =========================================

common_features <- Reduce(
  intersect,
  list(
    LASSO,
    Boruta,
    RFE
  )
)


cat("LASSO ∩ Boruta ∩ RFE:\n")

print(common_features)



# =========================================
# 8. 绘制UpSet图
# =========================================

UpSetR::upset(
  
  upset_data,
  
  sets = c(
    "LASSO",
    "Boruta",
    "RFE"
  ),
  
  
  # 显示所有交集
  nintersects = NA,
  
  
  # 按频率排序
  order.by = "freq",
  
  
  keep.order = TRUE,
  
  
  # ===============================
  # 高亮三方法共同交集
  # ===============================
  
  queries = list(
    
    list(
      query = intersects,
      params = list(
        "LASSO",
        "Boruta",
        "RFE"
      ),
      color = "#D73027",
      active = TRUE
    )
    
  ),
  
  
  # 颜色
  
  main.bar.color = "#2C7FB8",
  
  matrix.color = "#4C72B4",
  
  sets.bar.color = "#8DA0CB",
  
  
  # 点和线
  
  point.size = 4,
  
  line.size = 1.2,
  
  
  # 字体
  
  text.scale = c(
    1.5,
    1.3,
    1.3,
    1.2,
    1.4
  )
)



# =========================================
# 9. 保存共同特征
# =========================================

write.csv(
  data.frame(
    Feature = common_features
  ),
  "Consensus_features_LASSO_Boruta_RFE.csv",
  row.names = FALSE
)