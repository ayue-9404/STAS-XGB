# =====================================================
# 外部CT STAS Logistic模型
# =====================================================


rm(list = ls())


library(dplyr)



# =====================================================
# 1. 读取数据
# =====================================================

ct <- read.csv(
  "外部CT.csv",
  fileEncoding = "GB18030",
  stringsAsFactors = FALSE,
  check.names = FALSE
)



# =====================================================
# 2. 清理列名
# =====================================================

# 去除空白列

ct <- ct[, names(ct) != ""]


# 查看原始列名

print(names(ct))



# =====================================================
# 3. 重命名CT变量
# =====================================================

ct <- ct %>%
  rename(
    `Nodule type` = `Nodule type（结节性质）`,
    `lobulated sign` = `lobulated sign（分叶征）`,
    `satellite lesions` = `satellite lesions（卫星病灶）`,
    `piculated lesions` = `piculated lesions（毛刺状）`
  )



# 删除重复英文列（如果存在）

ct <- ct[, !duplicated(names(ct))]



# 查看最终列名

print(names(ct))



# =====================================================
# 4. 类型转换
# =====================================================


# STAS

ct$STAS <- factor(
  ct$STAS,
  levels = c(0,1)
)



# 结节性质

ct$`Nodule type` <- factor(
  ct$`Nodule type`,
  levels = c(1,2,3)
)



# CT征象

ct$`lobulated sign` <- factor(
  ct$`lobulated sign`
)


ct$`satellite lesions` <- factor(
  ct$`satellite lesions`
)


ct$`piculated lesions` <- factor(
  ct$`piculated lesions`
)



# 最大直径

ct$`maximum nodule diameter` <- as.numeric(
  ct$`maximum nodule diameter`
)



# =====================================================
# 5. Logistic回归
# =====================================================

STAS_model <- glm(
  
  STAS ~
    
    `maximum nodule diameter` +
    `Nodule type` +
    `lobulated sign` +
    `satellite lesions` +
    `piculated lesions`,
  
  data = ct,
  
  family = binomial
  
)



summary(STAS_model)



# =====================================================
# 6. 预测STAS概率
# =====================================================

ct$STAS_probability <- predict(
  STAS_model,
  newdata = ct,
  type = "response"
)



# =====================================================
# 7. 输出
# =====================================================

write.csv(
  ct,
  "外部CT_STAS_probability.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)



cat(
  "完成：外部CT_STAS_probability.csv 已生成\n"
)